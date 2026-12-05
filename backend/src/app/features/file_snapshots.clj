;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS SUBSIDIARY SL

(ns app.features.file-snapshots
  (:require
   [app.binfile.common :as bfc]
   [app.common.data :as d]
   [app.common.exceptions :as ex]
   [app.common.features :as cfeat]
   [app.common.files.board-space :as cfbs]
   [app.common.files.migrations :as fmg]
   [app.common.logging :as l]
   [app.common.schema :as sm]
   [app.common.time :as ct]
   [app.common.uuid :as uuid]
   [app.config :as cf]
   [app.db :as db]
   [app.db.sql :as-alias sql]
   [app.features.board-space :as board-space]
   [app.features.fdata :as fdata]
   [app.features.file-changes :as fchanges]
   [app.jobs :as jobs]
   [app.storage :as sto]
   [app.util.blob :as blob]
   [cuerdas.core :as str]))

(def sql:snapshots
  "SELECT c.id,
          c.label,
          c.created_at,
          c.updated_at AS modified_at,
          c.deleted_at,
          c.profile_id,
          c.created_by,
          c.locked_by,
          c.revn,
          c.features,
          c.migrations,
          c.version,
          c.file_id,
          c.data AS legacy_data,
          fd.data AS data,
          coalesce(fd.backend, 'legacy-db') AS backend,
          fd.metadata AS metadata,
          fd.storage_object_id AS storage_object_id
     FROM file_change AS c
     LEFT JOIN file_data AS fd ON (fd.file_id = c.file_id
                                   AND fd.id = c.id
                                   AND fd.type = 'snapshot')
    WHERE c.label IS NOT NULL")

;; `:migrations` is an ordered set everywhere (see `common.types.file`),
;; and `need-migration?`/`migrate` use set semantics on it: the pgarray
;; must never surface as a vector, where `contains?`/`set/difference`
;; would compare indexes instead of names.
(defn- decode-migrations
  [value]
  (into (d/ordered-set) (db/decode-pgarray value [])))

(defn- decode-snapshot
  [snapshot]
  (some-> snapshot
          (-> (d/update-when :metadata fdata/decode-metadata)
              (d/update-when :migrations decode-migrations)
              (d/update-when :features db/decode-pgarray #{}))))

(def ^:private sql:get-minimal-file
  ;; `fd.storage_object_id` is load-bearing: `restore!` hands this map to
  ;; `update-file!` so the previous main object is touched before the row is
  ;; replaced. Removing it would leave the old blob unreclaimed with no error.
  ;; `f.features` names the space the live file is stored in, which the
  ;; restored data keeps.
  "SELECT f.id,
          f.revn,
          f.modified_at,
          f.deleted_at,
          f.features,
          fd.backend AS backend,
          fd.metadata AS metadata,
          fd.storage_object_id AS storage_object_id
     FROM file AS f
     LEFT JOIN file_data AS fd ON (fd.file_id = f.id AND fd.id = f.id)
    WHERE f.id = ?")

(def ^:private sql:snapshot-columns
  "c.id,
   c.label,
   c.revn,
   c.created_at,
   c.modified_at,
   c.deleted_at,
   c.profile_id,
   c.created_by,
   c.locked_by,
   c.features,
   c.metadata,
   c.migrations,
   c.version,
   c.file_id")

(def ^:private sql:snapshot-visible
  "AND CASE WHEN c.created_by = 'user'
            THEN c.deleted_at IS NULL
            WHEN c.created_by = 'system'
            THEN c.deleted_at IS NULL OR c.deleted_at >= ?::timestamptz
        END")

(def ^:private sql:get-snapshot-without-data
  (str "WITH snapshots AS (" sql:snapshots ")"
       "SELECT " sql:snapshot-columns
       " FROM snapshots AS c
         WHERE c.file_id = ?
           AND c.id = ? " sql:snapshot-visible))

(defn get-minimal-snapshot
  "Get the minimal snapshot info (without the data blob). The query filters
  by `file_id`, which lets the planner prune the partitions of `file_change`
  when it chooses an index scan. Raises `:snapshot-not-found` when there is
  no matching snapshot."
  [cfg file-id snapshot-id]
  (let [now (ct/now)]
    (or (-> (db/get-with-sql cfg [sql:get-snapshot-without-data file-id snapshot-id now]
                             {::db/remove-deleted false
                              ::db/throw-if-not-exists false})
            (decode-snapshot))
        (ex/raise :type :not-found
                  :code :snapshot-not-found
                  :hint "unable to find snapshot with the provided id"
                  :snapshot-id snapshot-id
                  :file-id file-id))))

(def ^:private sql:get-snapshot
  (str sql:snapshots
       " AND c.file_id = ?
         AND c.id = ? "
       sql:snapshot-visible))

(defn get-snapshot
  "Get a fully decoded snapshot for read-only preview or restoration.
  Returns the snapshot map with decoded :data field, or nil when the file has
  no snapshot with that id. The internal storage pointer of the row is not
  part of the result."
  [cfg file-id snapshot-id]
  (let [now (ct/now)]
    (some->> (db/get-with-sql cfg [sql:get-snapshot file-id snapshot-id now]
                              {::db/remove-deleted false
                               ::db/throw-if-not-exists false})
             (decode-snapshot)
             (fdata/resolve-file-data cfg)
             (fdata/decode-file-data cfg)
             (bfc/file->response))))

(def ^:private sql:get-visible-snapshots
  (str "WITH "
       "snapshots1 AS ( " sql:snapshots "),"
       "snapshots2 AS (
          SELECT c.id,
                 c.label,
                 c.revn,
                 c.version,
                 c.created_at,
                 c.modified_at,
                 c.created_by,
                 c.locked_by,
                 c.profile_id,
                 c.deleted_at
            FROM snapshots1 AS c
           WHERE c.file_id = ?
           ORDER BY c.created_at DESC
       ), snapshots3 AS (
          (SELECT * FROM snapshots2
            WHERE created_by = 'system'
              AND (deleted_at IS NULL OR
                   deleted_at >= ?::timestamptz)
            LIMIT 500)
          UNION ALL
          (SELECT * FROM snapshots2
            WHERE created_by = 'user'
              AND deleted_at IS NULL
            LIMIT 500)
       )
       SELECT * FROM snapshots3;"))

(defn get-visible-snapshots
  "Return a list of snapshots fecheable from the API, it has a limited
  set of fields and applies big but safe limits over all available
  snapshots. It return a ordered vector by the snapshot date of
  creation."
  [cfg file-id]
  (let [now (ct/now)]
    (->> (db/exec! cfg [sql:get-visible-snapshots file-id now])
         (mapv decode-snapshot))))

(def ^:private schema:decoded-file
  [:map {:title "DecodedFile"}
   [:id ::sm/uuid]
   [:revn :int]
   [:vern :int]
   [:data :map]
   [:version :int]
   [:features ::cfeat/features]
   [:migrations [::sm/set :string]]])

(def ^:private schema:snapshot
  [:map {:title "Snapshot"}
   [:id ::sm/uuid]
   [:revn [::sm/int {:min 0}]]
   [:version [::sm/int {:min 0}]]
   [:features ::cfeat/features]
   [:migrations [::sm/set ::sm/text]]
   [:profile-id {:optional true} ::sm/uuid]
   [:label ::sm/text]
   [:file-id ::sm/uuid]
   [:created-by [:enum "system" "user" "admin"]]
   [:deleted-at {:optional true} ::ct/inst]
   [:modified-at ::ct/inst]
   [:created-at ::ct/inst]])

(def ^:private check-snapshot
  (sm/check-fn schema:snapshot))

(def ^:private check-decoded-file
  (sm/check-fn schema:decoded-file))

(defn- generate-snapshot-label
  []
  (let [ts (-> (ct/now)
               (ct/format-inst)
               (str/replace #"[T:\.]" "-")
               (str/rtrim "Z"))]
    (str "snapshot-" ts)))

(def ^:private schema:create-params
  [:map {:title "SnapshotCreateParams"}
   [:profile-id ::sm/uuid]
   [:created-by {:optional true} [:enum "user" "system"]]
   [:label {:optional true} ::sm/text]
   [:session-id {:optional true} ::sm/uuid]
   [:modified-at {:optional true} ::ct/inst]
   [:deleted-at {:optional true} ::ct/inst]])

(def ^:private check-create-params
  (sm/check-fn schema:create-params))

(defn create!
  "Create a file snapshot; expects a non-encoded file"
  [cfg file & {:as params}]
  (let [{:keys [label created-by deleted-at profile-id session-id]}
        (check-create-params params)

        file
        (check-decoded-file file)

        created-by
        (or created-by "system")

        snapshot-id
        (uuid/next)

        created-at
        (ct/now)

        deleted-at
        (or deleted-at
            (if (= created-by "system")
              (ct/in-future (cf/get-deletion-delay))
              nil))

        label
        (or label (generate-snapshot-label))

        snapshot
        (cond-> {:id snapshot-id
                 :revn (:revn file)
                 :version (:version file)
                 :file-id (:id file)
                 :features (:features file)
                 :migrations (:migrations file)
                 :label label
                 :created-at created-at
                 :modified-at created-at
                 :created-by created-by}

          deleted-at
          (assoc :deleted-at deleted-at)

          :always
          (check-snapshot))]

    (db/insert! cfg :file-change
                (-> snapshot
                    (update :features into-array)
                    (update :migrations into-array)
                    (assoc :kind fchanges/snapshot-kind)
                    (assoc :updated-at created-at)
                    (assoc :profile-id profile-id)
                    (assoc :session-id session-id)
                    (dissoc :modified-at))
                {::db/return-keys false})

    (fdata/upsert! cfg
                   {:id snapshot-id
                    :file-id (:id file)
                    :type "snapshot"
                    :storage-object-id nil
                    :data (blob/encode (:data file))
                    :created-at created-at
                    :deleted-at deleted-at})

    snapshot))

(def ^:private schema:update-params
  [:map {:title "SnapshotUpdateParams"}
   [:id ::sm/uuid]
   [:file-id ::sm/uuid]
   [:label ::sm/text]
   [:modified-at {:optional true} ::ct/inst]])

(def ^:private check-update-params
  (sm/check-fn schema:update-params))

(defn update!
  [cfg params]

  (let [{:keys [id file-id label modified-at]}
        (check-update-params params)

        modified-at
        (or modified-at (ct/now))]

    (db/update! cfg :file-data
                {:deleted-at nil
                 :modified-at modified-at}
                {:file-id file-id
                 :id id
                 :type "snapshot"}
                {::db/return-keys false})

    (-> (db/update! cfg :file-change
                    {:label label
                     :created-by "user"
                     ;; the partition runbook uses updated_at as the
                     ;; watermark of its delta passes: a rename has to move
                     ;; it, unlike file_data.modified_at above
                     :updated-at (ct/now)
                     :deleted-at nil}
                    {:file-id file-id
                     :id id}
                    {::db/return-keys false})
        (db/get-update-count)
        (pos?))))

(defn- applied-migrations
  "The migrations applied to the data of `snapshot`. When the snapshot
  has them stored, we reuse them; if not, we take a safest set of
  migrations as starting point. This is because, at the time of
  implementing snapshots, migrations were not taken into account so we
  need to make this backward compatible in some way."
  [snapshot]
  (or (:migrations snapshot)
      (fmg/generate-migrations-from-version 67)))

(defn- get-team-features
  "The features enabled for the team of file `file-id`: the ones on its
  row and the global ones that need no migration."
  [cfg file-id]
  (let [team (-> (db/get-with-sql cfg ["SELECT t.features
                                          FROM team t
                                          JOIN project p ON p.team_id = t.id
                                          JOIN file f ON f.project_id = p.id
                                         WHERE f.id = ?" file-id])
                 (update :features db/decode-pgarray #{})
                 (update :features cfeat/migrate-legacy-features))]
    (cfeat/get-team-enabled-features cf/flags team)))

(defn restore!
  [{:keys [::db/conn] :as cfg} file-id snapshot-id]
  (let [lock-sql (str sql:get-minimal-file " FOR UPDATE OF f SKIP LOCKED")
        row      (db/exec-one! conn [lock-sql file-id])]

    (when-not row
      (ex/raise :type :conflict
                :code :file-locked
                :hint "the file is currently locked by another operation, retry later"))

    (let [file (-> row
                   (d/update-when :metadata fdata/decode-metadata)
                   (d/update-when :features db/decode-pgarray #{}))
          vern (rand-int Integer/MAX_VALUE)

          ;; We reuse the main connection here for storage operations
          ;; becaue the main operations are touching and we need them
          ;; to be atomic with the current transaction
          storage
          (sto/resolve cfg ::db/reuse-conn true)

          snapshot
          (get-snapshot cfg file-id snapshot-id)]

      (when-not snapshot
        (ex/raise :type :not-found
                  :code :snapshot-not-found
                  :hint "unable to find snapshot with the provided id"
                  :snapshot-id snapshot-id
                  :file-id file-id))

      (when-not (:data snapshot)
        (ex/raise :type :internal
                  :code :snapshot-without-data
                  :hint "snapshot has no data"
                  :label (:label snapshot)
                  :file-id file-id))

      (let [migrations
            (applied-migrations snapshot)

            ;; 2.20 only: old snapshots can contain pointers even after
            ;; the team has stopped using the feature.
            pointer-enabled?
            (contains? (get-team-features cfg file-id) "fdata/pointer-map")

            ;; The file keeps the space it is stored in: storing it
            ;; converts the restored data when the version was saved in
            ;; the other space, to new fragments. The version and its
            ;; fragments stay as they are.
            features
            (board-space/keep-file-space (:features snapshot) file)

            file
            (-> file
                (update :revn inc)
                (assoc :migrations migrations)
                (assoc :data (:data snapshot))
                (assoc :vern vern)
                (assoc :version (:version snapshot))
                (assoc :has-media-trimmed false)
                (assoc :modified-at (:modified-at snapshot))
                (assoc :features features))

            ;; Converting reads the current format (a stale `:frame-id`
            ;; would place a shape in the wrong board), so a version that
            ;; storing converts gets its pending migrations first, in its
            ;; own space, as a file being migrated does on read. A version
            ;; with none is converted as it is, as a read serves it.
            ;; Without `::fmg/migrated`, which names only the migrations
            ;; that just ran, the reset below stores every one it has.
            file
            (if (and (board-space/needs-conversion? file)
                     (fmg/need-migration? file))
              (fdata/with-pointers cfg
                (let [file (fdata/realize cfg file)]
                  (-> (fmg/migrate-file file (delay (bfc/get-resolved-file-libraries cfg file)))
                      (vary-meta dissoc ::fmg/migrated))))
              file)

            file
            (if pointer-enabled?
              file
              (-> (fdata/realize-pointers cfg file)
                  (update :features disj "fdata/pointer-map" "storage/pointer-map")))]

        (l/dbg :hint "restoring snapshot"
               :file-id (str file-id)
               :label (:label snapshot)
               :snapshot-id (str (:id snapshot)))

        ;; In the same way, on reseting the file data, we need to restore
        ;; the applied migrations on the moment of taking the snapshot.
        ;; The snapshot data may hold shared pointer-mapped pages; the
        ;; loader stays bound while persisting so any page the encode
        ;; path does load keeps working (`enable-objects-map` skips the
        ;; unloaded ones).
        (fdata/with-pointers cfg
          (bfc/update-file! cfg file ::bfc/reset-migrations? true))

        ;; FIXME: this should be separated functions, we should not have
        ;; inline sql here.

        ;; clean object thumbnails
        (let [sql (str "update file_tagged_object_thumbnail "
                       "   set deleted_at = now() "
                       " where file_id=? returning media_id")
              res (db/exec! conn [sql file-id])]
          (doseq [media-id (into #{} (keep :media-id) res)]
            (sto/touch-object! storage media-id)))

        ;; clean file thumbnails
        (let [sql (str "update file_thumbnail "
                       "   set deleted_at = now() "
                       " where file_id=? returning media_id")
              res (db/exec! conn [sql file-id])]
          (doseq [media-id (into #{} (keep :media-id) res)]
            (sto/touch-object! storage media-id)))

        vern))))

(defn delete!
  [cfg & {:keys [id file-id deleted-at]}]
  (assert (uuid? id) "missing id")
  (assert (uuid? file-id) "missing file-id")
  (assert (ct/inst? deleted-at) "missing deleted-at")

  (jobs/submit cfg
               {::jobs/name :delete-object
                ::jobs/params {:object :snapshot
                               :deleted-at deleted-at
                               :file-id file-id
                               :id id}})
  (db/update! cfg :file-change
              {:deleted-at deleted-at
               :updated-at (ct/now)}
              {:id id :file-id file-id}
              {::db/return-keys false})
  true)

(def ^:private sql:get-snapshots
  (str sql:snapshots " AND c.file_id = ?"))

(defn lock-by!
  [conn file-id id profile-id]
  (assert (uuid? file-id) "missing file-id")
  (assert (uuid? id) "missing id")
  (-> (db/update! conn :file-change
                  {:locked-by profile-id
                   :updated-at (ct/now)}
                  {:id id :file-id file-id}
                  {::db/return-keys false})
      (db/get-update-count)
      (pos?)))

(defn unlock!
  [conn file-id id]
  (assert (uuid? file-id) "missing file-id")
  (assert (uuid? id) "missing id")
  (-> (db/update! conn :file-change
                  {:locked-by nil
                   :updated-at (ct/now)}
                  {:id id :file-id file-id}
                  {::db/return-keys false})
      (db/get-update-count)
      (pos?)))

(defn reduce-snapshots
  "Process the file snapshots using efficient reduction; the file
  reduction comes with all snapshots, including maked as deleted.

  Snapshot data may hold pointer-mapped pages, so the fragment loader
  is bound while reducing: consumers that walk page content (media
  refs, stats) transparently load fragments, consumers that only read
  pointer ids never trigger a load."
  [cfg file-id xform f init]
  (let [conn  (db/get-connection cfg)
        xform (comp
               (map (partial fdata/resolve-file-data cfg))
               (map (partial fdata/decode-file-data cfg))
               xform)]

    (fdata/with-pointers cfg
      (->> (db/plan conn [sql:get-snapshots file-id] {:fetch-size 1})
           (transduce xform f init)))))

;; --- MIGRATION TO BOARD SPACE

;; It lives here and not in `app.features.board-space`: this namespace
;; and `app.binfile.common`, which a migration needs, both require that
;; one.

;; Every saved version of a file and its data row, without the data,
;; locked against a rename, a lock or a purge while the migration
;; rewrites them.
(def ^:private sql:lock-versions
  "SELECT c.id,
          c.features,
          fd.created_at,
          fd.modified_at,
          fd.deleted_at,
          fd.metadata,
          fd.storage_object_id
     FROM file_change AS c
     JOIN file_data AS fd ON (fd.file_id = c.file_id
                              AND fd.id = c.id
                              AND fd.type = 'snapshot')
    WHERE c.file_id = ?
      AND c.label IS NOT NULL
    ORDER BY c.created_at
      FOR UPDATE")

(def ^:private sql:get-version
  (str sql:snapshots " AND c.file_id = ? AND c.id = ?"))

(defn- get-version
  "Saved version `id` of file `file-id` with its data decoded, visible or
  not."
  [cfg file-id id]
  (->> (db/get-with-sql cfg [sql:get-version file-id id] {::db/remove-deleted false})
       (decode-snapshot)
       (fdata/resolve-file-data cfg)
       (fdata/decode-file-data cfg)))

(defn- migrate-version-to-board-space
  "Rewrites the saved version of `row` (see `sql:lock-versions`) as its
  own board-space copy. Its data is realized from its own pointers and
  gets its pending migrations in page space, since the conversion
  places each shape by its `:frame-id` (`0041-repair-stale-frame-ids`
  repairs a stale one). Storing it converts it (`bfc/encode-file`) to
  new fragments, under the file as every fragment is, that no other
  data reads. The version keeps its row, dates and metadata; its
  features gain `fdata/board-space` and its migrations are the ones its
  data now has. The fragments it read before are left to `file-gc`.

  With `pointer-map?` false, as for a team that stopped using
  `fdata/pointer-map`, the version is stored without fragments and
  without that feature, as a restore would store it."
  [cfg file-id pointer-map? {:keys [id storage-object-id metadata] :as row}]
  (let [version (get-version cfg file-id id)
        file    (fdata/with-pointers cfg
                  (let [file (fdata/realize cfg {:id file-id
                                                 :features (set (:features version))
                                                 :migrations (applied-migrations version)
                                                 :version (:version version)
                                                 :data (:data version)})]
                    (if (fmg/need-migration? file)
                      (fmg/migrate-file file (delay (bfc/get-resolved-file-libraries cfg file)))
                      file)))
        file    (cond-> (update file :features conj cfbs/feature)
                  (not pointer-map?)
                  (update :features disj "fdata/pointer-map" "storage/pointer-map"))
        data    (fdata/with-tracked
                  (:data (bfc/encode-file cfg file)))]

    (fdata/upsert! cfg (cond-> {:id id
                                :file-id file-id
                                :type "snapshot"
                                :storage-object-id storage-object-id
                                :data data
                                :created-at (:created-at row)
                                :modified-at (:modified-at row)
                                :deleted-at (:deleted-at row)}
                         (some? metadata)
                         (assoc :metadata (fdata/decode-metadata metadata))))

    (db/update! cfg :file-change
                {:features (into-array (:features file))
                 :migrations (into-array (:migrations file))
                 :version (:version file)
                 ;; the watermark of the partition delta passes
                 :updated-at (ct/now)}
                {:file-id file-id :id id}
                {::db/return-keys false})))

(defn migrate-to-board-space
  "Stores file `file-id` and each of its saved versions in board space,
  all or nothing: it joins the transaction of `cfg` or runs its own.
  The file is stored as one that gains `fdata/board-space` (its pending
  migrations applied, then converted to new fragments when it is
  stored), and each version stored in page space becomes its own
  board-space copy (see `migrate-version-to-board-space`). A restore
  then has nothing to convert, and the fragments the file and its
  versions shared are left to `file-gc`. A file or version already in
  board space stays as it is."
  [cfg file-id]
  (db/tx-run! cfg
              (fn [{:keys [::db/conn] :as cfg}]
                ;; Saves take the advisory lock before the row lock
                (db/xact-lock! conn file-id)
                (let [file (bfc/get-file cfg file-id
                                         :lock-for-update? true
                                         :include-deleted? true)]
                  (when-not (and (contains? (:features file) cfbs/feature)
                                 (board-space/stored? file))
                    (bfc/update-file! cfg (-> (fdata/realize cfg file)
                                              (update :features conj cfbs/feature)))))
                (let [pointer-map? (contains? (get-team-features cfg file-id)
                                              "fdata/pointer-map")]
                  (doseq [row (db/exec! conn [sql:lock-versions file-id])
                          :when (not (contains? (db/decode-pgarray (:features row) #{})
                                                cfbs/feature))]
                    (migrate-version-to-board-space cfg file-id pointer-map? row)))
                nil)))
