;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS SUBSIDIARY SL

(ns backend-tests.rpc-file-board-space-test
  (:require
   [app.binfile.common :as bfc]
   [app.binfile.v3 :as v3]
   [app.common.features :as cfeat]
   [app.common.files.board-space :as cfbs]
   [app.common.files.migrations :as fmg]
   [app.common.geom.board-space :as gbs]
   [app.common.geom.matrix :as gmt]
   [app.common.math :as mth]
   [app.common.time :as ct]
   [app.common.types.file :as ctf]
   [app.common.types.shape :as cts]
   [app.common.uuid :as uuid]
   [app.config :as cf]
   [app.db :as db]
   [app.features.board-space :as feat.board-space]
   [app.features.fdata :as fdata]
   [app.features.file-snapshots :as fsnap]
   [app.rpc :as-alias rpc]
   [app.rpc.commands.files :as files]
   [app.srepl.pointer-map-maintenance :as pmm]
   [app.storage.tmp :as tmp]
   [backend-tests.helpers :as th]
   [clojure.set :as set]
   [clojure.test :as t]
   [datoteka.io :as io]))

(t/use-fixtures :once th/state-init)
(t/use-fixtures :each th/database-reset)

(def ^:private page-features
  (disj (cfeat/get-enabled-features cf/flags) cfbs/feature))

(def ^:private board-features
  (conj page-features cfbs/feature))

(defn- make-board
  [id x y w h angle]
  (let [tf (gmt/rotate-matrix angle)]
    (cts/setup-shape {:id id :type :frame :name "Board"
                      :frame-id uuid/zero :parent-id uuid/zero
                      :x x :y y :width w :height h :rotation angle
                      :transform tf :transform-inverse (gmt/inverse tf)})))

(defn- add-change
  [page-id shape]
  {:type :add-obj
   :page-id page-id
   :id (:id shape)
   :parent-id (:parent-id shape)
   :frame-id (:frame-id shape)
   :obj shape})

(defn- create-file
  "A file with a rotated board holding a rect, and a second board, added
  by a page-space client. The file is stored in page space unless its
  `features` say otherwise."
  [& {:keys [features]}]
  (let [profile  (th/create-profile* 1)
        file     (th/create-file* 1 (cond-> {:profile-id (:id profile)
                                             :project-id (:default-project-id profile)
                                             :is-shared false}
                                      (some? features)
                                      (assoc :features features)))
        page-id  (-> file :data :pages first)
        board-id (uuid/next)
        other-id (uuid/next)
        rect-id  (uuid/next)
        board    (make-board board-id 100 100 200 100 30)
        other    (make-board other-id 600 100 100 100 0)
        local    (cts/setup-shape {:id rect-id :type :rect :name "Rect"
                                   :frame-id board-id :parent-id board-id
                                   :x 10 :y 20 :width 30 :height 40})
        rect     (gbs/shape->page {board-id board} local)]
    (th/update-file! :profile-id (:id profile)
                     :file-id (:id file)
                     :changes [(add-change page-id board)
                               (add-change page-id other)
                               (add-change page-id rect)])
    {:profile    profile
     :profile-id (:id profile)
     :file-id    (:id file)
     :page-id    page-id
     :board-id   board-id
     :other-id   other-id
     :rect-id    rect-id}))

(defn- get-data
  [{:keys [profile-id file-id]} features]
  (let [out (th/command! {::th/type :get-file
                          ::rpc/profile-id profile-id
                          :id file-id
                          :features features})]
    (t/is (nil? (:error out)))
    (-> out :result :data)))

(defn- get-objects
  [{:keys [page-id] :as ctx} features]
  (get-in (get-data ctx features) [:pages-index page-id :objects]))

(defn- update-file
  ([ctx revn changes]
   (update-file ctx revn changes board-features))
  ([{:keys [profile-id file-id]} revn changes features]
   (let [out (th/command! {::th/type :update-file
                           ::rpc/profile-id profile-id
                           :id file-id
                           :session-id (uuid/next)
                           :revn revn
                           :vern 0
                           :features features
                           :changes changes})]
     (t/is (nil? (:error out)))
     (:result out))))

(defn- stored-data
  "The data of the file as it is stored."
  [{:keys [file-id]}]
  (:data (bfc/get-file th/*system* file-id :realize? true)))

(defn- stored-objects
  [{:keys [page-id] :as ctx}]
  (get-in (stored-data ctx) [:pages-index page-id :objects]))

(defn- move-board-ops
  [board dx dy]
  (let [moved (gbs/transform-geometry board (gmt/translate-matrix dx dy))]
    (for [attr [:x :y :selrect :points]]
      {:type :set :attr attr :val (get moved attr)})))

(defn- identical-geometry?
  [a b]
  (and (= (:selrect a) (:selrect b))
       (= (:points a) (:points b))
       (= (:transform a) (:transform b))))

(defn- points-close?
  [a b]
  (every? true? (map (fn [p q]
                       (and (mth/close? (:x p) (:x q) 1e-6)
                            (mth/close? (:y p) (:y q) 1e-6)))
                     (:points a) (:points b))))

(t/deftest get-file-serves-board-space-to-clients-that-ask
  (let [{:keys [rect-id] :as ctx} (create-file)
        page-data  (get-data ctx page-features)
        board-data (get-data ctx board-features)
        page-id    (:page-id ctx)
        rect       (get-in board-data [:pages-index page-id :objects rect-id])]
    (t/is (cfbs/board-space-data? board-data))
    (t/is (not (cfbs/board-space-data? page-data)))
    (t/is (mth/close? 10 (-> rect :selrect :x) 1e-9))
    (t/is (mth/close? 20 (-> rect :selrect :y) 1e-9))
    (t/is (mth/close? 0 (:rotation rect) 1e-9))
    (t/is (mth/close? 30 (get-in page-data [:pages-index page-id :objects rect-id :rotation]) 1e-9))))

(t/deftest get-file-etag-depends-on-the-space
  (let [file {:revn 1 :vern 0 :modified-at (ct/now) :permissions {}}]
    (t/is (not= (files/get-file-etag {:features page-features} file)
                (files/get-file-etag {:features board-features} file)))))

(t/deftest moving-a-board-moves-its-stored-contents
  (let [{:keys [page-id board-id rect-id] :as ctx} (create-file)
        before (get-objects ctx page-features)
        board  (get before board-id)
        moved  (gbs/transform-geometry board (gmt/translate-matrix 50 0))]
    ;; The client changes the board only: the rect does not move in the
    ;; board's space.
    (update-file ctx 1 [{:type :mod-obj :page-id page-id :id board-id
                         :operations (for [attr [:x :y :selrect :points]]
                                       {:type :set :attr attr :val (get moved attr)})}])
    (let [after (get-objects ctx page-features)
          rect  (get before rect-id)
          rect' (get after rect-id)]
      (t/is (mth/close? (+ 50 (-> rect :selrect :x)) (-> rect' :selrect :x) 1e-6))
      (t/is (points-close? (gbs/transform-geometry rect (gmt/translate-matrix 50 0)) rect')))))

(t/deftest attribute-changes-keep-stored-geometry
  (let [{:keys [page-id rect-id] :as ctx} (create-file)
        before (get (get-objects ctx page-features) rect-id)]
    (update-file ctx 1 [{:type :mod-obj :page-id page-id :id rect-id
                         :operations [{:type :set :attr :name :val "Renamed"}]}])
    (let [after (get (get-objects ctx page-features) rect-id)]
      (t/is (= "Renamed" (:name after)))
      (t/is (= (:selrect before) (:selrect after)))
      (t/is (= (:points before) (:points after)))
      (t/is (= (:transform before) (:transform after))))))

(t/deftest moving-a-shape-between-boards-keeps-its-page-position
  (let [{:keys [page-id other-id rect-id] :as ctx} (create-file)
        before (get (get-objects ctx page-features) rect-id)]
    (update-file ctx 1 [{:type :mov-objects :page-id page-id
                         :parent-id other-id :shapes [rect-id]}])
    (let [after (get (get-objects ctx page-features) rect-id)]
      (t/is (= other-id (:frame-id after)))
      (t/is (points-close? before after))
      (t/is (mth/close? (:rotation before) (:rotation after) 1e-9)))))

(t/deftest stored-data-carries-no-board-space-mark
  (let [{:keys [page-id rect-id] :as ctx} (create-file)]
    (update-file ctx 1 [{:type :mod-obj :page-id page-id :id rect-id
                         :operations [{:type :set :attr :name :val "Renamed"}]}])
    (t/is (not (cfbs/board-space-data? (get-data ctx page-features))))))

;; --- Data without options

(defn- make-data-without-options
  [page-id]
  (dissoc (ctf/make-file-data (uuid/next) page-id) :options))

(defn- make-root-rect
  []
  (cts/setup-shape {:id (uuid/next) :type :rect :name "Rect"
                    :frame-id uuid/zero :parent-id uuid/zero
                    :x 10 :y 20 :width 30 :height 40}))

(t/deftest board-space-changes-to-data-without-options-add-none
  (let [page-id (uuid/next)
        rect    (make-root-rect)
        result  (feat.board-space/process-changes (make-data-without-options page-id)
                                                  [(add-change page-id rect)]
                                                  true)]
    (t/is (some? (get-in result [:pages-index page-id :objects (:id rect)])))
    (t/is (not (contains? result :options)))))

(t/deftest board-space-changes-keep-empty-options
  (let [page-id (uuid/next)
        rect    (make-root-rect)
        result  (feat.board-space/process-changes (assoc (make-data-without-options page-id) :options {})
                                                  [(add-change page-id rect)]
                                                  true)]
    (t/is (some? (get-in result [:pages-index page-id :objects (:id rect)])))
    (t/is (= {} (:options result)))))

(t/deftest a-client-asking-for-board-space-creates-a-page-space-file
  ;; A client declares the feature to get board-space data. Whether a
  ;; file is stored in board space is for its team to say.
  (let [profile (th/create-profile* 1)
        out     (th/command! {::th/type :create-file
                              ::rpc/profile-id (:id profile)
                              :project-id (:default-project-id profile)
                              :name "foobar"
                              :is-shared false
                              :features board-features})
        file-id (-> out :result :id)
        team    (th/db-get :team {:id (:default-team-id profile)})]
    (t/is (nil? (:error out)))
    (t/is (not (contains? (-> out :result :features) cfbs/feature)))
    (t/is (not (contains? (db/decode-pgarray (:features team) #{}) cfbs/feature)))
    (t/is (not (cfbs/board-space-data? (stored-data {:file-id file-id}))))))

(t/deftest files-with-the-feature-are-stored-in-board-space
  (let [{:keys [page-id rect-id] :as ctx} (create-file :features board-features)
        stored (stored-data ctx)
        rect   (get-in stored [:pages-index page-id :objects rect-id])]
    (t/is (cfbs/board-space-data? stored))
    (t/is (mth/close? 10 (-> rect :selrect :x) 1e-9))
    (t/is (mth/close? 0 (:rotation rect) 1e-9))
    (t/testing "page-space clients read page space"
      (let [page-rect (get (get-objects ctx page-features) rect-id)]
        (t/is (mth/close? 30 (:rotation page-rect) 1e-9))
        (t/is (points-close? (get (cfbs/objects->page-space (stored-objects ctx)) rect-id)
                             page-rect))))
    (t/testing "board-space clients read the stored data"
      (t/is (= (:selrect rect)
               (get-in (get-objects ctx board-features) [rect-id :selrect]))))))

(t/deftest page-space-saves-keep-board-space-storage
  (let [{:keys [page-id board-id rect-id] :as ctx} (create-file :features board-features)
        before (get-objects ctx page-features)
        stored (stored-objects ctx)]
    (t/testing "attribute changes keep the stored geometry"
      (update-file ctx 1 [{:type :mod-obj :page-id page-id :id rect-id
                           :operations [{:type :set :attr :name :val "Renamed"}]}]
                   page-features)
      (let [after (stored-objects ctx)]
        (t/is (= "Renamed" (get-in after [rect-id :name])))
        (t/is (= (get-in stored [rect-id :selrect]) (get-in after [rect-id :selrect])))))
    (t/testing "a board moved alone leaves its contents on the page"
      (update-file ctx 2 [{:type :mod-obj :page-id page-id :id board-id
                           :operations (move-board-ops (get before board-id) 50 0)}]
                   page-features)
      (let [after (get-objects ctx page-features)]
        (t/is (cfbs/board-space-data? (stored-data ctx)))
        (t/is (mth/close? (+ 50 (get-in before [board-id :selrect :x]))
                          (get-in after [board-id :selrect :x])
                          1e-6))
        (t/is (points-close? (get before rect-id) (get after rect-id)))))))

(t/deftest board-space-saves-to-board-space-files-apply-as-they-are
  (let [{:keys [page-id board-id rect-id] :as ctx} (create-file :features board-features)
        before (get-objects ctx page-features)
        stored (stored-objects ctx)]
    (update-file ctx 1 [{:type :mod-obj :page-id page-id :id board-id
                         :operations (move-board-ops (get stored board-id) 50 0)}])
    (t/is (identical-geometry? (get stored rect-id) (get (stored-objects ctx) rect-id)))
    (t/is (points-close? (gbs/transform-geometry (get before rect-id) (gmt/translate-matrix 50 0))
                         (get (get-objects ctx page-features) rect-id)))))

(t/deftest saving-a-file-that-gained-the-feature-converts-it
  (let [{:keys [page-id rect-id] :as ctx} (create-file)
        before (get-objects ctx page-features)]
    (t/is (not (cfbs/board-space-data? (stored-data ctx))))
    ;; The backend enables the feature: the team gains it on the next
    ;; save, and so does the file
    (with-redefs [cfeat/get-enabled-features (constantly board-features)]
      (update-file ctx 1 [{:type :mod-obj :page-id page-id :id rect-id
                           :operations [{:type :set :attr :name :val "Renamed"}]}]
                   page-features))
    (t/is (cfbs/board-space-data? (stored-data ctx)))
    (let [after (get-objects ctx page-features)]
      (t/is (= "Renamed" (get-in after [rect-id :name])))
      (doseq [id (keys before)]
        (t/is (points-close? (get before id) (get after id)))))))

(t/deftest get-page-serves-page-space-of-board-space-files
  (let [{:keys [profile-id file-id page-id board-id rect-id other-id] :as ctx}
        (create-file :features board-features)
        page-objects (get-objects ctx page-features)
        get-page     (fn [params]
                       (let [out (th/command! (merge {::th/type :get-page
                                                      ::rpc/profile-id profile-id
                                                      :file-id file-id
                                                      :page-id page-id}
                                                     params))]
                         (t/is (nil? (:error out)))
                         (-> out :result :objects)))]
    (t/is (cfbs/board-space-data? (stored-data ctx)))
    (t/testing "the whole page"
      (let [objects (get-page {})]
        (t/is (= (set (keys page-objects)) (set (keys objects))))
        (doseq [id [board-id rect-id other-id]]
          (t/is (points-close? (get page-objects id) (get objects id))))))
    (t/testing "one board, with the frame chain of the whole page"
      (let [objects (get-page {:object-id board-id})]
        (t/is (= #{board-id rect-id} (set (keys objects))))
        (t/is (points-close? (get page-objects rect-id) (get objects rect-id)))
        (t/is (= (get (cfbs/objects->page-space (stored-objects ctx)) rect-id)
                 (dissoc (get objects rect-id) :thumbnail)))))
    (t/testing "the rect alone still reads its board"
      (let [objects (get-page {:object-id rect-id})]
        (t/is (= #{rect-id} (set (keys objects))))
        (t/is (points-close? (get page-objects rect-id) (get objects rect-id)))))))

(t/deftest exports-of-board-space-files-are-page-space
  (let [{:keys [profile file-id rect-id] :as ctx} (create-file :features board-features)
        before (get-objects ctx page-features)
        output (tmp/tempfile :suffix ".zip")]
    (v3/export-files!
     (-> th/*system*
         (assoc ::bfc/file-ids #{file-id})
         (assoc ::bfc/export-type :detach-libraries)
         (assoc ::bfc/output (io/output-stream output))))
    (let [result   (-> th/*system*
                       (assoc ::bfc/project-id (:default-project-id profile))
                       (assoc ::bfc/profile-id (:id profile))
                       (assoc ::bfc/team-id (:default-team-id profile))
                       (assoc ::bfc/input output)
                       (v3/import-files!))
          imported (bfc/get-file th/*system* (first (:file-ids result)) :realize? true)
          page-id  (-> imported :data :pages first)
          rect     (get-in imported [:data :pages-index page-id :objects rect-id])]
      (t/is (not (contains? (:features imported) cfbs/feature)))
      (t/is (not (cfbs/board-space-data? (:data imported))))
      (t/is (points-close? (get before rect-id) rect)))))

(t/deftest snapshots-are-served-in-the-client-space
  (let [{:keys [profile-id file-id page-id rect-id] :as ctx} (create-file :features board-features)
        before  (get-objects ctx page-features)
        out     (th/command! {::th/type :create-file-snapshot
                              ::rpc/profile-id profile-id
                              :file-id file-id
                              :label "before"})
        snap-id (-> out :result :id)
        preview (fn [features]
                  (let [out (th/command! {::th/type :get-file-snapshot
                                          ::rpc/profile-id profile-id
                                          :file-id file-id
                                          :id snap-id
                                          :features features})]
                    (t/is (nil? (:error out)))
                    (-> out :result :data)))]
    (t/is (nil? (:error out)))
    (t/is (cfbs/board-space-data? (preview board-features)))
    (let [data (preview page-features)]
      (t/is (not (cfbs/board-space-data? data)))
      (t/is (points-close? (get before rect-id)
                           (get-in data [:pages-index page-id :objects rect-id]))))))

;; --- Saved versions across a change of space

(defn- create-version
  "A version of the file saved by its user; returns its id."
  [{:keys [profile-id file-id]} label]
  (let [out (th/command! {::th/type :create-file-snapshot
                          ::rpc/profile-id profile-id
                          :file-id file-id
                          :label label})]
    (t/is (nil? (:error out)))
    (-> out :result :id)))

(defn- get-version-data
  "The data of saved version `id` as it is stored, realized."
  [{:keys [file-id]} id]
  (let [snapshot (fsnap/get-snapshot th/*system* file-id id)]
    (:data (fdata/realize th/*system* {:id file-id :data (:data snapshot)}))))

(defn- get-version-pointer-ids
  [{:keys [file-id]} id]
  (fdata/get-used-pointer-ids (:data (fsnap/get-snapshot th/*system* file-id id))))

(defn- get-live-pointer-ids
  [{:keys [file-id]}]
  (fdata/get-used-pointer-ids (:data (bfc/get-file th/*system* file-id))))

(defn- get-stored-features
  [{:keys [file-id]}]
  (:features (bfc/get-file th/*system* file-id)))

(defn- update-space
  "Stores the file with `fdata/board-space` added (`conj`) or removed
  (`disj`), the way a migration does: the pointers stay unread until
  storing converts the data."
  [{:keys [file-id]} f]
  (db/tx-run! th/*system*
              (fn [cfg]
                (let [file (bfc/get-file cfg file-id :lock-for-update? true)]
                  (bfc/update-file! cfg (update file :features f cfbs/feature))))))

(defn- restore-version
  [{:keys [file-id]} id]
  (db/tx-run! th/*system* #(fsnap/restore! % file-id id)))

(defn- create-edited-version
  "A version saved by the user of the file, holding the file as `f`
  edits it. Returns its id."
  [{:keys [profile-id file-id]} f]
  (let [file (f (bfc/get-file th/*system* file-id :realize? true))]
    (:id (db/tx-run! th/*system* fsnap/create! file
                     {:label "edited"
                      :created-by "user"
                      :profile-id profile-id}))))

(defn- create-stale-version
  "A version saved before `0041-repair-stale-frame-ids` ran: the data of
  the file with the `:frame-id` of `shape-id` naming `frame-id` instead
  of the board the shape is in, and that migration pending. Returns its
  id."
  [{:keys [page-id] :as ctx} shape-id frame-id]
  (create-edited-version
   ctx
   (fn [file]
     (-> file
         (assoc-in [:data :pages-index page-id :objects shape-id :frame-id] frame-id)
         (update :migrations disj "0041-repair-stale-frame-ids")))))

(defn- get-stored-migrations
  [{:keys [file-id]}]
  (set (:migrations (bfc/get-file th/*system* file-id :migrate? false))))

(defn- get-version-migrations
  [{:keys [file-id]} id]
  (set (:migrations (fsnap/get-snapshot th/*system* file-id id))))

(defn- same-shapes?
  "True when page-space `objects` and `other` hold the same shapes, with
  the same names and parents and points that differ by rounding only."
  [objects other]
  (and (= (set (keys objects)) (set (keys other)))
       (every? (fn [[id shape]]
                 (let [other-shape (get other id)
                       attrs       [:name :type :parent-id :frame-id]]
                   (and (= (select-keys shape attrs)
                           (select-keys other-shape attrs))
                        (points-close? shape other-shape))))
               objects)))

(t/deftest migrating-a-file-leaves-its-versions-their-own-fragments
  (let [{:keys [profile-id file-id] :as ctx} (create-file)
        version (create-version ctx "before")
        saved   (get-version-data ctx version)
        shared  (get-version-pointer-ids ctx version)]
    ;; Until the file migrates, the version reads the live fragments
    (t/is (seq shared))
    (t/is (= shared (get-live-pointer-ids ctx)))
    (update-space ctx conj)
    (t/is (cfbs/board-space-data? (stored-data ctx)))
    (t/testing "the migrated pages and components get new fragments"
      (t/is (seq (get-live-pointer-ids ctx)))
      (t/is (empty? (set/intersection shared (get-live-pointer-ids ctx)))))
    (t/testing "the version keeps its page-space data and fragments"
      (t/is (= shared (get-version-pointer-ids ctx version)))
      (t/is (not (cfbs/board-space-data? saved)))
      (t/is (= saved (get-version-data ctx version))))
    (t/testing "a page-space client previews the version as saved"
      (let [out (th/command! {::th/type :get-file-snapshot
                              ::rpc/profile-id profile-id
                              :file-id file-id
                              :id version
                              :features page-features})]
        (t/is (nil? (:error out)))
        (t/is (= saved (:data (fdata/realize-objects nil (:result out)))))))))

(t/deftest restoring-a-version-keeps-a-migrated-file-in-board-space
  (let [{:keys [page-id rect-id] :as ctx} (create-file)
        version (create-version ctx "before")
        saved   (get-version-data ctx version)
        shared  (get-version-pointer-ids ctx version)]
    (update-file ctx 1 [{:type :mod-obj :page-id page-id :id rect-id
                         :operations [{:type :set :attr :name :val "Renamed"}]}]
                 page-features)
    (update-space ctx conj)
    (restore-version ctx version)
    (t/is (contains? (get-stored-features ctx) cfbs/feature))
    (t/is (cfbs/board-space-data? (stored-data ctx)))
    (t/testing "the restored file does not share the version's fragments"
      (t/is (seq (get-live-pointer-ids ctx)))
      (t/is (empty? (set/intersection shared (get-live-pointer-ids ctx)))))
    (t/testing "the version stays as it was saved"
      (t/is (= shared (get-version-pointer-ids ctx version)))
      (t/is (= saved (get-version-data ctx version))))
    (t/testing "a page-space client reads what the version saved"
      (t/is (same-shapes? (get-in saved [:pages-index page-id :objects])
                          (get-objects ctx page-features))))))

(t/deftest restoring-a-version-without-pointer-map-keeps-a-migrated-file-in-board-space
  (with-redefs [cfeat/get-enabled-features
                (constantly (disj cfeat/supported-features cfbs/feature "fdata/pointer-map"))]
    (let [{:keys [page-id rect-id] :as ctx} (create-file)
          version (create-version ctx "before")
          saved   (get-version-data ctx version)]
      (t/is (not (contains? (get-stored-features ctx) "fdata/pointer-map")))
      (t/is (empty? (get-live-pointer-ids ctx)))
      (update-file ctx 1 [{:type :mod-obj :page-id page-id :id rect-id
                           :operations [{:type :set :attr :name :val "Renamed"}]}]
                   page-features)
      (update-space ctx conj)
      (restore-version ctx version)
      (t/is (contains? (get-stored-features ctx) cfbs/feature))
      (t/is (cfbs/board-space-data? (stored-data ctx)))
      (t/is (empty? (get-live-pointer-ids ctx)))
      (t/is (= saved (get-version-data ctx version)))
      (t/is (same-shapes? (get-in saved [:pages-index page-id :objects])
                          (get-objects ctx page-features))))))

(t/deftest restoring-a-board-space-version-keeps-a-page-space-file-in-page-space
  (let [{:keys [page-id] :as ctx} (create-file :features board-features)
        version (create-version ctx "board space")
        saved   (get-version-data ctx version)
        shared  (get-version-pointer-ids ctx version)]
    (t/is (cfbs/board-space-data? saved))
    (t/is (seq shared))
    (update-space ctx disj)
    (restore-version ctx version)
    (t/is (not (contains? (get-stored-features ctx) cfbs/feature)))
    (t/is (not (cfbs/board-space-data? (stored-data ctx))))
    (t/is (empty? (set/intersection shared (get-live-pointer-ids ctx))))
    (t/is (= saved (get-version-data ctx version)))
    (t/is (same-shapes? (cfbs/objects->page-space (get-in saved [:pages-index page-id :objects]))
                        (stored-objects ctx)))))

(t/deftest restoring-a-version-saved-before-a-migration-migrates-it-before-converting
  ;; Converting reads `:frame-id`. A version with a stale one, restored
  ;; into a migrated file, gets the repair before it is converted, as a
  ;; file being migrated does.
  (let [{:keys [page-id board-id other-id rect-id] :as ctx} (create-file)
        before  (get (get-objects ctx page-features) rect-id)
        version (create-stale-version ctx rect-id other-id)]
    (update-space ctx conj)
    (restore-version ctx version)
    (t/testing "the file is stored with every migration of the version and the repair"
      (t/is (= (conj (get-version-migrations ctx version) "0041-repair-stale-frame-ids")
               (get-stored-migrations ctx)))
      (t/is (not (fmg/need-migration? (bfc/get-file th/*system* (:file-id ctx) :migrate? false)))))
    (t/is (cfbs/board-space-data? (stored-data ctx)))
    (t/is (= other-id (get-in (get-version-data ctx version)
                              [:pages-index page-id :objects rect-id :frame-id])))
    (let [rect (get (get-objects ctx page-features) rect-id)]
      (t/is (= board-id (:frame-id rect)))
      (t/is (points-close? before rect))
      (t/is (mth/close? (:rotation before) (:rotation rect) 1e-6)))))

(t/deftest restoring-a-version-with-nothing-pending-converts-it-as-saved
  ;; Only a pending migration checks the data of a version, on a restore
  ;; as on a read: a version with none is converted as it was saved. A
  ;; page name that the file schema rejects shows it.
  (let [{:keys [page-id] :as ctx} (create-file)
        version (create-edited-version ctx #(assoc-in % [:data :pages-index page-id :name] 42))
        saved   (get-version-data ctx version)]
    (update-space ctx conj)
    (restore-version ctx version)
    (let [data (stored-data ctx)]
      (t/is (cfbs/board-space-data? data))
      (t/is (= 42 (get-in data [:pages-index page-id :name])))
      (t/is (same-shapes? (get-in saved [:pages-index page-id :objects])
                          (cfbs/objects->page-space (get-in data [:pages-index page-id :objects])))))))

;; --- Migrating a file with its saved versions

(defn- migrate-file
  [{:keys [file-id]}]
  (fsnap/migrate-to-board-space th/*system* file-id))

(defn- create-system-version
  "A version the system saved, dated for deletion; returns its id."
  [{:keys [profile-id file-id]}]
  (let [file (bfc/get-file th/*system* file-id)]
    (:id (db/tx-run! th/*system* fsnap/create! file
                     {:created-by "system"
                      :profile-id profile-id}))))

(defn- lock-version
  [{:keys [profile-id file-id]} id]
  (db/tx-run! th/*system* (fn [{:keys [::db/conn]}]
                            (fsnap/lock-by! conn file-id id profile-id))))

(defn- get-version-features
  [{:keys [file-id]} id]
  (set (:features (fsnap/get-snapshot th/*system* file-id id))))

(defn- get-version-metadata
  "What the user sees of saved version `id` and the dates of its data
  row."
  [{:keys [file-id]} id]
  {:change (-> (th/db-get :file-change {:file-id file-id :id id} {::db/remove-deleted false})
               (select-keys [:id :label :revn :created-at :created-by :profile-id
                             :locked-by :deleted-at :session-id :kind]))
   :data   (-> (th/db-get :file-data {:file-id file-id :id id :type "snapshot"}
                          {::db/remove-deleted false})
               (select-keys [:created-at :modified-at :deleted-at]))})

(defn- get-fragment-rows
  [{:keys [file-id]}]
  (th/db-query :file-data {:file-id file-id :type "fragment"}))

(defn- close-values?
  "True when `a` and `b` are equal, but for numbers that differ by
  rounding only."
  [a b]
  (cond
    (and (number? a) (number? b))
    (mth/close? a b 1e-6)

    (and (map? a) (map? b))
    (and (= (set (keys a)) (set (keys b)))
         (every? (fn [k] (close-values? (get a k) (get b k))) (keys a)))

    (and (sequential? a) (sequential? b))
    (and (= (count a) (count b))
         (every? true? (map close-values? a b)))

    :else
    (= a b)))

(defn- rename-rect
  [{:keys [page-id rect-id] :as ctx} revn]
  (update-file ctx revn [{:type :mod-obj :page-id page-id :id rect-id
                          :operations [{:type :set :attr :name :val "Renamed"}]}]
               page-features))

(t/deftest migrating-a-file-converts-each-version-into-its-own-copy
  (let [ctx      (create-file)
        first-id (create-version ctx "first")
        ;; Saved with no change since the first: they share every fragment
        same-id  (create-version ctx "same")
        _        (rename-rect ctx 1)
        last-id  (create-version ctx "last")
        auto-id  (create-system-version ctx)
        _        (lock-version ctx same-id)
        ids      [first-id same-id last-id auto-id]
        saved    (into {} (map (juxt identity (partial get-version-data ctx))) ids)
        metadata (into {} (map (juxt identity (partial get-version-metadata ctx))) ids)]
    (t/is (= (get-version-pointer-ids ctx first-id) (get-version-pointer-ids ctx same-id)))
    (t/is (seq (set/intersection (get-live-pointer-ids ctx) (get-version-pointer-ids ctx last-id))))
    (t/is (some? (get-in metadata [same-id :change :locked-by])))
    (t/is (some? (get-in metadata [auto-id :data :deleted-at])))

    (migrate-file ctx)

    (t/is (contains? (get-stored-features ctx) cfbs/feature))
    (t/is (cfbs/board-space-data? (stored-data ctx)))
    (t/testing "each version is stored in board space"
      (doseq [id ids]
        (t/is (cfbs/board-space-data? (get-version-data ctx id)))
        (t/is (contains? (get-version-features ctx id) cfbs/feature))))
    (t/testing "each version reads fragments no other data reads"
      (let [version-ids (map (partial get-version-pointer-ids ctx) ids)
            live-ids    (get-live-pointer-ids ctx)]
        (t/is (every? seq version-ids))
        (t/is (every? #(empty? (set/intersection live-ids %)) version-ids))
        (t/is (= (reduce + (map count version-ids))
                 (count (reduce set/union version-ids))))))
    (t/testing "each version keeps its page form"
      (doseq [id ids]
        (t/is (close-values? (get saved id)
                             (cfbs/data->page-space (get-version-data ctx id))))))
    (t/testing "each version keeps its metadata"
      (doseq [id ids]
        (t/is (= (get metadata id) (get-version-metadata ctx id)))))))

(t/deftest migrating-a-file-without-pointer-map-converts-each-version
  (with-redefs [cfeat/get-enabled-features
                (constantly (disj cfeat/supported-features cfbs/feature "fdata/pointer-map"))]
    (let [ctx      (create-file)
          first-id (create-version ctx "first")
          _        (rename-rect ctx 1)
          last-id  (create-version ctx "last")
          ids      [first-id last-id]
          saved    (into {} (map (juxt identity (partial get-version-data ctx))) ids)]
      (migrate-file ctx)
      (t/is (cfbs/board-space-data? (stored-data ctx)))
      (t/is (empty? (get-live-pointer-ids ctx)))
      (doseq [id ids]
        (t/is (cfbs/board-space-data? (get-version-data ctx id)))
        (t/is (contains? (get-version-features ctx id) cfbs/feature))
        (t/is (not (contains? (get-version-features ctx id) "fdata/pointer-map")))
        (t/is (empty? (get-version-pointer-ids ctx id)))
        (t/is (close-values? (get saved id)
                             (cfbs/data->page-space (get-version-data ctx id))))))))

(t/deftest migrating-a-file-repairs-a-stale-version-before-converting-it
  ;; A version saved before `0041-repair-stale-frame-ids` gets that
  ;; repair in page space, and then the conversion places the shape in
  ;; the board it is in.
  (let [{:keys [page-id board-id other-id rect-id] :as ctx} (create-file)
        before     (get (get-objects ctx page-features) rect-id)
        version    (create-stale-version ctx rect-id other-id)
        migrations (get-version-migrations ctx version)]
    (t/is (not (contains? migrations "0041-repair-stale-frame-ids")))
    (migrate-file ctx)
    (let [snapshot (fsnap/get-snapshot th/*system* (:file-id ctx) version)
          data     (get-version-data ctx version)
          rect     (get-in (cfbs/data->page-space data) [:pages-index page-id :objects rect-id])]
      (t/is (= (conj migrations "0041-repair-stale-frame-ids")
               (get-version-migrations ctx version)))
      (t/is (not (fmg/need-migration? snapshot)))
      (t/is (cfbs/board-space-data? data))
      (t/is (= board-id (:frame-id rect)))
      (t/is (points-close? before rect))
      (t/is (mth/close? (:rotation before) (:rotation rect) 1e-6)))))

(t/deftest restoring-a-migrated-version-converts-nothing
  (let [{:keys [page-id] :as ctx} (create-file)
        version (create-version ctx "before")
        saved   (get-version-data ctx version)]
    (rename-rect ctx 1)
    (migrate-file ctx)
    (let [converted (get-version-data ctx version)
          ids       (get-version-pointer-ids ctx version)]
      (restore-version ctx version)
      (t/is (contains? (get-stored-features ctx) cfbs/feature))
      (t/testing "the file holds the version's data and fragments as stored"
        (t/is (= converted (stored-data ctx)))
        (t/is (= ids (get-live-pointer-ids ctx))))
      (t/is (= converted (get-version-data ctx version)))
      (t/testing "a page-space client reads what the version saved"
        (t/is (same-shapes? (get-in saved [:pages-index page-id :objects])
                            (get-objects ctx page-features)))))))

(t/deftest previewing-a-migrated-version-serves-each-client-its-space
  (let [{:keys [profile-id file-id] :as ctx} (create-file)
        version (create-version ctx "before")
        saved   (get-version-data ctx version)
        preview (fn [features]
                  (let [out (th/command! {::th/type :get-file-snapshot
                                          ::rpc/profile-id profile-id
                                          :file-id file-id
                                          :id version
                                          :features features})]
                    (t/is (nil? (:error out)))
                    (:data (fdata/realize-objects nil (:result out)))))]
    (migrate-file ctx)
    (t/is (close-values? saved (preview page-features)))
    (t/is (= (get-version-data ctx version) (preview board-features)))))

(t/deftest file-gc-after-a-migration-keeps-what-the-file-and-its-versions-read
  (let [ctx      (create-file)
        first-id (create-version ctx "first")
        _        (rename-rect ctx 1)
        last-id  (create-version ctx "last")
        ids      [first-id last-id]
        before   (reduce set/union (get-live-pointer-ids ctx)
                         (map (partial get-version-pointer-ids ctx) ids))]
    (migrate-file ctx)
    (t/is (true? (th/run-task! :file-gc {:file-id (:file-id ctx)})))
    (let [read    (reduce set/union (get-live-pointer-ids ctx)
                          (map (partial get-version-pointer-ids ctx) ids))
          marked  (into #{} (comp (filter (comp some? :deleted-at)) (map :id))
                        (get-fragment-rows ctx))]
      (t/is (seq read))
      (t/is (empty? (set/intersection read before)))
      (t/testing "no fragment that the file or a version reads is marked"
        (t/is (empty? (set/intersection read marked))))
      (t/testing "the fragments they read before the migration are marked"
        (t/is (= before (set/intersection before marked)))))
    (t/testing "each version still restores"
      (doseq [id ids]
        (restore-version ctx id)
        (t/is (= (get-version-data ctx id) (stored-data ctx)))))))

(t/deftest migrating-a-file-without-versions-stores-it-in-board-space
  (let [ctx    (create-file)
        before (get-objects ctx page-features)]
    (migrate-file ctx)
    (t/is (contains? (get-stored-features ctx) cfbs/feature))
    (t/is (cfbs/board-space-data? (stored-data ctx)))
    (t/is (not (fmg/need-migration? (bfc/get-file th/*system* (:file-id ctx) :migrate? false))))
    (t/is (same-shapes? before (get-objects ctx page-features)))))

(t/deftest migrating-a-migrated-file-changes-nothing
  (let [ctx     (create-file)
        version (create-version ctx "before")]
    (migrate-file ctx)
    (let [live-ids    (get-live-pointer-ids ctx)
          version-ids (get-version-pointer-ids ctx version)
          row         (th/db-get :file-change {:file-id (:file-id ctx) :id version})]
      (migrate-file ctx)
      (t/is (= live-ids (get-live-pointer-ids ctx)))
      (t/is (= version-ids (get-version-pointer-ids ctx version)))
      (t/is (= (:updated-at row)
               (:updated-at (th/db-get :file-change {:file-id (:file-id ctx) :id version})))))))

(t/deftest a-version-that-fails-to-migrate-leaves-the-file-as-it-was
  ;; A pending migration checks the data of the version, and this one
  ;; holds a page name the file schema rejects. Nothing is stored, not
  ;; even the file or the version converted before it.
  (let [{:keys [page-id] :as ctx} (create-file)
        good-id  (create-version ctx "good")
        bad-id   (create-edited-version
                  ctx
                  (fn [file]
                    (-> file
                        (assoc-in [:data :pages-index page-id :name] 42)
                        (update :migrations disj "0041-repair-stale-frame-ids"))))
        live-ids (get-live-pointer-ids ctx)
        good     (get-version-pointer-ids ctx good-id)
        bad      (get-version-pointer-ids ctx bad-id)]
    (t/is (thrown? clojure.lang.ExceptionInfo (migrate-file ctx)))
    (t/is (not (contains? (get-stored-features ctx) cfbs/feature)))
    (t/is (not (cfbs/board-space-data? (stored-data ctx))))
    (t/is (= live-ids (get-live-pointer-ids ctx)))
    (t/is (= good (get-version-pointer-ids ctx good-id)))
    (t/is (= bad (get-version-pointer-ids ctx bad-id)))
    (t/is (not (contains? (get-version-features ctx good-id) cfbs/feature)))))

(defn- get-version-updated-at
  [{:keys [file-id]} id]
  (:updated-at (th/db-get :file-change {:file-id file-id :id id} {::db/remove-deleted false})))

(t/deftest migrating-a-file-moves-the-watermark-of-each-version
  ;; `file_change.updated_at` is the watermark of the partition delta
  ;; copies: a converted version must be copied again.
  (let [ctx     (create-file)
        version (create-version ctx "before")
        before  (get-version-updated-at ctx version)]
    (migrate-file ctx)
    (t/is (pos? (compare (get-version-updated-at ctx version) before)))))

(t/deftest migrating-a-file-stored-in-board-space-converts-only-its-versions
  ;; A file that gained the feature when it was stored is in board space
  ;; already, while the versions saved before stay in page space.
  (let [ctx     (create-file)
        version (create-version ctx "before")
        saved   (get-version-data ctx version)]
    (update-space ctx conj)
    (let [live-ids (get-live-pointer-ids ctx)
          data     (stored-data ctx)]
      (migrate-file ctx)
      (t/testing "the file stays as it was stored"
        (t/is (= live-ids (get-live-pointer-ids ctx)))
        (t/is (= data (stored-data ctx))))
      (t/testing "the version gets its own board-space copy"
        (t/is (cfbs/board-space-data? (get-version-data ctx version)))
        (t/is (contains? (get-version-features ctx version) cfbs/feature))
        (t/is (seq (get-version-pointer-ids ctx version)))
        (t/is (empty? (set/intersection live-ids (get-version-pointer-ids ctx version))))
        (t/is (close-values? saved (cfbs/data->page-space (get-version-data ctx version))))))))

(t/deftest migrating-a-deleted-file-converts-it-and-its-versions
  ;; A file in the trash can still be restored, so it migrates too.
  (let [{:keys [file-id] :as ctx} (create-file)
        version (create-version ctx "before")]
    (th/db-update! :file {:deleted-at (ct/now)} {:id file-id})
    (migrate-file ctx)
    (let [file (bfc/get-file th/*system* file-id :include-deleted? true :realize? true)]
      (t/is (contains? (:features file) cfbs/feature))
      (t/is (cfbs/board-space-data? (:data file))))
    (t/is (cfbs/board-space-data? (get-version-data ctx version)))))

(t/deftest migrating-a-file-of-a-team-without-pointer-map-stores-its-versions-without-fragments
  ;; Retiring pointer-map materializes the file and its versions, but a
  ;; version keeps the features it was saved with. The migration stores
  ;; each version as a restore would store it: without fragments.
  (let [ctx      (create-file)
        first-id (create-version ctx "first")
        _        (rename-rect ctx 1)
        last-id  (create-version ctx "last")
        ids      [first-id last-id]
        saved    (into {} (map (juxt identity (partial get-version-data ctx))) ids)]
    (t/is (every? (comp seq (partial get-version-pointer-ids ctx)) ids))
    (with-redefs [cfeat/get-enabled-features
                  (constantly (disj cfeat/supported-features cfbs/feature "fdata/pointer-map"))]
      (pmm/retire-pointer-maps th/*system*)
      (t/is (every? (comp empty? (partial get-version-pointer-ids ctx)) ids))
      (t/is (every? #(contains? (get-version-features ctx %) "fdata/pointer-map") ids))
      (migrate-file ctx)
      (doseq [id ids]
        (t/is (cfbs/board-space-data? (get-version-data ctx id)))
        (t/is (empty? (get-version-pointer-ids ctx id)))
        (t/is (not (contains? (get-version-features ctx id) "fdata/pointer-map")))
        (t/is (close-values? (get saved id)
                             (cfbs/data->page-space (get-version-data ctx id))))))))
