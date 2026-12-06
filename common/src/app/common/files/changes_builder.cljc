;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS SUBSIDIARY SL

(ns app.common.files.changes-builder
  (:require
   [app.common.data :as d]
   [app.common.data.macros :as dm]
   [app.common.files.board-space :as cfbs]
   [app.common.files.changes :as cfc]
   [app.common.files.helpers :as cfh]
   [app.common.files.page-view :as cfpv]
   [app.common.files.tokens :as cfo]
   [app.common.geom.board-space :as gbs]
   [app.common.geom.matrix :as gmt]
   [app.common.geom.point :as gpt]
   [app.common.geom.rect :as grc]
   [app.common.geom.shapes :as gsh]
   [app.common.math :as mth]
   [app.common.schema :as sm]
   [app.common.types.component :as ctk]
   [app.common.types.file :as ctf]
   [app.common.types.path :as path]
   [app.common.types.shape :as cts]
   [app.common.types.shape.layout :as ctl]
   [app.common.types.tokens-lib :as ctob]
   [app.common.types.tokens-status :as ctos]
   [app.common.uuid :as uuid]
   [clojure.datafy :refer [datafy]]))

;; Auxiliary functions to help create a set of changes (undo + redo)
;; TODO: this is a duplicate schema
(def schema:changes
  (sm/register!
   ^{::sm/type ::changes}
   [:map {:title "changes"}
    [:redo-changes vector?]
    [:undo-changes seq?]
    [:origin {:optional true} ::sm/any]
    [:save-undo? {:optional true} boolean?]
    [:stack-undo? {:optional true} boolean?]
    [:undo-group {:optional true} ::sm/any]]))

(def check-changes
  (sm/check-fn schema:changes))

(defn empty-changes
  ([origin page-id]
   (let [changes (empty-changes origin)]
     (with-meta changes
       {::page-id page-id})))
  ([]
   {:redo-changes []     ;; redo-changes is a vector so that conj adds things at the end, in order of execution
    :undo-changes '()})  ;; undo-changes is a list to conj things at the beginning, so they execute in the reverse order when undoing several changes
  ([origin]
   {:redo-changes []
    :undo-changes '()
    :origin origin}))

;; --- Page-space replays, for the board-space check

(def ^:dynamic *record-page-replay*
  "When true, a builder that works in page space over board-space
  objects marks the redo changes it writes with a page replay: a
  function that takes a builder over plain page-space objects and makes
  there the changes a page-space file would get for the same edit. The
  board-space check (`app.common.files.page-shadow`) runs them on its
  page-space copy of the objects. Off by default, and then the builder
  does no extra work."
  false)

(defn get-page-replay
  "The page replay of the edit that wrote `change`, or nil."
  [change]
  (::page-replay (meta change)))

(defn get-page-undo
  "The page replay of the edit whose undo wrote `change`, or nil: undoing
  the edit undoes on a page-space file what its replay did there."
  [change]
  (::page-undo (meta change)))

(defn get-page-replays-after
  "The page replays of the edits that wrote nothing right after
  `change`, in order."
  [change]
  (::page-replays-after (meta change)))

(defn get-page-replays-before
  "The page replays of the edits that wrote nothing before the first
  change of `changes`, in order, each one a map `{:page-id :replay}`.
  Only the builder carries them, so a commit takes them from it."
  [changes]
  (::page-replays-before (meta changes)))

(defn- get-replay-anchor
  "Index of the last redo change of page `page-id` that a replay can
  run after, or nil. `:reg-objects` changes are left out: a commit
  merges them into new changes at its end."
  [redo-changes page-id]
  (loop [index (dec (count redo-changes))]
    (when (>= index 0)
      (let [change (nth redo-changes index)]
        (if (and (= page-id (:page-id change))
                 (nil? (:component-id change))
                 (not= :reg-objects (:type change)))
          index
          (recur (dec index)))))))

(defn- mark-page-replay
  "`redo-changes` with the changes from index `start` on marked with
  `replay`, which stands for the replays they carried."
  [redo-changes start replay]
  (reduce (fn [redo-changes index]
            (update redo-changes index vary-meta
                    (fn [mdata]
                      (-> mdata
                          (assoc ::page-replay replay)
                          (dissoc ::page-replays-after)))))
          redo-changes
          (range start (count redo-changes))))

(defn- mark-page-undo
  "`undo-changes` with its first `n` changes, the ones the edit of
  `replay` wrote (a builder adds undo changes at the front), marked with
  `replay`."
  [undo-changes n replay]
  (if (pos? n)
    (apply list (concat (map #(vary-meta % assoc ::page-undo replay)
                             (take n undo-changes))
                        (drop n undo-changes)))
    undo-changes))

(defn with-page-replay
  "Marks the edit that took the builder `before` to `changes` with the
  page replay `replay` (see `*record-page-replay*`): the redo changes it
  wrote share the replay, which runs once in their place, and its undo
  changes undo what the replay did. With no `before`, the edit made all
  of `changes`, and its replay stands for every replay they carry.

  An edit that wrote nothing keeps its replay too, as a page-space file
  may get changes for it: it runs right after the change before it (see
  `get-page-replays-after`), or before all others when there is none
  (see `get-page-replays-before`)."
  ([changes replay]
   (let [redo-changes (:redo-changes changes)
         undo-changes (:undo-changes changes)]
     (-> changes
         (assoc :redo-changes (mark-page-replay redo-changes 0 replay))
         (assoc :undo-changes (mark-page-undo undo-changes (count undo-changes) replay))
         (vary-meta assoc ::page-replays-before
                    (when (empty? redo-changes)
                      [{:page-id (::page-id (meta changes)) :replay replay}])))))
  ([changes before replay]
   (let [redo-changes (:redo-changes changes)
         start        (count (:redo-changes before))
         added-undo   (- (count (:undo-changes changes)) (count (:undo-changes before)))
         page-id      (::page-id (meta changes))]
     (if (< start (count redo-changes))
       (-> changes
           (assoc :redo-changes (mark-page-replay redo-changes start replay))
           (update :undo-changes mark-page-undo added-undo replay))
       (if-let [index (get-replay-anchor redo-changes page-id)]
         (update changes :redo-changes update index
                 vary-meta update ::page-replays-after (fnil conj []) replay)
         (vary-meta changes update ::page-replays-before (fnil conj [])
                    {:page-id page-id :replay replay}))))))

(defn set-save-undo?
  [changes save-undo?]
  (assoc changes :save-undo? save-undo?))

(defn set-stack-undo?
  [changes stack-undo?]
  (assoc changes :stack-undo? stack-undo?))

(defn set-undo-group
  [changes undo-group]
  (cond-> changes
    (some? undo-group)
    (assoc :undo-group undo-group)))

(defn set-translation?
  [changes translation?]
  (cond-> changes
    translation?
    (assoc :translation? true)))

(defn set-skip-component-sync?
  [changes skip-component-sync?]
  (cond-> changes
    skip-component-sync?
    (assoc :skip-component-sync? true)))

(defn with-page
  [changes page]
  (vary-meta changes assoc
             ::page page
             ::page-id (:id page)))

(defn with-page-id
  [changes page-id]
  (vary-meta changes assoc
             ::page-id page-id))

(defn with-container
  [changes container]
  (if (cfh/page? container)
    (vary-meta changes assoc ::page-id (:id container))
    (vary-meta changes assoc ::component-id (:id container))))

(defn with-objects
  "Sets the objects the builder works on. Given a page view of
  board-space objects (`cfpv/page-objects`), the builder works in page
  space: update functions see page-space shapes, and the shapes and
  values it writes are converted to the space of their boards."
  [changes objects]
  (let [page-view? (cfpv/page-objects? objects)
        fdata      (ctf/make-file-data (uuid/next) uuid/zero)
        fdata      (cond-> (assoc-in fdata [:pages-index uuid/zero :objects]
                                     (cfpv/stored-objects objects))
                     page-view?
                     (assoc-in [:options :board-space] true))]
    (vary-meta changes assoc
               ::file-data fdata
               ::page-view page-view?
               ::applied-changes-count 0)))

(defn with-stored-objects
  "Sets board-space `objects` the builder works on as they are stored:
  update functions see and return shapes in the space of their boards,
  and nothing is converted."
  [changes objects]
  (let [fdata (ctf/make-file-data (uuid/next) uuid/zero)
        fdata (-> (assoc-in fdata [:pages-index uuid/zero :objects]
                            (cfpv/stored-objects objects))
                  (assoc-in [:options :board-space] true))]
    (vary-meta changes assoc
               ::file-data fdata
               ::page-view false
               ::applied-changes-count 0)))

(defn with-file-data
  "Sets the file data the builder works on. With board-space data the
  builder works in page space, as `with-objects` does with a page view."
  [changes fdata]
  (let [page-id (::page-id (meta changes))
        fdata   (cfpv/stored-data fdata)
        fdata   (assoc-in fdata [:pages-index uuid/zero]
                          (get-in fdata [:pages-index page-id]))]
    (vary-meta changes assoc
               ::file-data fdata
               ::page-view (cfbs/board-space-data? fdata)
               ::applied-changes-count 0)))

(defn with-library-data
  [changes data]
  (vary-meta changes assoc
             ::library-data (cfpv/stored-data data)))

(defn amend-last-change
  "Modify the last redo-changes added with an update function."
  [changes f]
  (update changes :redo-changes
          #(conj (pop %) (f (peek %)))))

(defn amend-changes
  "Modify all redo-changes with an update function."
  [changes f]
  (update changes :redo-changes #(mapv f %)))

;; redo-changes is a vector and :undo-changes is a list
(defn concat-changes
  [changes1 changes2]
  (-> changes1
      (update :redo-changes d/concat-vec (:redo-changes changes2))
      (update :undo-changes #(concat (:undo-changes changes2) %))))

; TODO: remove this when not needed
(defn- assert-page-id!
  [changes]
  (assert
   (contains? (meta changes) ::page-id)
   "Give a page-id or call (with-page) before using this function"))

(defn- assert-page!
  [changes]
  (assert
   (contains? (meta changes) ::page)
   "Give a page or call (with-page) before using this function"))

(defn- assert-container-id!
  [changes]
  (assert
   (or (contains? (meta changes) ::page-id)
       (contains? (meta changes) ::component-id))
   "Give a page-id or call (with-container) before using this function"))

(defn- assert-objects!
  [changes]
  (assert
   (contains? (meta changes) ::file-data)
   "Call (with-objects) before using this function"))

(defn- assert-library!
  [changes]
  (assert
   (contains? (meta changes) ::library-data)
   "Call (with-library-data) before using this function"))

(defn- assert-file-data!
  [changes]
  (assert
   (contains? (meta changes) ::file-data)
   "Call (with-file-data) before using this function"))

(defn page-view?
  "True when the builder works in page space over board-space objects."
  [changes]
  (true? (::page-view (meta changes))))

(defn on-container?
  "True when the builder holds the objects of `container`, a page or a
  component, and writes its changes."
  [changes container]
  (let [mdata (meta changes)]
    (and (contains? mdata ::file-data)
         (some? (get container :id))
         (= (get container :id)
            (if (cfh/page? container)
              (get mdata ::page-id)
              (get mdata ::component-id))))))

(defn lookup-stored-objects
  "The builder objects as they are stored."
  [changes]
  (let [data (::file-data (meta changes))]
    (dm/get-in data [:pages-index uuid/zero :objects])))

(defn lookup-objects
  "The builder objects; a page view of them when the builder works in
  page space."
  [changes]
  (let [objects (lookup-stored-objects changes)]
    (if (page-view? changes)
      (cfpv/page-objects objects)
      objects)))

(defn apply-changes-local
  [changes & {:keys [apply-to-library?]}]
  (assert (check-changes changes)
          "expected valid changes")

  (if-let [file-data (and (not (::skip-local? (meta changes)))
                          (::file-data (meta changes)))]
    (let [library-data  (::library-data (meta changes))
          index         (::applied-changes-count (meta changes))
          redo-changes  (:redo-changes changes)
          new-changes   (if (< index (count redo-changes))
                          (->> (subvec (:redo-changes changes) index)
                               (map #(-> %
                                         (assoc :page-id uuid/zero)
                                         (dissoc :component-id))))
                          [])
          new-file-data (cfc/process-changes file-data new-changes)
          new-library-data (if apply-to-library?
                             (cfc/process-changes library-data new-changes)
                             library-data)]
      (vary-meta changes assoc ::file-data new-file-data
                 ::library-data new-library-data
                 ::applied-changes-count (count redo-changes)))
    changes))

(defn skip-local
  "Stop applying changes to the builder objects."
  [changes skip?]
  (vary-meta changes assoc ::skip-local? skip?))

(defn- without-changes-local
  "Append changes through `f` without applying them to the mounted page's
  working state."
  [changes f]
  (if (contains? (meta changes) ::file-data)
    (let [changes (-> changes (apply-changes-local) (f))]
      (vary-meta changes assoc ::applied-changes-count (count (:redo-changes changes))))
    (f changes)))

(defn concat-changes-without-local
  "Append `other` without applying it to the mounted page's working state."
  [changes other]
  (without-changes-local changes #(concat-changes % other)))

;; Page changes

(defn add-empty-page
  [changes id name]
  (-> changes
      (update :redo-changes conj {:type :add-page :id id :name name})
      (update :undo-changes conj {:type :del-page :id id})
      (apply-changes-local)))

(defn add-page
  [changes {:keys [id] :as page}]
  (-> changes
      (update :redo-changes conj {:type :add-page :id id :page (cfpv/stored-container page)})
      (update :undo-changes conj {:type :del-page :id id})
      (apply-changes-local)))

(defn mod-page
  ([changes options]
   (assert-page! changes)
   (let [page (::page (meta changes))]
     (mod-page changes page options)))

  ([changes page {:keys [name background pixel-grid-color pixel-grid-opacity] :as options}]
   (let [change {:type :mod-page :id (:id page)}
         redo   (cond-> change
                  (some? name)
                  (assoc :name name)

                  (some? background)
                  (assoc :background background)

                  (contains? options :background-token)
                  (assoc :background-token (:background-token options))

                  (some? pixel-grid-color)
                  (assoc :pixel-grid-color pixel-grid-color)

                  (some? pixel-grid-opacity)
                  (assoc :pixel-grid-opacity pixel-grid-opacity))

         undo   (cond-> change
                  (some? name)
                  (assoc :name (:name page))

                  (some? background)
                  (assoc :background (:background page))

                  (contains? options :background-token)
                  (assoc :background-token (:background-token page))

                  (some? pixel-grid-color)
                  (assoc :pixel-grid-color (:pixel-grid-color page))

                  (some? pixel-grid-opacity)
                  (assoc :pixel-grid-opacity (:pixel-grid-opacity page)))]

     (-> changes
         (update :redo-changes conj redo)
         (update :undo-changes conj undo)
         (apply-changes-local)))))

(defn set-plugin-data
  ([changes namespace key value]
   (set-plugin-data changes :file nil nil namespace key value))
  ([changes type id namespace key value]
   (set-plugin-data changes type id nil namespace key value))
  ([changes type id page-id namespace key value]
   (assert-file-data! changes)
   (let [data (::file-data (meta changes))
         old-val
         (case type
           :file
           (dm/get-in data [:plugin-data namespace key])

           :page
           (dm/get-in data [:pages-index id :options :plugin-data namespace key])

           :shape
           (dm/get-in data [:pages-index page-id :objects id :plugin-data namespace key])

           :color
           (dm/get-in data [:colors id :plugin-data namespace key])

           :typography
           (dm/get-in data [:typographies id :plugin-data namespace key])

           :component
           (dm/get-in data [:components id :plugin-data namespace key]))

         redo-change
         (cond-> {:type :set-plugin-data
                  :object-type type
                  :namespace namespace
                  :key key
                  :value value}
           (uuid? id)
           (assoc :object-id id)

           (uuid? page-id)
           (assoc :page-id page-id))

         undo-change
         (cond-> {:type :set-plugin-data
                  :object-type type
                  :namespace namespace
                  :key key
                  :value old-val}
           (uuid? id)
           (assoc :object-id id)

           (uuid? page-id)
           (assoc :page-id page-id))]

     (-> changes
         (update :redo-changes conj redo-change)
         (update :undo-changes conj undo-change)
         (apply-changes-local)))))

(defn del-page
  [changes page]
  (let [page-id (:id page)]
    (assert (some? page-id) "page must have a valid :id")
    (-> changes
        (update :redo-changes conj {:type :del-page :id page-id})
        (update :undo-changes conj {:type :add-page :id page-id :page (cfpv/stored-container page)})
        (apply-changes-local))))

(defn move-page
  [changes page-id index prev-index]
  (-> changes
      (update :redo-changes conj {:type :mov-page :id page-id :index index})
      (update :undo-changes conj {:type :mov-page :id page-id :index prev-index})
      (apply-changes-local)))

(defn set-guide
  [changes id guide]
  (assert-page-id! changes)
  (assert-page! changes)
  (let [page-id (::page-id (meta changes))
        page    (::page (meta changes))
        old-val (dm/get-in page [:guides id])]

    (-> changes
        (update :redo-changes conj {:type :set-guide
                                    :page-id page-id
                                    :id id
                                    :params guide})
        (update :undo-changes conj {:type :set-guide
                                    :page-id page-id
                                    :id id
                                    :params old-val}))))

(defn set-flow
  [changes id flow]
  (assert-page-id! changes)
  (assert-page! changes)
  (let [page-id (::page-id (meta changes))
        page    (::page (meta changes))
        old-val (dm/get-in page [:flows id])

        changes (-> changes
                    (update :redo-changes conj {:type :set-flow
                                                :page-id page-id
                                                :id id
                                                :params flow})
                    (update :undo-changes conj {:type :set-flow
                                                :page-id page-id
                                                :id id
                                                :params old-val}))]
    ;; FIXME: not sure if we need this
    (apply-changes-local changes)))

(defn set-comment-thread-position
  [changes {:keys [id frame-id position] :as thread}]
  (assert-page-id! changes)
  (assert-page! changes)
  (let [page-id (::page-id (meta changes))
        page    (::page (meta changes))

        old-val (dm/get-in page [:comment-thread-positions id])

        changes (-> changes
                    (update :redo-changes conj {:type :set-comment-thread-position
                                                :comment-thread-id id
                                                :page-id page-id
                                                :frame-id frame-id
                                                :position position})
                    (update :undo-changes conj {:type :set-comment-thread-position
                                                :page-id page-id
                                                :comment-thread-id id
                                                :frame-id (:frame-id old-val)
                                                :position (:position old-val)}))]
    ;; FIXME: not sure if we need this
    (apply-changes-local changes)))

(defn set-default-grid
  [changes type params]
  (assert-page-id! changes)
  (assert-page! changes)
  (let [page-id (::page-id (meta changes))
        page    (::page (meta changes))
        old-val (dm/get-in page [:grids type])

        changes (update changes :redo-changes conj {:type :set-default-grid
                                                    :page-id page-id
                                                    :grid-type type
                                                    :params params})
        changes (update changes :undo-changes conj {:type :set-default-grid
                                                    :page-id page-id
                                                    :grid-type type
                                                    :params old-val})]
    ;; FIXME: not sure if we need this
    (apply-changes-local changes)))

;; Shape tree changes

(defn add-object
  ([changes obj]
   (add-object changes obj nil))

  ([changes obj {:keys [index ignore-touched] :or {index ::undefined ignore-touched false} :as options}]
   (assert-page-id! changes)
   (assert-objects! changes)
   (let [objects  (lookup-objects changes)
         page-obj obj
         obj      (cond-> (cts/check-shape obj)
                    (not= index ::undefined)
                    (assoc ::index index)

                    ;; Shapes come with page-space geometry
                    (page-view? changes)
                    (as-> $ (cfpv/to-stored objects $)))

         parent   (get objects (:parent-id obj))

         add-change
         {:type           :add-obj
          :id             (:id obj)
          :page-id        (::page-id (meta changes))
          :parent-id      (:parent-id obj)
          :frame-id       (:frame-id obj)
          :index          (::index obj)
          :ignore-touched ignore-touched
          :obj            (dissoc obj ::index)}

         del-change
         {:type :del-obj
          :id (:id obj)
          :page-id (::page-id (meta changes))}

         restore-touched-change
         {:type :mod-obj
          :page-id (::page-id (meta changes))
          :id (:id parent)
          :operations [{:type :set-touched
                        :touched (:touched parent)}]}]

     (-> changes
         (update :redo-changes conj add-change)
         (cond->
          (and (ctk/in-component-copy? parent) (not ignore-touched))
           (update :undo-changes conj restore-touched-change))
         (update :undo-changes conj del-change)
         ;; A page-space file gets the shape as given. `changes` is the
         ;; builder before this call, so its size is the index of
         ;; `add-change`.
         (cond->
          (and *record-page-replay* (page-view? changes))
           (with-page-replay changes
             (fn [builder] (add-object builder page-obj options))))
         (apply-changes-local)))))

(defn add-objects
  ([changes objects]
   (add-objects changes objects nil))

  ([changes objects params]
   (reduce #(add-object %1 %2 params)
           changes
           objects)))

(defn change-parent
  ([changes parent-id shapes]
   (change-parent changes parent-id shapes nil {}))

  ([changes parent-id shapes index]
   (change-parent changes parent-id shapes index {}))

  ([changes parent-id shapes index options]
   (assert-page-id! changes)
   (assert-objects! changes)
   (let [objects (lookup-objects changes)
         parent  (get objects parent-id)

         set-parent-change
         (cond-> {:type :mov-objects
                  :parent-id parent-id
                  :page-id (::page-id (meta changes))
                  :shapes (->> shapes reverse (mapv :id))}

           (some? index)
           (assoc :index index)
           (:allow-altering-copies options)
           (assoc :allow-altering-copies true)
           (:ignore-touched options)
           (assoc :ignore-touched true))

         mk-undo-change
         (fn [undo-changes shape]
           ;; Use the shape as it is in the objects, as the sibling lookup
           ;; does: the given map may predate earlier moves in these changes
           (let [shape        (get objects (:id shape) shape)
                 prev-sibling (cfh/get-prev-sibling objects (:id shape))]
             (conj undo-changes
                   (cond-> {:type :mov-objects
                            :page-id (::page-id (meta changes))
                            :parent-id (:parent-id shape)
                            :shapes [(:id shape)]
                            :after-shape prev-sibling
                            :index 0} ; index is used in case there is no after-shape (moving bottom shapes)
                     (:allow-altering-copies options)
                     (assoc :allow-altering-copies true)))))

         restore-touched-change
         {:type :mod-obj
          :page-id (::page-id (meta changes))
          :id (:id parent)
          :operations [{:type :set-touched
                        :touched (:touched parent)}]}]

     (-> changes
         (update :redo-changes conj set-parent-change)
         (cond->
          (ctk/in-component-copy? parent)
           (update :undo-changes conj restore-touched-change))
         (update :undo-changes #(reduce mk-undo-change % shapes))
         (apply-changes-local)))))

(defn changed-attrs
  "Returns the list of attributes that will change when `update-fn` is applied"
  [object objects update-fn {:keys [attrs with-objects?]}]
  (let [changed?
        (fn [old new attr]
          (let [old-val (get old attr)
                new-val (get new attr)]
            (not= old-val new-val)))

        new-obj
        (if with-objects?
          (update-fn object objects)
          (update-fn object))]

    (when-not (= object new-obj)
      (let [attrs (or attrs (d/concat-set (keys object) (keys new-obj)))]
        (filter (partial changed? object new-obj) attrs)))))

(defn- update-shapes-plain
  [changes ids update-fn {:keys [attrs ignore-geometry? ignore-touched with-objects?]}]
  (let [page-id      (::page-id (meta changes))
        component-id (::component-id (meta changes))
        objects      (lookup-objects changes)

        generate-operations
        (fn [attrs old new]
          (loop [rops  []
                 uops  '()
                 attrs (seq attrs)]
            (if-let [attr (first attrs)]
              (let [old-val (get old attr)
                    new-val (get new attr)
                    changed? (not= old-val new-val)

                    rops
                    (cond-> rops
                      changed?
                      (conj  {:type :set :attr attr :val new-val
                              :ignore-geometry ignore-geometry?
                              :ignore-touched ignore-touched}))

                    uops
                    (cond-> uops
                      changed?
                      (conj  {:type :set :attr attr :val old-val
                              :ignore-touched true}))]

                (recur rops uops (rest attrs)))
              [rops uops])))

        update-shape
        (fn [changes id]
          (let [old-obj (get objects id)
                new-obj (if with-objects? (update-fn old-obj objects) (update-fn old-obj))]
            (if (= old-obj new-obj)
              changes
              (let [[rops uops] (-> (or attrs (d/concat-set (keys old-obj) (keys new-obj)))
                                    (generate-operations old-obj new-obj))

                    uops        (cond-> uops
                                  (seq uops)
                                  (conj {:type :set-touched :touched (:touched old-obj)}))

                    change      (cond-> {:type :mod-obj :id id}
                                  (some? page-id)
                                  (assoc :page-id page-id)

                                  (some? component-id)
                                  (assoc :component-id component-id))]

                (cond-> changes
                  (seq rops)
                  (update :redo-changes conj (assoc change :operations rops))

                  (seq uops)
                  (update :undo-changes conj (assoc change :operations (vec uops))))))))]

    (-> (reduce update-shape changes ids)
        (apply-changes-local))))

;; --- Page-space updates over board-space objects

(declare update-shapes)

(def geometry-attrs
  "The attrs that hold the geometry of a shape, stored in the space of
  its board in a board-space file."
  [:x :y :width :height :selrect :points :transform :transform-inverse :rotation
   :flip-x :flip-y :content :position-data :svg-viewbox])

(def ^:private geometry-attr-set
  (set geometry-attrs))

(defn geometry-attr?
  "True when `attr` holds geometry of `shape`: `:content` only does for
  paths and bools."
  [shape attr]
  (and (contains? geometry-attr-set attr)
       (or (not= attr :content)
           (contains? #{:path :bool} (get shape :type)))))

(defn- board-moved?
  "True when the page-space board `new` has another space than `old`."
  [old new]
  (not (and (identical? (get old :selrect) (get new :selrect))
            (identical? (get old :transform) (get new :transform)))))

(defn- update-shapes-page-view
  "`update-shapes` for a builder that works in page space over
  board-space objects. `update-fn` sees and returns page-space shapes;
  the operations carry the values stored in the space of each shape's
  board.

  Every shape gets its new page-space shape from the objects as they
  were before the batch, and is stored in the space its board has
  after it. When a board in `ids` moves, the shapes inside it that are
  not in `ids` keep their page position, so their stored values change,
  unless `move-frame-contents` is set: then they move with the board
  and need no operation.

  A shape's geometry attrs are written together, and only when one of
  them really changed: a tolerance drops the float error of moving
  values between spaces. An operation whose page value did not change
  only keeps a shape in place while its board moves, so it neither
  counts as a geometry change nor touches."
  [changes ids update-fn {:keys [attrs ignore-geometry? ignore-touched with-objects? move-frame-contents]}]
  (let [page-id      (::page-id (meta changes))
        component-id (::component-id (meta changes))
        stored       (lookup-stored-objects changes)
        objects      (cfpv/page-objects stored)

        updates
        (into []
              (comp (distinct)
                    (keep (fn [id]
                            (when-let [old-obj (get objects id)]
                              (let [new-obj (if with-objects?
                                              (update-fn old-obj objects)
                                              (update-fn old-obj))]
                                [id old-obj new-obj])))))
              ids)

        new-by-id
        (into {} (map (fn [[id _ new-obj]] [id new-obj])) updates)

        attr-set
        (some-> attrs set)

        writes-attr?
        (fn [attr]
          (or (nil? attr-set) (contains? attr-set attr)))

        writes-space?
        (or (writes-attr? :selrect) (writes-attr? :transform))

        worlds
        (volatile! {})

        new-world
        (fn new-world [frame-id depth]
          (if (or (nil? frame-id) (= frame-id uuid/zero) (> depth 256))
            nil
            (let [cached (get @worlds frame-id ::none)]
              (if (not= cached ::none)
                cached
                (let [frame  (get stored frame-id)
                      result (cond
                               (not (cfh/frame-shape? frame))
                               nil

                               ;; A page-space board: its space is its world
                               (and writes-space?
                                    (contains? new-by-id frame-id)
                                    (board-moved? (get objects frame-id) (get new-by-id frame-id)))
                               (gbs/space-matrix (get new-by-id frame-id))

                               move-frame-contents
                               (gbs/multiply (new-world (get frame :frame-id) (inc depth))
                                             (gbs/space-matrix frame))

                               :else
                               (cfpv/frame-world objects frame-id))]
                  (vswap! worlds assoc frame-id result)
                  result)))))

        change-for
        (fn [id]
          (cond-> {:type :mod-obj :id id}
            (some? page-id)
            (assoc :page-id page-id)

            (some? component-id)
            (assoc :component-id component-id)))

        ;; `old-page` and `new-page` are the page-space shapes, or nil for
        ;; a shape kept in place while its board moves
        generate-operations
        (fn [attrs old new old-page new-page scale ignore-geometry ignore-touched]
          (let [geometry-changed?
                (some (fn [attr]
                        (and (geometry-attr? new attr)
                             (not (cfpv/geometry-close? attr (get old attr) (get new attr) scale))))
                      attrs)]
            (loop [rops  []
                   uops  '()
                   attrs (seq attrs)]
              (if-let [attr (first attrs)]
                (let [old-val   (get old attr)
                      new-val   (get new attr)
                      geometry? (geometry-attr? new attr)
                      changed?  (and (or geometry-changed? (not geometry?))
                                     (not= old-val new-val))
                      moved?    (and geometry?
                                     (some? new-page)
                                     (not= (get old-page attr) (get new-page attr)))]
                  (recur (cond-> rops
                           changed?
                           (conj {:type :set :attr attr :val new-val
                                  :ignore-geometry (if (or moved? (not geometry?)) ignore-geometry true)
                                  :ignore-touched (if (or moved? (not geometry?)) ignore-touched true)}))
                         (cond-> uops
                           changed?
                           (conj {:type :set :attr attr :val old-val
                                  :ignore-touched true}))
                         (rest attrs)))
                [rops uops]))))

        add-operations
        (fn [changes id rops uops old-touched]
          (let [uops (cond-> uops
                       (seq uops)
                       (conj {:type :set-touched :touched old-touched}))]
            (cond-> changes
              (seq rops)
              (update :redo-changes conj (assoc (change-for id) :operations rops))

              (seq uops)
              (update :undo-changes conj (assoc (change-for id) :operations (vec uops))))))

        update-shape
        (fn [changes [id old-obj new-obj]]
          (let [old-stored (get stored id)
                frame-id   (if (and (writes-attr? :frame-id)
                                    (not= (get new-obj :frame-id) (get old-obj :frame-id)))
                             (get new-obj :frame-id)
                             (get old-stored :frame-id))
                old-world  (cfpv/frame-world objects (get old-stored :frame-id))
                world      (new-world frame-id 0)
                same-world (and (= frame-id (get old-stored :frame-id))
                                (cfpv/same-matrix? world old-world))]
            (if (and (identical? old-obj new-obj) same-world)
              changes
              (let [new-stored  (if (and same-world (cfbs/same-geometry? old-obj new-obj))
                                  ;; Untouched geometry keeps its stored value
                                  (cfbs/with-stored-geometry new-obj old-stored)
                                  (gbs/transform-geometry new-obj (gbs/inverse world)))
                    scale       (cfpv/matrix-scale world old-world)
                    [rops uops] (generate-operations (or attrs (d/concat-set (keys old-stored) (keys new-stored)))
                                                     old-stored new-stored old-obj new-obj scale
                                                     (boolean ignore-geometry?) ignore-touched)]
                (add-operations changes id rops uops (:touched old-stored))))))

        ;; Shapes inside a moved board that keep their page position
        compensate-board
        (fn [changes [id old-obj _]]
          (if (or move-frame-contents
                  (= id uuid/zero)
                  (not (cfh/frame-shape? old-obj)))
            changes
            (let [old-world (cfpv/frame-world objects id)
                  world     (new-world id 0)]
              (if (cfpv/same-matrix? old-world world)
                changes
                (let [mtx   (gbs/multiply (gbs/inverse world) old-world)
                      scale (cfpv/matrix-scale old-world world)]
                  (reduce
                   (fn [changes member-id]
                     (let [member (get stored member-id)]
                       (if (or (contains? new-by-id member-id)
                               (not= id (get member :frame-id)))
                         changes
                         (let [moved       (gbs/transform-geometry member mtx)
                               [rops uops] (generate-operations geometry-attrs member moved nil nil scale true true)]
                           (add-operations changes member-id rops uops (:touched member))))))
                   changes
                   (cfbs/frame-member-ids stored id)))))))]

    (as-> changes $
      (reduce update-shape $ updates)
      (reduce compensate-board $ updates)
      ;; A page-space file runs `update-fn` on its own shapes and writes
      ;; what changed. With `move-frame-contents` it would move nothing
      ;; else, so those changes carry no replay.
      (cond-> $
        (and *record-page-replay* (not move-frame-contents))
        (with-page-replay changes
          (fn [builder]
            (update-shapes builder ids update-fn
                           {:attrs            attrs
                            :ignore-geometry? ignore-geometry?
                            :ignore-touched   ignore-touched
                            :with-objects?    with-objects?}))))
      (apply-changes-local $))))

(defn update-shapes
  "Calculate the changes and undos to be done when a function is applied to a
  single object.

  When the builder works in page space over board-space objects (see
  `with-objects`), `update-fn` sees page-space shapes and
  `move-frame-contents` makes the contents of a moved board follow it
  (see `update-shapes-page-view`)."
  ([changes ids update-fn]
   (update-shapes changes ids update-fn nil))

  ([changes ids update-fn {:keys [attrs ignore-geometry? ignore-touched with-objects? move-frame-contents]
                           :or {ignore-geometry? false ignore-touched false with-objects? false}}]
   (assert-container-id! changes)
   (assert-objects! changes)
   (let [options {:attrs            attrs
                  :ignore-geometry? ignore-geometry?
                  :ignore-touched   ignore-touched
                  :with-objects?    with-objects?}]
     (if (page-view? changes)
       ;; The ids of shapes the builder does not hold get `update-fn` of
       ;; nil written as it is, as a page-space file writes them.
       (let [stored  (lookup-stored-objects changes)
             missing (into [] (remove #(contains? stored %)) ids)]
         (cond-> (update-shapes-page-view changes ids update-fn
                                          ;; Built anew: some callers pass a vector of
                                          ;; attrs in place of the options map, which
                                          ;; destructures to the defaults.
                                          (assoc options :move-frame-contents move-frame-contents))
           (seq missing)
           (update-shapes-plain missing update-fn options)))
       (update-shapes-plain changes ids update-fn options)))))

(defn- add-remove-objects-changes
  [changes page-id objects ids {:keys [ignore-touched allow-altering-copies]
                                :or {ignore-touched false
                                     allow-altering-copies false}}]
  (let [add-redo-change
        (fn [change-set id]
          (conj change-set
                (cond-> {:type :del-obj
                         :page-id page-id
                         :id id}
                  ignore-touched
                  (assoc :ignore-touched true))))

        ;; Undo restores the shape as stored
        stored (cfpv/stored-objects objects)

        ;; Undo runs the list from its head: deepest first here puts boards
        ;; back before their contents, which are stored in their space
        undo-ids (if (cfpv/page-objects? objects)
                   (sort-by (fn [id] (- (count (cfh/get-parent-ids objects id)))) (vec ids))
                   ids)

        add-undo-change-shape
        (fn [change-set id]
          (let [shape (get stored id)]
            (cond-> change-set
              (some? shape)
              (conj {:type :add-obj
                     :id id
                     :page-id page-id
                     :parent-id (:parent-id shape)
                     :frame-id (:frame-id shape)
                     :index (cfh/get-position-on-parent objects id)
                     :obj (cond-> shape
                            (contains? shape :shapes)
                            (assoc :shapes []))}))))

        add-undo-change-parent
        (fn [change-set id]
          (let [shape (get objects id)
                prev-sibling (cfh/get-prev-sibling objects (:id shape))]
            (cond-> change-set
              (some? shape)
              (conj (cond-> {:type :mov-objects
                             :page-id page-id
                             :parent-id (:parent-id shape)
                             :shapes [id]
                             :after-shape prev-sibling
                             :index 0
                             :ignore-touched true}
                      allow-altering-copies
                      (assoc :allow-altering-copies true))))))]

    (-> changes
        (update :redo-changes #(reduce add-redo-change % ids))
        (update :undo-changes #(as-> % $
                                 (reduce add-undo-change-parent $ ids)
                                 (reduce add-undo-change-shape $ undo-ids))))))

(defn remove-objects
  ([changes ids] (remove-objects changes ids nil))
  ([changes ids options]
   (assert-page-id! changes)
   (assert-objects! changes)
   (-> changes
       (add-remove-objects-changes (::page-id (meta changes))
                                   (lookup-objects changes)
                                   ids
                                   options)
       (apply-changes-local))))

;; FIXME: PERFORMANCE
(defn- add-resize-parents-changes
  [changes page-id objects ids]
  (let [xform   (comp
                 (mapcat #(cons % (cfh/get-parent-ids objects %)))
                 (map (d/getf objects))
                 (filter #(contains? #{:group :bool} (:type %)))
                 (distinct))
        all-parents (sequence xform ids)

        generate-operation
        (fn [operations attr old new]
          (let [old-val (get old attr)
                new-val (get new attr)

                equal?  (cond
                          (and (number? old-val) (number? new-val))
                          (mth/close? old-val new-val)

                          (and (gmt/matrix? old-val) (gmt/matrix? new-val))
                          (gmt/close? old-val new-val)

                          (= attr :points)
                          (every? #(apply gpt/close? %) (d/zip old-val new-val))

                          (= attr :selrect)
                          (grc/close-rect? old-val new-val)

                          :else
                          (= old-val new-val))]
            (if equal?
              operations
              (-> operations
                  (update :rops conj {:type :set :attr attr :val new-val :ignore-touched true})
                  (update :uops conj {:type :set :attr attr :val old-val :ignore-touched true})))))

        resize-parent
        (fn [[changes objects] parent]
          (let [children (->> parent :shapes (map (d/getf objects)))
                resized-parent (cond
                                 (empty? children) ;; a parent with no children will be deleted,
                                 nil               ;; so it does not need resize

                                 (cfh/bool-shape? parent)
                                 (path/update-bool-shape parent objects)

                                 (cfh/group-shape? parent)
                                 ;; FIXME: this functions should be
                                 ;; normalized in the same way as
                                 ;; update-bool in order to make all
                                 ;; this code consistent
                                 (if (:masked-group parent)
                                   (gsh/update-mask-selrect parent children)
                                   (gsh/update-group-selrect parent children)))]
            (if resized-parent
              (let [{rops :rops uops :uops}
                    (reduce #(generate-operation %1 %2 parent resized-parent)
                            {:rops [] :uops []}
                            (keys parent))

                    change {:type :mod-obj
                            :page-id page-id
                            :id (:id parent)}]

                (if (seq rops)
                  [(-> changes
                       (update :redo-changes conj (assoc change :operations rops))
                       (update :undo-changes conj (assoc change :operations uops)))
                   (assoc objects (:id parent) resized-parent)]
                  [changes objects]))
              [changes objects])))]

    (first (reduce resize-parent [changes objects] all-parents))))

(defn resize-parents
  [changes ids]
  (assert-page-id! changes)
  (assert-objects! changes)
  (-> changes
      ;; Groups and bools share the board of their children, so they are
      ;; resized in the space their children are stored in.
      (add-resize-parents-changes (::page-id (meta changes))
                                  (lookup-stored-objects changes)
                                  ids)
      ;; A page-space file resizes them in page space
      (cond->
       (and *record-page-replay* (page-view? changes))
        (with-page-replay changes
          (fn [builder] (resize-parents builder ids))))
      (apply-changes-local)))

;; Library changes

(defn add-color
  [changes color]
  (-> changes
      (update :redo-changes conj {:type :add-color :color color})
      (update :undo-changes conj {:type :del-color :id (:id color)})
      (apply-changes-local)))

(defn update-color
  [changes color]
  (assert-library! changes)
  (let [library-data (::library-data (meta changes))
        prev-color (get-in library-data [:colors (:id color)])]
    (-> changes
        (update :redo-changes conj {:type :mod-color :color color})
        (update :undo-changes conj {:type :mod-color :color prev-color})
        (apply-changes-local))))

(defn delete-color
  [changes color-id]
  (assert-library! changes)
  (let [library-data (::library-data (meta changes))
        prev-color (get-in library-data [:colors color-id])]
    (-> changes
        (update :redo-changes conj {:type :del-color :id color-id})
        (update :undo-changes conj {:type :add-color :color prev-color})
        (apply-changes-local))))

(defn add-media
  [changes object]
  (-> changes
      (update :redo-changes conj {:type :add-media :object object})
      (update :undo-changes conj {:type :del-media :id (:id object)})
      (apply-changes-local)))

(defn update-media
  [changes object]
  (assert-library! changes)
  (let [library-data (::library-data (meta changes))
        prev-object (get-in library-data [:media (:id object)])]
    (-> changes
        (update :redo-changes conj {:type :mod-media :object object})
        (update :undo-changes conj {:type :mod-media :object prev-object})
        (apply-changes-local))))

(defn delete-media
  [changes id]
  (assert-library! changes)
  (let [library-data (::library-data (meta changes))
        prev-object (get-in library-data [:media id])]
    (-> changes
        (update :redo-changes conj {:type :del-media :id id})
        (update :undo-changes conj {:type :add-media :object prev-object})
        (apply-changes-local))))

(defn add-typography
  [changes typography]
  (-> changes
      (update :redo-changes conj {:type :add-typography :typography typography})
      (update :undo-changes conj {:type :del-typography :id (:id typography)})
      (apply-changes-local)))

(defn update-typography
  [changes typography]
  (assert-library! changes)
  (let [library-data (::library-data (meta changes))
        prev-typography (get-in library-data [:typographies (:id typography)])]
    (-> changes
        (update :redo-changes conj {:type :mod-typography :typography typography})
        (update :undo-changes conj {:type :mod-typography :typography prev-typography})
        (apply-changes-local))))

(defn delete-typography
  [changes typography-id]
  (assert-library! changes)
  (let [library-data (::library-data (meta changes))
        prev-typography (get-in library-data [:typographies typography-id])]
    (-> changes
        (update :redo-changes conj {:type :del-typography :id typography-id})
        (update :undo-changes conj {:type :add-typography :typography prev-typography})
        (apply-changes-local))))

(defn add-component
  ([changes id path name updated-shapes main-instance-id main-instance-page]
   (add-component changes id path name updated-shapes main-instance-id main-instance-page nil nil nil))
  ([changes id path name updated-shapes main-instance-id main-instance-page annotation]
   (add-component changes id path name updated-shapes main-instance-id main-instance-page annotation nil nil))
  ([changes id path name updated-shapes main-instance-id main-instance-page annotation variant-id variant-properties & {:keys [apply-changes-local-library?]}]
   (assert-page-id! changes)
   (assert-objects! changes)
   (let [page-id (::page-id (meta changes))
         objects (lookup-objects changes)
         lookupf (d/getf objects)

         mk-change (fn [shape]
                     {:type :mod-obj
                      :page-id page-id
                      :id (:id shape)
                      :operations [{:type :set
                                    :attr :component-id
                                    :val (:component-id shape)}
                                   {:type :set
                                    :attr :component-file
                                    :val (:component-file shape)}
                                   {:type :set
                                    :attr :component-root
                                    :val (:component-root shape)}
                                   {:type :set
                                    :attr :main-instance
                                    :val (:main-instance shape)}
                                   {:type :set
                                    :attr :shape-ref
                                    :val (:shape-ref shape)}
                                   {:type :set
                                    :attr :touched
                                    :val (:touched shape)}]})]
     (-> changes
         (update :redo-changes
                 (fn [redo-changes]
                   (-> redo-changes
                       (conj (cond-> {:type :add-component
                                      :id id
                                      :path path
                                      :name name
                                      :main-instance-id main-instance-id
                                      :main-instance-page main-instance-page
                                      :annotation annotation}
                               (some? variant-id)
                               (assoc :variant-id variant-id)
                               (seq variant-properties)
                               (assoc :variant-properties variant-properties)))
                       (into (map mk-change) updated-shapes))))
         (update :undo-changes
                 (fn [undo-changes]
                   (-> undo-changes
                       (conj {:type :del-component
                              :id id
                              :skip-undelete? true})
                       (into (comp (map :id)
                                   (map lookupf)
                                   (map mk-change))
                             updated-shapes))))

         (apply-changes-local {:apply-to-library? apply-changes-local-library?})))))

(defn update-component
  "Update a component record.

   By default the change carries only component metadata. Shapes stored inside
   the component (deleted components keep them in `:objects`) travel as
   `:mod-obj` changes scoped with `:component-id`, which is what the component
   sync emits. Pass `:objects? true` to put the whole `:objects` map in the
   change: it replaces the stored shapes, or drops them when the map is nil."
  [changes id update-fn & {:keys [apply-changes-local-library? objects?]}]
  (assert-library! changes)
  (let [library-data   (::library-data (meta changes))
        prev-component (get-in library-data [:components id])
        new-component  (update-fn prev-component)]
    (if prev-component
      (-> changes
          (update :redo-changes conj (cond-> {:type :mod-component
                                              :id id
                                              :name (:name new-component)
                                              :path (:path new-component)
                                              :main-instance-id (:main-instance-id new-component)
                                              :main-instance-page (:main-instance-page new-component)
                                              :annotation (:annotation new-component)
                                              :modified-at (:modified-at new-component)}

                                       objects? (assoc :objects (:objects new-component))

                                       (some? (:variant-id new-component))
                                       (assoc :variant-id (:variant-id new-component))
                                       (nil? (:variant-id new-component))
                                       (dissoc :variant-id)
                                       (seq (:variant-properties new-component))
                                       (assoc :variant-properties (:variant-properties new-component))
                                       (not (seq (:variant-properties new-component)))
                                       (dissoc :variant-properties)))
          (update :undo-changes conj (cond-> {:type :mod-component
                                              :id id
                                              :name (:name prev-component)
                                              :path (:path prev-component)
                                              :main-instance-id (:main-instance-id prev-component)
                                              :main-instance-page (:main-instance-page prev-component)
                                              :annotation (:annotation prev-component)}

                                       objects? (assoc :objects (:objects prev-component))

                                       (some? (:variant-id prev-component))
                                       (assoc :variant-id (:variant-id prev-component))
                                       (nil? (:variant-id prev-component))
                                       (dissoc :variant-id)
                                       (seq (:variant-properties prev-component))
                                       (assoc :variant-properties (:variant-properties prev-component))
                                       (not (seq (:variant-properties prev-component)))
                                       (dissoc :variant-properties)))
          (cond-> apply-changes-local-library?
            (apply-changes-local {:apply-to-library? true})))
      changes)))

(defn delete-component
  [changes id page-id]
  (assert-library! changes)
  (-> changes
      (update :redo-changes conj {:type :del-component
                                  :id id})
      (update :undo-changes conj {:type :restore-component
                                  :id id
                                  :page-id page-id})))

(defn restore-component
  [changes id page-id delta]
  (assert-library! changes)
  (-> changes
      (update :redo-changes conj {:type :restore-component
                                  :id id
                                  :page-id page-id})
      (update :undo-changes conj {:type :del-component
                                  :id id
                                  :delta delta})))

;; Design Tokens changes

(defn set-tokens-lib
  [changes tokens-lib]
  (assert-library! changes)
  (let [library-data (::library-data (meta changes))
        prev-tokens-lib (cfo/get-tokens-lib library-data)]
    (-> changes
        (update :redo-changes conj {:type :set-tokens-lib :tokens-lib tokens-lib})
        (update :undo-changes conj {:type :set-tokens-lib :tokens-lib prev-tokens-lib})
        (apply-changes-local))))

(defn set-token [changes set-id token-id token]
  (assert-library! changes)
  (let [library-data (::library-data (meta changes))
        prev-token (some-> (cfo/get-tokens-lib library-data)
                           (ctob/get-token set-id token-id))]
    (-> changes
        (update :redo-changes conj {:type :set-token
                                    :set-id set-id
                                    :token-id token-id
                                    :attrs (datafy token)})
        (update :undo-changes conj {:type :set-token
                                    :set-id set-id
                                    :token-id token-id
                                    :attrs (datafy prev-token)})
        (apply-changes-local))))

(defn set-token-set
  [changes id token-set]
  (assert-library! changes)
  (let [library-data   (::library-data (meta changes))
        prev-token-set (some-> (cfo/get-tokens-lib library-data)
                               (ctob/get-set id))]
    (-> changes
        (update :redo-changes conj {:type :set-token-set
                                    :id id
                                    :attrs (datafy token-set)})
        (update :undo-changes conj {:type :set-token-set
                                    :id id
                                    :attrs (datafy prev-token-set)})
        (apply-changes-local))))

(defn rename-token-set
  [changes id new-name]
  (assert-library! changes)
  (let [library-data   (::library-data (meta changes))
        prev-token-set (some-> (cfo/get-tokens-lib library-data)
                               (ctob/get-set id))]
    (-> changes
        (update :redo-changes conj {:type :set-token-set
                                    :id id
                                    :attrs (datafy (ctob/rename prev-token-set new-name))})
        (update :undo-changes conj {:type :set-token-set
                                    :id id
                                    :attrs (datafy prev-token-set)})
        (apply-changes-local))))

(defn set-token-theme [changes id theme]
  (assert-library! changes)
  (let [library-data (::library-data (meta changes))
        prev-theme (some-> (cfo/get-tokens-lib library-data)
                           (ctob/get-theme id))]
    (-> changes
        (update :redo-changes conj {:type :set-token-theme
                                    :id id
                                    :attrs (datafy theme)})
        (update :undo-changes conj {:type :set-token-theme
                                    :id id
                                    :attrs (datafy prev-theme)})
        (apply-changes-local))))

(defn set-tokens-status
  ([changes tokens-status]
   (assert-library! changes)
   (assert (or (ctos/tokens-status? tokens-status)
               (nil? tokens-status)))
   (let [theme-ids (if tokens-status (ctos/get-active-theme-ids tokens-status) #{})
         set-ids (if tokens-status (ctos/get-active-set-ids tokens-status) #{})
         library-data (::library-data (meta changes))
         prev-tokens-status (cfo/get-tokens-status library-data)
         prev-theme-ids (if prev-tokens-status (ctos/get-active-theme-ids prev-tokens-status) #{})
         prev-set-ids (if prev-tokens-status (ctos/get-active-set-ids prev-tokens-status) #{})]
     (-> changes
         (update :redo-changes conj {:type :set-tokens-status :theme-ids theme-ids :set-ids set-ids})
         (update :undo-changes conj {:type :set-tokens-status :theme-ids prev-theme-ids :set-ids prev-set-ids})
         (apply-changes-local)))))

(defn set-own-tokens-status
  "Keep aside the tokens status of the file's own tokens-lib, or remove it
   when `tokens-status` is nil."
  [changes tokens-status]
  (assert-library! changes)
  (assert (or (ctos/tokens-status? tokens-status)
              (nil? tokens-status)))
  (let [library-data       (::library-data (meta changes))
        prev-tokens-status (cfo/get-own-tokens-status library-data)
        ->change           (fn [tokens-status]
                             {:type :set-own-tokens-status
                              :theme-ids (some-> tokens-status ctos/get-active-theme-ids)
                              :set-ids (some-> tokens-status ctos/get-active-set-ids)})]
    (-> changes
        (update :redo-changes conj (->change tokens-status))
        (update :undo-changes conj (->change prev-tokens-status))
        (apply-changes-local))))

(defn rename-token-set-group
  [changes set-group-path set-group-fname]
  (let [undo-path (ctob/replace-last-path-name set-group-path set-group-fname)
        undo-fname (last set-group-path)]
    (-> changes
        (update :redo-changes conj {:type :rename-token-set-group :set-group-path set-group-path :set-group-fname set-group-fname})
        (update :undo-changes conj {:type :rename-token-set-group :set-group-path undo-path :set-group-fname undo-fname})
        (apply-changes-local))))

(defn move-token-set
  [changes {:keys [from-path to-path before-path before-group? prev-before-path prev-before-group?] :as opts}]
  (-> changes
      (update :redo-changes conj {:type :move-token-set
                                  :from-path from-path
                                  :to-path to-path
                                  :before-path before-path
                                  :before-group before-group?})
      (update :undo-changes conj {:type :move-token-set
                                  :from-path to-path
                                  :to-path from-path
                                  :before-path prev-before-path
                                  :before-group prev-before-group?})
      (apply-changes-local)))

(defn move-token-set-group
  [changes {:keys [from-path to-path before-path before-group? prev-before-path prev-before-group?]}]
  (-> changes
      (update :redo-changes conj {:type :move-token-set-group
                                  :from-path from-path
                                  :to-path to-path
                                  :before-path before-path
                                  :before-group before-group?})
      (update :undo-changes conj {:type :move-token-set-group
                                  :from-path to-path
                                  :to-path from-path
                                  :before-path prev-before-path
                                  :before-group prev-before-group?})
      (apply-changes-local)))

(defn set-base-font-size
  [changes new-base-font-size]
  (assert-file-data! changes)
  (let [file-data  (::file-data (meta changes))
        previous-font-size (ctf/get-base-font-size file-data)]
    (-> changes
        (update :redo-changes conj {:type :set-base-font-size
                                    :base-font-size new-base-font-size})

        (update :undo-changes conj {:type :set-base-font-size
                                    :base-font-size previous-font-size})
        (apply-changes-local))))

(defn set-tokens-source
  [changes library-id]
  (assert-library! changes)
  (let [library-data (::library-data (meta changes))
        file-id      (:id library-data)
        prev-val     (cfo/get-tokens-source library-data)]
    (-> changes
        (update :redo-changes conj {:type :set-tokens-source
                                    :file-id file-id
                                    :library-id library-id})
        (update :undo-changes conj {:type :set-tokens-source
                                    :file-id file-id
                                    :library-id prev-val})
        (apply-changes-local))))

;; Misc changes

(defn reorder-children
  [changes id children]
  (assert-page-id! changes)
  (assert-objects! changes)

  (let [page-id (::page-id (meta changes))
        objects (lookup-objects changes)
        shape (get objects id)
        old-children (:shapes shape)

        redo-change
        {:type :reorder-children
         :parent-id (:id shape)
         :page-id page-id
         :shapes children}

        undo-change
        {:type :reorder-children
         :parent-id (:id shape)
         :page-id page-id
         :shapes old-children}]

    (-> changes
        (update :redo-changes conj redo-change)
        (update :undo-changes conj undo-change)
        (apply-changes-local))))

(defn reorder-grid-children
  [changes ids]
  (assert-page-id! changes)
  (assert-objects! changes)

  (let [page-id (::page-id (meta changes))
        objects (lookup-objects changes)

        reorder-grid
        (fn [changes grid]
          (let [old-shapes (:shapes grid)
                grid       (ctl/reorder-grid-children grid)
                new-shapes (->> (:shapes grid)
                                (filterv #(contains? objects %)))

                redo-change
                {:type :reorder-children
                 :parent-id (:id grid)
                 :page-id page-id
                 :shapes new-shapes}

                undo-change
                {:type :reorder-children
                 :parent-id (:id grid)
                 :page-id page-id
                 :shapes old-shapes}]
            (-> changes
                (update :redo-changes conj redo-change)
                (update :undo-changes conj undo-change)
                (apply-changes-local))))

        changes
        (->> ids
             (map (d/getf objects))
             (filter ctl/grid-layout?)
             ;; Component sync owns copy child ordering.
             (remove ctk/in-component-copy?)
             (reduce reorder-grid changes))]

    changes))

(defn get-library-data
  "The library data after the changes so far, read with page geometry."
  [changes]
  (cfpv/page-data (::library-data (meta changes))))

(defn get-objects
  "The builder objects after the changes so far; a page view of them
  when the builder works in page space."
  [changes]
  (lookup-objects changes))

(defn get-page
  [changes]
  (::page (meta changes)))

(defn get-page-id
  [changes]
  (::page-id (meta changes)))


(defn set-text-content
  [changes id content prev-content]
  (assert-page-id! changes)
  (let [page-id (::page-id (meta changes))

        redo-change
        {:type :mod-obj
         :page-id page-id
         :id id
         :operations [{:type :set :attr :content :val content}]}

        undo-change
        {:type :mod-obj
         :page-id page-id
         :id id
         :operations [{:type :set :attr :content :val prev-content}]}]

    (-> changes
        (update :redo-changes conj redo-change)
        (update :undo-changes conj undo-change))))
