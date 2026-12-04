;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS SUBSIDIARY SL

(ns app.worker.snap
  "Data structure that holds and retrieves the data to make the snaps.
   Internally is implemented with a balanced binary tree that queries by range.
   https://en.wikipedia.org/wiki/Range_tree"
  (:require
   [app.common.data :as d]
   [app.common.data.macros :as dm]
   [app.common.files.helpers :as cfh]
   [app.common.files.page-diff :as diff]
   [app.common.geom.board-space :as gbs]
   [app.common.geom.grid :as gg]
   [app.common.geom.snap :as snap]
   [app.common.types.shape-tree :as ctst]
   [app.common.types.shape.layout :as ctl]
   [app.common.uuid :as uuid]
   [app.util.range-tree :as rt]))

(def snap-attrs [:frame-id :x :y :width :height :hidden :selrect :grids])

;; PRIVATE FUNCTIONS

(defn- make-insert-tree-data
  "Inserts all data in it's corresponding axis bucket"
  [shape-data axis]
  (fn [tree]
    (let [tree (or tree (rt/make-tree))

          insert-data
          (fn [tree data]
            (rt/insert tree (get-in data [:pt axis]) data))]

      (reduce insert-data tree shape-data))))

(defn- make-delete-tree-data
  "Removes all data in it's corresponding axis bucket"
  [shape-data axis]
  (fn [tree]
    (let [tree (or tree (rt/make-tree))

          remove-data
          (fn [tree data]
            (rt/remove tree (get-in data [:pt axis]) data))]

      (reduce remove-data tree shape-data))))

(defn- add-root-frame
  [page-data]
  (let [frame-id uuid/zero]

    (-> page-data
        (assoc-in [frame-id :x] (rt/make-tree))
        (assoc-in [frame-id :y] (rt/make-tree)))))

(defn get-grids-snap-points
  [frame coord]
  (if (ctst/rotated-frame? frame)
    []
    (let [grid->snap (fn [[grid-type position]]
                       {:type :layout
                        :id (:id frame)
                        :grid grid-type
                        :pt position})]
      (->> (:grids frame)
           (mapcat (fn [grid]
                     (->> (gg/grid-snap-points frame grid coord)
                          (mapv #(vector (:type grid) %)))))
           (mapv grid->snap)))))

(defn- add-frame
  [space objects page-data frame]
  (let [frame-id    (:id frame)
        parent-id   (:parent-id frame)

        frame-data  (if (:blocked frame)
                      []
                      (->> ((:snap-points space) frame)
                           (mapv #(array-map :type :shape
                                             :id frame-id
                                             :pt %))))
        grid-frame  (when (d/not-empty? (:grids frame))
                      ((:grid-frame space) frame))
        grid-x-data (if (some? grid-frame) (get-grids-snap-points grid-frame :x) [])
        grid-y-data (if (some? grid-frame) (get-grids-snap-points grid-frame :y) [])]

    (cond-> page-data
      (and (not (ctl/any-layout-descent? objects frame))
           (not (:hidden frame))
           (not (cfh/hidden-parent? objects frame-id)))

      (-> ;; Update root frame information
       (assoc-in [uuid/zero :objects-data frame-id] frame-data)
       (update-in [parent-id :x] (make-insert-tree-data frame-data :x))
       (update-in [parent-id :y] (make-insert-tree-data frame-data :y))

       ;; Update frame information
       (assoc-in  [frame-id :objects-data frame-id] (d/concat-vec frame-data grid-x-data grid-y-data))
       (update-in [frame-id :x] #(or % (rt/make-tree)))
       (update-in [frame-id :y] #(or % (rt/make-tree)))
       (update-in [frame-id :x] (make-insert-tree-data (d/concat-vec frame-data grid-x-data) :x))
       (update-in [frame-id :y] (make-insert-tree-data (d/concat-vec frame-data grid-y-data) :y))))))

(defn- add-shape
  [space objects page-data shape]
  (let [frame-id    (:frame-id shape)
        snap-points (if (:blocked shape)
                      []
                      ((:snap-points space) shape))
        shape-data  (->> snap-points
                         (mapv #(array-map
                                 :type :shape
                                 :id (:id shape)
                                 :pt %)))]
    (cond-> page-data
      (and (not (ctl/any-layout-descent? objects shape))
           (not (:hidden shape))
           (not (cfh/hidden-parent? objects (:id shape))))
      (-> (assoc-in [frame-id :objects-data (:id shape)] shape-data)
          (update-in [frame-id :x] (make-insert-tree-data shape-data :x))
          (update-in [frame-id :y] (make-insert-tree-data shape-data :y))))))

(defn- add-guide
  [space objects page-data guide]

  (let [frame ((:page-frame space) (:frame-id guide))
        guide-data (->> (snap/guide->snap-points guide frame)
                        (mapv #(array-map
                                :type :guide
                                :id (:id guide)
                                :axis (:axis guide)
                                :frame-id (:frame-id guide)
                                :pt %)))]
    (if-let [frame-id (:frame-id guide)]
      ;; Guide inside frame, we add the information only on that frame
      (cond-> page-data
        (and (not (:hidden frame))
             (not (cfh/hidden-parent? objects frame-id)))
        (-> (assoc-in [frame-id :objects-data (:id guide)] guide-data)
            (update-in [frame-id (:axis guide)] (make-insert-tree-data guide-data (:axis guide)))))

      ;; Guide outside the frame. We add the information in the global guides data
      (-> page-data
          (assoc-in [:guides :objects-data (:id guide)] guide-data)
          (update-in [:guides (:axis guide)] (make-insert-tree-data guide-data (:axis guide)))))))

(defn- remove-frame
  [page-data frame]
  (let [frame-id (:id frame)
        root-data (get-in page-data [uuid/zero :objects-data frame-id])]
    (-> page-data
        (d/dissoc-in [uuid/zero :objects-data frame-id])
        (update-in [uuid/zero :x] (make-delete-tree-data root-data :x))
        (update-in [uuid/zero :y] (make-delete-tree-data root-data :y))
        (dissoc frame-id))))

(defn- remove-shape
  [page-data shape]

  (let [frame-id (:frame-id shape)
        shape-data (get-in page-data [frame-id :objects-data (:id shape)])]
    (-> page-data
        (d/dissoc-in [frame-id :objects-data (:id shape)])
        (update-in [frame-id :x] (make-delete-tree-data shape-data :x))
        (update-in [frame-id :y] (make-delete-tree-data shape-data :y)))))

(defn- remove-guide
  [page-data guide]
  (if-let [frame-id (:frame-id guide)]
    (let [guide-data (get-in page-data [frame-id :objects-data (:id guide)])]
      (-> page-data
          (d/dissoc-in [frame-id :objects-data (:id guide)])
          (update-in [frame-id (:axis guide)] (make-delete-tree-data guide-data (:axis guide)))))

    ;; Guide outside the frame. We add the information in the global guides data
    (let [guide-data (get-in page-data [:guides :objects-data (:id guide)])]
      (-> page-data
          (d/dissoc-in [:guides :objects-data (:id guide)])
          (update-in [:guides (:axis guide)] (make-delete-tree-data guide-data (:axis guide)))))))

(defn- update-frame
  [space objects page-data [_ new-frame]]
  (let [frame-id (:id new-frame)
        root-data (get-in page-data [uuid/zero :objects-data frame-id])
        frame-data (get-in page-data [frame-id :objects-data frame-id])]
    (as-> page-data $
      (update-in $ [uuid/zero :x] (make-delete-tree-data root-data :x))
      (update-in $ [uuid/zero :y] (make-delete-tree-data root-data :y))
      (update-in $ [frame-id :x]  (make-delete-tree-data frame-data :x))
      (update-in $ [frame-id :y]  (make-delete-tree-data frame-data :y))
      (add-frame space objects $ new-frame))))

(defn- update-shape
  [space objects page-data [old-shape new-shape]]
  (as-> page-data $
    (remove-shape $ old-shape)
    (add-shape space objects $ new-shape)))

(defn- update-guide
  [space objects page-data [old-guide new-guide]]
  (as-> page-data $
    (remove-guide $ old-guide)
    (add-guide space objects $ new-guide)))

;; How the index reads the shapes it is given: `:snap-points` gives the
;; page snap points of a shape, `:grid-frame` the page geometry of a
;; board with grids, and `:page-frame` the page geometry of the board of
;; a frame id, which guides read.

(defn- page-space
  "Reads page-space shapes of `objects`."
  [objects]
  {:snap-points snap/shape->snap-points
   :grid-frame  identity
   :page-frame  #(get objects %)})

(defn- to-page
  "A function from a shape of board-space objects to the shape with its
  page geometry. `world` gives the world matrix of a frame id (see
  `cfbs/world-matrices`)."
  [world]
  #(gbs/transform-geometry % (world (dm/get-prop % :frame-id))))

(defn- board-space
  "Reads the shapes of board-space `objects` as stored. A shape whose
  space is a translation on the page has its snap points moved, and is
  not converted; in other spaces only its box is converted."
  [objects world]
  (let [to-page (to-page world)]
    {:snap-points (fn [shape]
                    (let [mtx (world (dm/get-prop shape :frame-id))]
                      (cond
                        (nil? mtx)
                        (snap/shape->snap-points shape)

                        (gbs/translation-only? mtx)
                        (snap/shape->snap-points shape (dm/get-prop mtx :e) (dm/get-prop mtx :f))

                        :else
                        (snap/shape->snap-points (gbs/transform-box shape mtx)))))
     :grid-frame  to-page
     :page-frame  #(some-> (get objects %) to-page)}))

(defn- page-box
  "A function from a shape of board-space objects to the shape with the
  page geometry snapping reads: its box, or its whole geometry for a
  board with grids. `world` gives the world matrix of a frame id."
  [world]
  (fn [shape]
    (let [mtx (world (dm/get-prop shape :frame-id))]
      (if (and ^boolean (cfh/frame-shape? shape)
               ^boolean (d/not-empty? (:grids shape)))
        (gbs/transform-geometry shape mtx)
        (gbs/transform-box shape mtx)))))

(defn- page-data
  "Snap data of the `frames`, `shapes` and `guides` of a page, read as
  `space` says. `objects` holds the page tree."
  [space objects frames shapes guides]
  (as-> {} $
    (add-root-frame $)
    (reduce (partial add-frame space objects) $ frames)
    (reduce (partial add-shape space objects) $ shapes)
    (reduce (partial add-guide space objects) $ guides)))

(defn- update-page-data
  "`page-data` updated with the page `diff` (see
  `diff/calculate-page-diff`), whose shapes are read as `space` says.
  `objects` holds the new page tree."
  [page-data diff space objects]
  (let [{:keys [change-frame-shapes
                change-frame-guides
                removed-frames
                removed-shapes
                removed-guides
                updated-frames
                updated-shapes
                updated-guides
                new-frames
                new-shapes
                new-guides]}
        diff]

    (as-> page-data $
      (reduce (partial update-shape space objects) $ change-frame-shapes)
      (reduce remove-frame   $ removed-frames)
      (reduce remove-shape   $ removed-shapes)
      (reduce (partial update-frame space objects) $ updated-frames)
      (reduce (partial update-shape space objects) $ updated-shapes)
      (reduce (partial add-frame space objects)    $ new-frames)
      (reduce (partial add-shape space objects)    $ new-shapes)

      ;; Guides functions. Need objects to get its frame data
      (reduce remove-guide                         $ removed-guides)
      (reduce (partial update-guide space objects) $ change-frame-guides)
      (reduce (partial update-guide space objects) $ updated-guides)
      (reduce (partial add-guide space objects)    $ new-guides))))

;; PUBLIC API

(defn make-snap-data
  "Creates an empty snap index"
  []
  {})

(defn add-page
  "Adds page information"
  [snap-data {:keys [objects guides] :as page}]
  (let [frames (ctst/get-frames objects)
        shapes (->> (vals objects)
                    (remove cfh/frame-shape?))]
    (assoc snap-data (:id page)
           (page-data (page-space objects) objects frames shapes (vals guides)))))

(defn add-board-space-page
  "Adds a page whose objects are in board space. `world` gives the world
  matrix of a frame id (see `cfbs/world-matrices`)."
  [snap-data {:keys [objects guides] :as page} world]
  (let [frames (ctst/get-frames objects)
        shapes (->> (vals objects)
                    (remove cfh/frame-shape?))]
    (assoc snap-data (:id page)
           (page-data (board-space objects world) objects frames shapes (vals guides)))))

(defn update-page
  "Updates a previously inserted page with new data. Only the objects in
  `object-ids` are checked for changes."
  [snap-data old-page page object-ids]

  (if (contains? snap-data (:id page))
    (update snap-data (:id page) update-page-data
            (diff/calculate-page-diff old-page page snap-attrs object-ids)
            (page-space (:objects page))
            (:objects page))

    ;; Page doesn't exist, we create a new entry
    (add-page snap-data page)))

(defn- page-boxes
  "The shapes of `ids` in board-space `objects` with the page geometry
  snapping reads."
  [objects world ids]
  (let [page-box (page-box world)]
    (persistent!
     (reduce (fn [result id]
               (if-let [shape (get objects id)]
                 (assoc! result id (page-box shape))
                 result))
             (transient {})
             ids))))

(defn update-board-space-page
  "Updates a page whose objects are in board space. Only the objects in
  `object-ids`, the shapes whose page geometry may have changed (see
  `cfbs/page-changed-ids`), are checked for changes. `old-world` and
  `world` give the world matrix of a frame id in `old-page` and `page`."
  [snap-data old-page page old-world world object-ids]
  (if (contains? snap-data (:id page))
    (let [objects (:objects page)
          to-page (to-page world)]
      ;; The diff compares the page geometry of the shapes, which
      ;; `page-box` gives them
      (update snap-data (:id page) update-page-data
              (diff/calculate-page-diff
               (assoc old-page :objects (page-boxes (:objects old-page) old-world object-ids))
               (assoc page :objects (page-boxes objects world object-ids))
               snap-attrs
               object-ids)
              (assoc (page-space objects)
                     :page-frame #(some-> (get objects %) to-page))
              objects))

    (add-board-space-page snap-data page world)))

(defn query
  "Retrieve the shape data for the snaps in that range"
  [snap-data page-id frame-id axis [from to]]

  (d/concat-vec
   (-> snap-data
       (get-in [page-id frame-id axis])
       (rt/range-query from to))

   (-> snap-data
       (get-in [page-id :guides axis])
       (rt/range-query from to))))
