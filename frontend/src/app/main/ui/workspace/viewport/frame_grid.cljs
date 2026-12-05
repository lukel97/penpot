;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS SUBSIDIARY SL

(ns app.main.ui.workspace.viewport.frame-grid
  (:require
   [app.common.data :as d]
   [app.common.data.macros :as dm]
   [app.common.files.helpers :as cfh]
   [app.common.files.page-view :as cfpv]
   [app.common.geom.board-space :as gbs]
   [app.common.geom.grid :as gg]
   [app.common.geom.rect :as grc]
   [app.common.math :as mth]
   [app.common.types.shape-tree :as ctst]
   [app.common.uuid :as uuid]
   [app.main.refs :as refs]
   [app.main.ui.workspace.viewport.rulers :as rulers]
   [okulary.core :as l]
   [rumext.v2 :as mf]))

(mf/defc square-grid* [{:keys [frame zoom grid]}]
  (let [grid-id (mf/use-memo #(uuid/next))
        {:keys [size] :as params} (-> grid :params)
        {color-value :color color-opacity :opacity} (-> grid :params :color)
        ;; Support for old color format
        color-value (or color-value (:value (get-in grid [:params :color :value])))]

    [:g.grid
     [:defs
      [:pattern {:id grid-id
                 :x (:x frame)
                 :y (:y frame)
                 :width size
                 :height size
                 :pattern-units "userSpaceOnUse"}
       [:path {:d (str "M " size " " 0 " "
                       "L " 0 " " 0 " " 0 " " size " ")
               :style {:fill "none"
                       :stroke color-value
                       :stroke-opacity color-opacity
                       :stroke-width (str (/ 1 zoom))}}]]]

     [:rect {:x (:x frame)
             :y (:y frame)
             :width (:width frame)
             :height (:height frame)
             :fill (str "url(#" grid-id ")")}]]))

(mf/defc layout-grid*
  [{:keys [key frame grid zoom]}]
  (let [{color-value :color color-opacity :opacity} (-> grid :params :color)
        ;; Support for old color format
        color-value (or color-value (:value (get-in grid [:params :color :value])))
        gutter (gg/grid-gutter frame grid)
        gutter? (and (not (nil? gutter)) (not (mth/almost-zero? gutter)))]

    [:g.grid
     (for [[idx {:keys [x y width height] :as area}] (d/enumerate (gg/grid-areas frame grid))]
       (cond
         gutter?
         [:rect {:key (str key "-" x "-" y)
                 :x x
                 :y y
                 :width (- (+ x width) x)
                 :height (- (+ y height) y)
                 :style {:fill color-value
                         :stroke-width 0
                         :opacity color-opacity}}]

         (and (not gutter?) (= :column (:type grid)))
         [:*
          (when (= idx 0)
            [:line {:key (str key "-" x "-" y "-start")
                    :x1 x
                    :y1 y
                    :x2 x
                    :y2 (+ y height)
                    :style {:stroke color-value
                            :stroke-width (/ 1 zoom)
                            :strokeOpacity color-opacity
                            :fill "none"}}])

          [:line {:key (str key "-" x "-" y "-end")
                  :x1 (+ x width)
                  :y1 y
                  :x2 (+ x width)
                  :y2 (+ y height)
                  :style {:stroke color-value
                          :stroke-width (/ 1 zoom)
                          :strokeOpacity color-opacity
                          :fill "none"}}]]

         (and (not gutter?) (= :row (:type grid)))
         [:*
          (when (= idx 0)
            [:line {:key (str key "-" x "-" y "-start")
                    :x1 x
                    :y1 y
                    :x2 (+ x width)
                    :y2 y
                    :style {:stroke color-value
                            :stroke-width (/ 1 zoom)
                            :strokeOpacity color-opacity
                            :fill "none"}}])

          [:line {:key (str key "-" x "-" y "-end")
                  :x1 x
                  :y1 (+ y height)
                  :x2 (+ x width)
                  :y2 (+ y height)
                  :style {:stroke color-value
                          :stroke-width (/ 1 zoom)
                          :strokeOpacity color-opacity
                          :fill "none"}}]]))]))

(defn- clips?
  "True when `parent`, a parent of a frame, clips the frame's grids."
  [parent]
  (and (not (cfh/root? parent))
       (cfh/frame-shape? parent)
       (not (:show-content parent))))

(def ^:private min-clip-size
  "The least width grc gives a rect."
  0.01)

(defn- clip-to
  "The part of `area` that `bounds` shows, nil when that part is no
  wider or taller than `min-clip-size`. Of two rects that do not overlap
  grc/clip-rect gives the gap between them, and of two that only touch,
  or overlap by float noise, a rect `min-clip-size` wide: either lets a
  sliver of the grid show outside `bounds`."
  [area bounds]
  (let [x1 (mth/max (dm/get-prop area :x1) (dm/get-prop bounds :x1))
        y1 (mth/max (dm/get-prop area :y1) (dm/get-prop bounds :y1))
        x2 (mth/min (dm/get-prop area :x2) (dm/get-prop bounds :x2))
        y2 (mth/min (dm/get-prop area :y2) (dm/get-prop bounds :y2))]
    (when (and (> (- x2 x1) min-clip-size)
               (> (- y2 y1) min-clip-size))
      (grc/make-rect x1 y1 (- x2 x1) (- y2 y1)))))

(defn frame-clip-area
  "The area of `frame` that its `parents` show, nil when the boards
  among them that clip hide it wholly."
  [{:keys [selrect]} parents]
  (reduce
   (fn [area parent]
     (if (clips? parent)
       (or (clip-to area (:selrect parent)) (reduced nil))
       area))
   selrect
   parents))

(defn- check-grid-props
  [new-props old-props]
  (and (identical? (unchecked-get new-props "frame")
                   (unchecked-get old-props "frame"))
       (= (unchecked-get new-props "zoom")
          (unchecked-get old-props "zoom"))
       (= (unchecked-get new-props "hidden")
          (unchecked-get old-props "hidden"))
       (= (unchecked-get new-props "clip")
          (unchecked-get old-props "clip"))))

(mf/defc grid-display-frame*
  "The grids of `frame`. While its frame moves the grids are hidden,
  not removed, so the drop shows them again without building them anew."
  {::mf/wrap [#(mf/memo' % check-grid-props)]}
  [{:keys [frame zoom hidden clip]}]
  (let [frame-id (:id frame)
        clip-id  (dm/str frame-id "-grid-clip")]

    [:g {:clip-path (dm/fmt "url(#%)" clip-id)
         :opacity (when ^boolean hidden 0)}
     [:defs
      ;; Without a clip area the clip path is empty and hides the grids
      [:clipPath {:id clip-id}
       (when (some? clip)
         [:rect {:x (:x clip)
                 :y (:y clip)
                 :width (:width clip)
                 :height (:height clip)}])]]

     (for [[index grid] (->> (:grids frame)
                             (filter :display)
                             (map-indexed vector))]
       (let [props #js {:key (str (:id frame) "-grid-" index)
                        :frame frame
                        :zoom zoom
                        :grid grid}]
         (case (:type grid)
           :square [:> square-grid* props]
           :column [:> layout-grid* props]
           :row    [:> layout-grid* props])))]))

(defn has-grid?
  [{:keys [grids]}]
  (and (some? grids)
       (d/not-empty? (->> grids (filter :display)))))

(defn- get-grid-frame-ids
  "Ids of the frames of `objects` that show a grid."
  [objects]
  (into [] (comp (filter has-grid?) (map :id)) (ctst/get-frames objects)))

(defn get-grid-frame
  "The frame `id` of the page view `objects`, the ids of its parents
  and the area of it they show. The parents are structure, so they are
  read from the `stored` objects: only those that clip are read in page
  space."
  [stored objects id]
  (when-let [frame (get objects id)]
    (let [parents (cfh/get-parent-ids stored id)]
      {:frame   frame
       :parents parents
       :clip    (frame-clip-area frame
                                 (into []
                                       (comp (filter #(clips? (get stored %)))
                                             (keep (d/getf objects)))
                                       parents))})))

;; --- Grids in the space of their top board

(def ^:private max-depth
  "Frame chains deeper than this are broken data."
  256)

(defn- get-top-board-id
  "Id of the outermost board among `parents`, parent ids of a shape of
  `objects` from the nearest one, the root left out; nil when there is
  none."
  [objects parents]
  (reduce (fn [top-id id]
            (let [shape (get objects id)]
              (if (and (cfh/frame-shape? shape) (not (cfh/root? shape)))
                id
                top-id)))
          nil
          parents))

(defn get-grid-frame-tree
  "The frames of `objects` that show a grid, in order, each one as
  `{:id :top-id :below :above}`: `:top-id` is the outermost board that
  holds it, nil when none does, `:below` lists the ids of its parents
  under that board and `:above` the parents of the board, such as the
  groups that hold it, the root left out. Only the structure of
  `objects` decides it."
  [objects]
  (into []
        (map (fn [id]
               (let [parents (cfh/get-parent-ids objects id)
                     top-id  (get-top-board-id objects parents)]
                 {:id     id
                  :top-id top-id
                  :below  (when (some? top-id)
                            (into [] (take-while #(not= top-id %)) parents))
                  :above  (when (some? top-id)
                            (into []
                                  (comp (drop-while #(not= top-id %))
                                        (drop 1)
                                        (remove #(= uuid/zero %)))
                                  parents))})))
        (get-grid-frame-ids objects)))

(def ^:private grid-frame-tree
  "Grids are not geometry, so the frames that show one are found in the
  stored objects: a move converts no frame to page space, and a change
  of geometry alone keeps the previous tree."
  (l/derived (ctst/memoize-structure get-grid-frame-tree) refs/workspace-stored-page-objects =))

(defn- get-matrix-to-top
  "The matrix from the space of board `frame-id` of board-space `stored`
  to the space of its parent board `top-id`: the product of the spaces
  of the boards between them, nil for the identity."
  [stored top-id frame-id]
  (loop [id     frame-id
         matrix nil
         depth  0]
    (if (or (nil? id) (= id top-id) (= id uuid/zero) (> depth max-depth))
      matrix
      (let [board (get stored id)]
        (recur (dm/get-prop board :frame-id)
               (gbs/multiply (gbs/space-matrix board) matrix)
               (inc depth))))))

(defn- get-local-grid-frame
  "The grid frame `id` of board-space `stored` like `get-grid-frame`
  gives it, in the space of `top`, its top board, from the stored
  objects alone: `below` are the ids of its parents under `top`. Only
  the shapes between the frame and `top` and the size of `top` decide
  it, so it stays the same while `top` moves."
  [stored top below id]
  (let [top-id (dm/get-prop top :id)
        local  (fn [shape]
                 (gbs/transform-geometry shape (get-matrix-to-top stored top-id (dm/get-prop shape :frame-id))))
        frame  (local (get stored id))]
    {:frame   frame
     :parents below
     :clip    (frame-clip-area frame
                               (-> []
                                   (into (comp (keep (d/getf stored))
                                               (filter clips?)
                                               (map local))
                                         below)
                                   (cond-> (clips? top)
                                     (conj (gbs/transform-geometry top (gbs/inverse (gbs/space-matrix top)))))))}))

(defn- get-top-key
  "What the grid frames in the board `top` read of it, besides where it
  is."
  [top]
  (let [selrect (dm/get-prop top :selrect)]
    [(dm/get-prop top :id)
     (dm/get-prop selrect :width)
     (dm/get-prop selrect :height)
     (:show-content top)]))

(defn- get-local-deps
  "What the local grid frame `id` depends on (see
  `get-local-grid-frame`)."
  [stored top below id]
  {:shapes (into [(get stored id)] (map (d/getf stored)) below)
   :top    (get-top-key top)})

(defn- same-deps?
  [deps other]
  (and (some? other)
       (= (get deps :top) (get other :top))
       (let [shapes (get deps :shapes)
             others (get other :shapes)]
         (and (= (count shapes) (count others))
              (every? true? (map identical? shapes others))))))

(defn- get-local-tops
  "The boards of the `tree` of board-space `stored` whose space is a
  translation, by id, each one as `{:shape :space}`: their grid frames
  render in their space."
  [stored tree]
  (reduce (fn [tops {:keys [top-id]}]
            (if (or (nil? top-id) (contains? tops top-id))
              tops
              (let [top   (get stored top-id)
                    space (some-> top gbs/space-matrix)]
                (cond-> tops
                  (and (some? top) (gbs/translation-only? space))
                  (assoc top-id {:shape top :space space})))))
          {}
          tree))

(defn- make-group
  "A group of grid frames that renders in `space`, the space of the board
  `top-id`, under the parents `above`; with no `top-id`, in page space.
  `hides` are the ids whose move hides one of its frames."
  [top-id space above frames hides]
  {:key    (if (some? top-id) (dm/str "grids-" top-id) "grids")
   :id     top-id
   :above  above
   :x      (if (some? space) (dm/get-prop space :e) 0)
   :y      (if (some? space) (dm/get-prop space :f) 0)
   :frames frames
   :hides  hides})

(defn- add-grid-frame
  "`groups`, by board id, with `grid-frame` added to the group of the
  board `top-id`, in its `space`, under the parents `above`; with no
  `top-id`, to the group in page space."
  [groups top-id space above grid-frame]
  (let [hides (into #{(dm/get-in grid-frame [:frame :id])} (get grid-frame :parents))]
    (if (contains? groups top-id)
      (update groups top-id
              (fn [group]
                (-> group
                    (update :frames conj grid-frame)
                    (update :hides into hides))))
      (assoc groups top-id (make-group top-id space above [grid-frame] hides)))))

(defn- same-shapes?
  "True when `stored` holds under each id of `ids` the shape at the same
  place of `shapes`, both JS arrays."
  [stored ids shapes]
  (let [n (alength ids)]
    (loop [i 0]
      (cond
        (= i n) true
        (identical? (get stored (aget ids i)) (aget shapes i)) (recur (inc i))
        :else false))))

(defn- kept-group
  "The group of the board `top` in `cache` when it still holds: the
  call that cached it had the same `tree`, and `stored` holds the same
  board size and the same shapes its frames read."
  [stored tree cache top]
  (when (identical? tree (get cache :tree))
    (when-let [group (dm/get-in cache [:groups (dm/get-prop top :id)])]
      (when (and (= (get group :top-key) (get-top-key top))
                 (same-shapes? stored (get group :ids) (get group :shapes)))
        group))))

(defn get-grid-groups
  "The grid frames of `tree` (see `get-grid-frame-tree`) as groups that
  each render in one space: `{:key :id :above :x :y :frames :hides}`,
  each frame as `get-grid-frame` gives it, and `:hides` the ids whose
  move hides one of the frames.

  In a board-space file the frames inside a board on the root whose
  space is a translation go in the group of that board, `:id`, in the
  board's space: the group renders moved to (`:x`, `:y`). Every other
  frame goes in the group with no `:id`, in page space. A move of the
  board then changes the group alone: from `cache`, the `:cache` of the
  previous call, its `:frames` come back as the same vector when no
  shape they read changed, without building a frame, and a frame comes
  back identical when no shape it reads changed.

  Returns `{:groups :cache}`."
  [stored objects tree cache]
  (let [tops     (if (cfpv/page-objects? objects)
                   (get-local-tops stored tree)
                   {})
        ;; Top id => the group kept from `cache`, or false
        kept     (js/Map.)
        kept-for (fn [top-id top]
                   (when-not (.has kept top-id)
                     (.set kept top-id (or (kept-group stored tree cache top) false)))
                   (.get kept top-id))
        ;; Top id => what a group built anew reads, for its cache entry
        reads    (js/Map.)
        add-read (fn [top-id id below grid deps]
                   (when-not (.has reads top-id)
                     (.set reads top-id #js {:ids #js [] :shapes #js [] :frames {}}))
                   (let [read   (.get reads top-id)
                         ids    (unchecked-get read "ids")
                         shapes (unchecked-get read "shapes")]
                     (.push ids id)
                     (.push shapes (get stored id))
                     (doseq [parent-id below]
                       (.push ids parent-id)
                       (.push shapes (get stored parent-id)))
                     (unchecked-set read "frames"
                                    (assoc (unchecked-get read "frames") id {:deps deps :grid grid}))))
        groups
        (reduce
         (fn [groups {:keys [id top-id below above]}]
           (if-let [{:keys [shape space]} (get tops top-id)]
             (if-let [group (kept-for top-id shape)]
               (cond-> groups
                 (not (contains? groups top-id))
                 (assoc top-id (make-group top-id space above (get group :frames) (get group :hides))))
               (let [deps   (get-local-deps stored shape below id)
                     cached (dm/get-in cache [:groups top-id :frame-cache id])
                     grid   (if (same-deps? deps (get cached :deps))
                              (get cached :grid)
                              (get-local-grid-frame stored shape below id))]
                 (add-read top-id id below grid deps)
                 (add-grid-frame groups top-id space above grid)))
             (if-let [grid (get-grid-frame stored objects id)]
               (add-grid-frame groups nil nil nil grid)
               groups)))
         (d/ordered-map)
         tree)

        cached-groups
        (reduce-kv
         (fn [cached top-id {:keys [frames hides]}]
           (let [kept-group (when (.has kept top-id) (.get kept top-id))
                 read       (.get reads top-id)]
             (cond
               kept-group
               (assoc cached top-id kept-group)

               (some? read)
               (assoc cached top-id {:top-key     (get-top-key (dm/get-in tops [top-id :shape]))
                                     :ids         (unchecked-get read "ids")
                                     :shapes      (unchecked-get read "shapes")
                                     :frames      frames
                                     :hides       hides
                                     :frame-cache (unchecked-get read "frames")})

               :else
               cached)))
         {}
         groups)]
    {:groups (into [] (vals groups))
     :cache  {:tree tree :groups cached-groups}}))

(defn- hidden?
  "True when the grids of `frame` hide while `transforming` moves: the
  frame or one of `parents` moves."
  [transforming frame parents]
  ;; A boolean, as grid-display-frame* compares it with the last one
  (boolean
   (and (some? transforming)
        (or (contains? transforming (:id frame))
            (some #(contains? transforming %) parents)))))

(defn- group-hidden?
  "True when the grids of the group of a board hide while `transforming`
  moves: the board `id` or one of the parents `above` it moves."
  [transforming {:keys [id above]}]
  (boolean
   (and (some? id)
        (some? transforming)
        (or (contains? transforming id)
            (some #(contains? transforming %) above)))))

(defn- group-transforming
  "`transforming` when its move hides a frame of `group`, nil otherwise."
  [transforming {:keys [hides]}]
  (when (and (some? transforming)
             (some #(contains? hides %) transforming))
    transforming))

(mf/defc grid-group*
  "The grids of a group of `get-grid-groups`. `transforming` is nil
  unless its move hides one of the frames, so a move elsewhere leaves
  the group as it is."
  {::mf/wrap [mf/memo]}
  [{:keys [id x y frames zoom focus transforming hidden]}]
  ;; The group of a board moves and hides with the board. Opacity, not
  ;; inherited, hides it without restyling what it holds.
  [:g {:transform (when (some? id) (dm/fmt "translate(%, %)" x y))
       :opacity (when ^boolean hidden 0)}
   (for [{:keys [frame parents clip]} frames]
     (when (and (not (ctst/rotated-frame? frame))
                (or (empty? focus) (contains? focus (:id frame))))
       [:> grid-display-frame* {:key (str "grid-" (:id frame))
                                :zoom zoom
                                :frame frame
                                :hidden (hidden? transforming frame parents)
                                :clip clip}]))])

(mf/defc frame-grid*
  {::mf/wrap [mf/memo]}
  [{:keys [zoom transform selected focus vbox clip-rulers] :or {clip-rulers false}}]
  (let [tree          (mf/deref grid-frame-tree)
        stored        (mf/deref refs/workspace-stored-page-objects)
        objects       (mf/deref refs/workspace-page-objects)
        cache-ref     (mf/use-ref nil)
        groups        (mf/with-memo [tree stored objects]
                        (let [result (get-grid-groups stored objects tree (mf/ref-val cache-ref))]
                          (mf/set-ref-val! cache-ref (get result :cache))
                          (get result :groups)))
        transforming  (when (some? transform) selected)]

    [:g.grid-display {:style {:pointer-events "none"}
                      :clip-path (when clip-rulers "url(#clip-frame-grid)")}
     (when clip-rulers
       [:> rulers/rulers-clip-path* {:id "clip-frame-grid" :vbox vbox :zoom zoom}])
     (for [{:keys [key id x y frames] :as group} groups]
       [:> grid-group* {:key key
                        :id id
                        :x x
                        :y y
                        :frames frames
                        :zoom zoom
                        :focus focus
                        :transforming (group-transforming transforming group)
                        :hidden (group-hidden? transforming group)}])]))
