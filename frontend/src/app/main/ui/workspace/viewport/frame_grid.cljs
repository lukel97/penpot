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

(defn frame-clip-area
  [{:keys [selrect]} parents]
  (reduce
   (fn [sr parent]
     (cond-> sr
       (clips? parent)
       (grc/clip-rect (:selrect parent))))
   selrect
   parents))

(defn- check-grid-props
  [new-props old-props]
  (and (identical? (unchecked-get new-props "frame")
                   (unchecked-get old-props "frame"))
       (= (unchecked-get new-props "zoom")
          (unchecked-get old-props "zoom"))
       (identical? (unchecked-get new-props "transforming")
                   (unchecked-get old-props "transforming"))
       (= (unchecked-get new-props "parents")
          (unchecked-get old-props "parents"))
       (= (unchecked-get new-props "clip")
          (unchecked-get old-props "clip"))))

(mf/defc grid-display-frame*
  {::mf/wrap [#(mf/memo' % check-grid-props)]}
  [{:keys [frame zoom transforming parents clip]}]
  (let [frame-id (:id frame)
        clip-id  (dm/str frame-id "-grid-clip")

        transform?
        (or (contains? transforming frame-id)
            (some #(contains? transforming %) parents))]

    (when-not transform?
      [:g {:clip-path (dm/fmt "url(#%)" clip-id)}
       [:defs
        [:clipPath {:id clip-id}
         [:rect {:x (:x clip)
                 :y (:y clip)
                 :width (:width clip)
                 :height (:height clip)}]]]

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
             :row    [:> layout-grid* props])))])))

(defn has-grid?
  [{:keys [grids]}]
  (and (some? grids)
       (d/not-empty? (->> grids (filter :display)))))

(defn- get-grid-frame-ids
  "Ids of the frames of `objects` that show a grid."
  [objects]
  (into [] (comp (filter has-grid?) (map :id)) (ctst/get-frames objects)))

(def ^:private grid-frame-ids
  "Grids are not geometry, so the frames that show one are found in the
  stored objects: a move converts no frame to page space."
  (l/derived get-grid-frame-ids refs/workspace-stored-page-objects =))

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

(mf/defc frame-grid*
  {::mf/wrap [mf/memo]}
  [{:keys [zoom transform selected focus vbox clip-rulers] :or {clip-rulers false}}]
  (let [frame-ids     (mf/deref grid-frame-ids)
        stored        (mf/deref refs/workspace-stored-page-objects)
        objects       (mf/deref refs/workspace-page-objects)
        grids         (mf/with-memo [frame-ids stored objects]
                        (into [] (keep #(get-grid-frame stored objects %)) frame-ids))
        transforming  (when (some? transform) selected)]

    [:g.grid-display {:style {:pointer-events "none"}
                      :clip-path (when clip-rulers "url(#clip-frame-grid)")}
     (when clip-rulers
       [:> rulers/rulers-clip-path* {:id "clip-frame-grid" :vbox vbox :zoom zoom}])
     (for [{:keys [frame parents clip]} grids]
       (when (and #_(not (is-transform? frame))
              (not (ctst/rotated-frame? frame))
                  (or (empty? focus) (contains? focus (:id frame))))
         [:> grid-display-frame* {:key (str "grid-" (:id frame))
                                  :zoom zoom
                                  :frame frame
                                  :parents parents
                                  :clip clip
                                  :transforming transforming}]))]))
