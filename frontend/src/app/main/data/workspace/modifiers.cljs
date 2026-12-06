;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS SUBSIDIARY SL

(ns app.main.data.workspace.modifiers
  "Events related with shapes transformations"
  (:require
   [app.common.data :as d]
   [app.common.data.macros :as dm]
   [app.common.files.board-space :as cfbs]
   [app.common.files.helpers :as cfh]
   [app.common.geom.board-space :as gbs]
   [app.common.geom.matrix :as gmt]
   [app.common.geom.modifiers :as gm]
   [app.common.geom.point :as gpt]
   [app.common.geom.rect :as grc]
   [app.common.geom.shapes :as gsh]
   [app.common.logging :as log]
   [app.common.math :as mth]
   [app.common.render-wasm.api.select :as wselect]
   [app.common.types.component :as ctk]
   [app.common.types.container :as ctn]
   [app.common.types.modifiers :as ctm]
   [app.common.types.shape-tree :as ctst]
   [app.common.types.shape.attrs :refer [editable-attrs]]
   [app.common.types.shape.layout :as ctl]
   [app.common.uuid :as uuid]
   [app.main.data.helpers :as dsh]
   [app.main.data.workspace.comments :as-alias dwcm]
   [app.main.data.workspace.guides :as-alias dwg]
   [app.main.data.workspace.shapes :as dwsh]
   [app.main.data.workspace.undo :as dwu]
   [app.main.features :as features]
   [app.main.streams :as ms]
   [app.render-wasm.api :as wasm.api]
   [app.render-wasm.gesture :as wasm-gesture]
   [app.render-wasm.shape :as wasm.shape]
   [beicon.v2.core :as rx]
   [potok.v2.core :as ptk]))

(def ^:private xf:without-uuid-zero
  (remove #(= % uuid/zero)))

;; Lets set-wasm-modifiers call clean-modifiers only on the
;; non-translation→translation transition instead of every frame.
(def ^:private wasm-structure-modifiers-active? (volatile! false))

;; Tracks whether the WASM renderer is currently in "interactive
;; transform" mode (a drag / resize / rotate gesture in progress).
;; Paired with `set-modifiers-start` / `set-modifiers-end` so the
;; native side only toggles once per gesture, regardless of how many
;; `set-wasm-modifiers` calls fire in between.
;; State lives in `app.render-wasm.gesture` so `reload-renderer!` can reset it after
;; `_clean_up` without an api ↔ modifiers circular dependency.

(defn- ensure-interactive-transform-start!
  []
  (when (wasm-gesture/try-begin-interactive-transform!)
    (wasm.api/set-modifiers-start)))

(defn- ensure-interactive-transform-end!
  []
  (when (wasm-gesture/try-end-interactive-transform!)
    (wasm.api/set-modifiers-end)))

(def ^:private transform-attrs
  #{:selrect
    :points
    :x
    :y
    :r1
    :r2
    :r3
    :r4
    :shadow
    :blur
    :background-blur
    :strokes
    :width
    :height
    :content
    :transform
    :transform-inverse
    :rotation
    :flip-x
    :flip-y
    :grow-type
    :position-data
    :layout-gap
    :layout-padding
    :layout-item-h-sizing
    :layout-item-max-h
    :layout-item-max-w
    :layout-item-min-h
    :layout-item-min-w
    :layout-item-v-sizing
    :layout-padding-type
    :layout-item-margin
    :layout-item-margin-type
    :layout-grid-cells
    :layout-grid-columns
    :layout-grid-rows
    :fills
    :fill-image})

;; -- temporary modifiers -------------------------------------------

;; During an interactive transformation of shapes (e.g. when resizing or rotating
;; a group with the mouse), there are a lot of objects that need to be modified
;; (in this case, the group and all its children).
;;
;; To avoid updating the shapes theirselves, and forcing redraw of all components
;; that depend on the "objects" global state, we set a "modifiers" structure, with
;; the changes that need to be applied, and store it in :workspace-modifiers global
;; variable. The viewport reads this and merges it into the objects list it uses to
;; paint the viewport content, redrawing only the objects that have new modifiers.
;;
;; When the interaction is finished (e.g. user releases mouse button), the
;; apply-modifiers event is done, that consolidates all modifiers into the base
;; geometric attributes of the shapes.

(defn- check-delta
  "If the shape is a component instance, check whether the transformation is a
  free change that must not mark the shape as touched.

  For the instance ROOT, position is free placement, but its rotation and flips
  are inherited content: transforming the copy as a whole overrides them, so a
  change there marks the root as touched.

  For DESCENDANTS, position, size, rotation and flips are compared RELATIVE TO
  THE ROOT: a transformation of the whole instance preserves them all and does
  not mark the descendants as touched; editing an individual shape does."
  [shape root transformed-shape transformed-root]
  (let [is-root?     (and (some? root)
                          (= (dm/get-prop shape :id) (dm/get-prop root :id)))

        center       (fn [shape]
                       (grc/rect->center (:selrect shape)))

        rel-pos      (fn [shape root]
                       (when root
                         ;; vector from the root center to the shape center,
                         ;; expressed in the root's local (untransformed) axes
                         (-> (gpt/subtract (center shape) (center root))
                             (gpt/transform (:transform-inverse root (gmt/matrix))))))

        orientation  (fn [shape root]
                       ;; the shape's rotation/flip orientation taken from its
                       ;; transform matrix, so it is reliable regardless of how the
                       ;; transform was applied (the WASM apply-transform path does
                       ;; not refresh the :rotation attribute). For the ROOT the
                       ;; absolute orientation; for a DESCENDANT the orientation
                       ;; relative to the root — invariant when the whole instance
                       ;; is rotated or flipped as a unit.
                       (let [t (:transform shape (gmt/matrix))]
                         (if is-root?
                           t
                           (gmt/multiply (:transform-inverse root (gmt/matrix)) t))))

        pos-before   (rel-pos shape root)
        pos-after    (rel-pos transformed-shape transformed-root)

        distance
        (if (and pos-before pos-after)
          (gpt/distance-vector pos-before pos-after)
          (gpt/point 0 0))

        orientation-unchanged?
        (gmt/close? (orientation shape root)
                    (orientation transformed-shape transformed-root))

        selrect (:selrect shape)
        transformed-selrect (:selrect transformed-shape)]

    ;; There are cases in that the coordinates change slightly (e.g. when rounding
    ;; to pixel, or when recalculating text positions in different zoom levels).
    ;; To take this into account, we ignore movements smaller than 1 pixel.
    ;;
    ;; When the change is a resize, also has a transformation that may have the
    ;; shape position unchanged. But in this case we do not want to ignore it.
    (and (and (< (:x distance) 1) (< (:y distance) 1))
         (mth/close? (:width selrect) (:width transformed-selrect))
         (mth/close? (:height selrect) (:height transformed-selrect))
         orientation-unchanged?)))

(defn calculate-ignore-tree
  "Retrieves a map with the flag `ignore-geometry?` given a tree of modifiers"
  [modif-tree objects]

  (letfn [(get-ignore-tree
            ([ignore-tree shape]
             (let [shape-id (dm/get-prop shape :id)
                   transformed-shape (gsh/transform-shape shape (dm/get-in modif-tree [shape-id :modifiers]))

                   root
                   (if (:component-root shape)
                     shape
                     (ctn/get-component-shape objects shape {:allow-main? true}))

                   transformed-root
                   (if (:component-root shape)
                     transformed-shape
                     (gsh/transform-shape root (dm/get-in modif-tree [(:id root) :modifiers])))]

               (get-ignore-tree ignore-tree shape transformed-shape root transformed-root)))

            ([ignore-tree shape root transformed-root]
             (let [shape-id (dm/get-prop shape :id)
                   transformed-shape (gsh/transform-shape shape (dm/get-in modif-tree [shape-id :modifiers]))]
               (get-ignore-tree ignore-tree shape transformed-shape root transformed-root)))

            ([ignore-tree shape transformed-shape root transformed-root]
             (let [shape-id (dm/get-prop shape :id)

                   ignore-tree
                   (cond-> ignore-tree
                     (and (some? root) (ctk/in-component-copy? shape))
                     (assoc
                      shape-id
                      (check-delta shape root transformed-shape transformed-root)))

                   set-child
                   (fn [ignore-tree child]
                     (get-ignore-tree ignore-tree child root transformed-root))]

               (->> (:shapes shape)
                    (map (d/getf objects))
                    (reduce set-child ignore-tree)))))]

    ;; we check twice because we want only to search parents of components but once the
    ;; tree is traversed we only want to process the objects in components
    (->> (keys modif-tree)
         (map #(get objects %))
         (reduce get-ignore-tree nil))))

(defn- cached-transform
  [transforms]
  (let [cache (js/Map.)]
    (fn [shape]
      (let [id     (dm/get-prop shape :id)
            cached (.get cache id)]
        (if (and (some? cached) (identical? shape (aget cached 0)))
          (aget cached 1)
          (let [result (gsh/apply-transform shape (get transforms id))]
            (.set cache id #js [shape result])
            result))))))

(defn calculate-ignore-tree-wasm
  "Retrieves a map with the flag `ignore-geometry?` given a tree of
  modifiers. With `:members-only` the walk stays within the shapes that
  have a transform, for board-space transforms: the contents of a moved
  board keep their stored geometry and are not written."
  ([transforms objects]
   (calculate-ignore-tree-wasm transforms objects (cached-transform transforms) nil))
  ([transforms objects transform {:keys [members-only]}]
   (let [order (into {} (map-indexed (fn [i id] [id i])) (keys transforms))

         child-ids
         (if members-only
           (fn [shape] (filter #(contains? order %) (:shapes shape)))
           :shapes)

         component-shape
         (fn [shape parent parent-component]
           (cond
             (cfh/root? shape) nil
             (ctk/instance-root? shape) shape
             (and (ctk/instance-head? shape) (not (ctk/in-component-copy? parent))) shape
             :else parent-component))

         walk
         (fn walk [ignore-tree shape component latest]
           (let [index  (get order (dm/get-prop shape :id))
                 latest (if (and (some? index) (or (nil? latest) (> index (nth latest 0))))
                          (if (some? component)
                            [index component (transform component)]
                            latest)
                          latest)
                 ignore-tree
                 (if (and (some? latest) (ctk/in-component-copy? shape))
                   (let [[_ root transformed-root] latest]
                     (assoc ignore-tree
                            (dm/get-prop shape :id)
                            (check-delta shape root (transform shape) transformed-root)))
                   ignore-tree)]
             (reduce (fn [ignore-tree child]
                       (walk ignore-tree child (component-shape child shape component) latest))
                     ignore-tree
                     (map (d/getf objects) (child-ids shape)))))

         under-transform (volatile! {})

         under-transform?
         (fn under-transform? [id]
           (let [parent-id (dm/get-in objects [id :parent-id])]
             (cond
               (or (nil? parent-id) (= parent-id id)) false
               (contains? order parent-id) true
               :else
               (let [cached (get @under-transform parent-id ::none)]
                 (if (= cached ::none)
                   (let [result (under-transform? parent-id)]
                     (vswap! under-transform assoc parent-id result)
                     result)
                   cached)))))]
     (->> (keys transforms)
          (remove under-transform?)
          (keep #(get objects %))
          (reduce (fn [ignore-tree shape]
                    (let [parent (get objects (:parent-id shape))]
                      (walk ignore-tree
                            shape
                            (component-shape shape parent (ctn/get-component-shape objects parent {:allow-main? true}))
                            nil)))
                  nil)))))

(defn assoc-position-data
  [shape position-data old-shape]
  (let [deltav (gpt/to-vec (gpt/point (ctm/safe-size-rect old-shape))
                           (gpt/point (ctm/safe-size-rect shape)))
        position-data
        (-> position-data
            (gsh/move-position-data deltav))]
    (cond-> shape
      (d/not-empty? position-data)
      (assoc :position-data position-data))))

(defn- set-wasm-props!
  [objects prev-wasm-props wasm-props]
  (let [;; Set old value for previous properties
        clean-props
        (->> prev-wasm-props
             (map (fn [[id {:keys [property] :as change}]]
                    (let [shape (get objects id)]
                      [id (assoc change :value (get shape property))]))))

        wasm-props
        (concat clean-props wasm-props)

        ;; Stores a map shape -> set of properties changed
        ;; this is the standard format used by process-shape-changes
        shape-changes
        (-> (group-by first wasm-props)
            (update-vals #(into #{} (map (comp :property second)) %)))

        ;; Create a new objects only with the temporary modifications
        objects-changed
        (->> wasm-props
             (group-by first)
             (reduce
              (fn [objects [id properties]]
                (let [shape
                      (->> properties
                           (reduce
                            (fn [shape [_ operation]]
                              (ctm/apply-modifier shape operation))
                            (get objects id)))]
                  (assoc objects id shape)))
              objects))]
    (wasm.shape/process-shape-changes! objects-changed shape-changes)))

(defn clear-local-transform []
  (ptk/reify ::clear-local-transform
    ptk/EffectEvent
    (effect [_ state _]
      (when (features/active-feature? state "render-wasm/v1")
        ;; End interactive transform mode BEFORE cleaning modifiers so
        ;; the final full-quality render triggered by subsequent shape
        ;; updates is not still classified as "interactive" (which would
        ;; skip shadows / blur).
        (ensure-interactive-transform-end!)
        (wasm.api/clean-modifiers)
        (vreset! wasm-structure-modifiers-active? false)
        (set-wasm-props! (dsh/lookup-stored-page-objects state) (:wasm-props state) [])))

    ptk/UpdateEvent
    (update [_ state]
      (-> state
          (dissoc :workspace-modifiers :wasm-props :prev-wasm-props)
          (dissoc :app.main.data.workspace.transforms/current-move-selected)))))

(defn create-modif-tree
  [ids modifiers]
  (dm/assert!
   "expected valid coll of uuids"
   (every? uuid? ids))
  (into {} (map #(vector % {:modifiers modifiers})) ids))

(defn build-modif-tree
  [ids objects get-modifier]
  (dm/assert!
   "expected valid coll of uuids"
   (every? uuid? ids))
  (into {} (map #(vector % {:modifiers (get-modifier (get objects %))})) ids))

(defn modifier-remove-from-parent
  [modif-tree objects shapes]
  (->> shapes
       (reduce
        (fn [modif-tree child-id]
          (let [parent-id (get-in objects [child-id :parent-id])]
            (update-in modif-tree [parent-id :modifiers] ctm/remove-children [child-id])))
        modif-tree)))

(defn add-grid-children-modifiers
  [modifiers frame-id shapes objects [row column :as cell]]
  (let [frame (get objects frame-id)
        ids (set shapes)

        ;; Temporary remove the children when moving them
        frame (-> frame
                  (update :shapes #(d/removev ids %))
                  (ctl/assign-cells objects))

        ids (->> ids
                 (remove #(ctl/position-absolute? objects %))
                 (ctst/sort-z-index objects)
                 reverse)

        frame (-> frame
                  (update :shapes d/concat-vec ids)
                  (cond-> (some? cell)
                    (ctl/push-into-cell ids row column))
                  (ctl/assign-cells objects))]
    (-> modifiers
        (ctm/change-property :layout-grid-rows (:layout-grid-rows frame))
        (ctm/change-property :layout-grid-columns (:layout-grid-columns frame))
        (ctm/change-property :layout-grid-cells (:layout-grid-cells frame)))))

(defn build-change-frame-modifiers
  [modif-tree objects selected target-frame-id drop-index cell-data]

  (let [origin-frame-ids (->> selected (group-by #(get-in objects [% :frame-id])))
        child-set (set (get-in objects [target-frame-id :shapes]))

        target-frame        (get objects target-frame-id)
        target-flex-layout? (ctl/flex-layout? target-frame)
        target-grid-layout? (ctl/grid-layout? target-frame)

        ;; Shapes that change frame, as seen from the target frame
        arriving-ids (->> selected
                          (remove #(= target-frame-id (get-in objects [% :frame-id])))
                          (filterv #(contains? objects %)))

        arriving-objects
        (-> objects
            (update-in [target-frame-id :shapes] into arriving-ids)
            (into (map (fn [id]
                         [id (assoc (get objects id) :parent-id target-frame-id)]))
                  arriving-ids))

        set-parent-ids
        (fn [modif-tree shapes target-frame-id]
          (reduce
           (fn [modif-tree id]
             (update-in
              modif-tree
              [id :modifiers]
              #(-> %
                   (ctm/change-property :frame-id target-frame-id)
                   (ctm/change-property :parent-id target-frame-id))))
           modif-tree
           shapes))

        update-frame-modifiers
        (fn [modif-tree [original-frame shapes]]
          (let [shapes (->> shapes (d/removev #(= target-frame-id %)))
                shapes (cond->> shapes
                         (and (or target-grid-layout? target-flex-layout?)
                              (= original-frame target-frame-id))
                         ;; When movining inside a layout frame remove the shapes that are not immediate children
                         (filterv #(contains? child-set %)))
                children-ids (->> (dm/get-in objects [original-frame :shapes])
                                  (remove (set selected)))
                h-sizing? (ctl/change-h-sizing? original-frame objects children-ids)
                v-sizing? (ctl/change-v-sizing? original-frame objects children-ids)]
            (cond-> modif-tree
              (not= original-frame target-frame-id)
              (-> (modifier-remove-from-parent objects shapes)
                  (update-in [target-frame-id :modifiers] ctm/add-children shapes drop-index)
                  (set-parent-ids shapes target-frame-id)
                  (cond-> h-sizing?
                    (update-in [original-frame :modifiers] ctm/change-property :layout-item-h-sizing :fix))
                  (cond-> v-sizing?
                    (update-in [original-frame :modifiers] ctm/change-property :layout-item-v-sizing :fix)))

              (and target-flex-layout? (= original-frame target-frame-id))
              (update-in [target-frame-id :modifiers] ctm/add-children shapes drop-index)

              ;; Add the object to the cell
              target-grid-layout?
              (update-in [target-frame-id :modifiers] add-grid-children-modifiers target-frame-id shapes objects cell-data))))

        fix-arriving-sizing
        (fn [modif-tree id]
          (let [shape (get arriving-objects id)
                fixed (ctl/fix-child-sizing arriving-objects {} shape)]
            (reduce (fn [modif-tree attr]
                      (cond-> modif-tree
                        (not= (get shape attr) (get fixed attr))
                        (update-in [id :modifiers] ctm/change-property attr (get fixed attr))))
                    modif-tree
                    [:layout-item-h-sizing :layout-item-v-sizing])))]

    (cond-> (reduce update-frame-modifiers modif-tree origin-frame-ids)
      ;; A hug target cannot give room to the fill shapes that arrive, so
      ;; they are fixed and the target keeps hugging
      (ctl/any-layout? target-frame)
      (as-> $ (reduce fix-arriving-sizing $ arriving-ids)))))

(defn modif->js
  [modif-tree objects]
  (clj->js (into {}
                 (map (fn [[k v]]
                        [(get-in objects [k :name]) v]))
                 modif-tree)))

(defn apply-text-modifier
  [shape {:keys [width height]}]
  (cond-> shape
    (some? width)
    (gsh/transform-shape (ctm/change-dimensions-modifiers shape :width width {:ignore-lock? true}))

    (some? height)
    (gsh/transform-shape (ctm/change-dimensions-modifiers shape :height height {:ignore-lock? true}))))

(defn apply-text-modifiers
  [objects text-modifiers]
  (loop [modifiers (seq text-modifiers)
         result objects]
    (if (empty? modifiers)
      result
      (let [[id text-modifier] (first modifiers)]
        (recur (rest modifiers)
               (d/update-when result id apply-text-modifier text-modifier))))))

#_(defn apply-path-modifiers
    [objects path-modifiers]
    (letfn [(apply-path-modifier
              [shape {:keys [content-modifiers]}]
              (let [shape (update shape :content upc/apply-content-modifiers content-modifiers)
                    [points selrect] (helpers/content->points+selrect shape (:content shape))]
                (assoc shape :selrect selrect :points points)))]
      (loop [modifiers (seq path-modifiers)
             result objects]
        (if (empty? modifiers)
          result
          (let [[id path-modifier] (first modifiers)]
            (recur (rest modifiers)
                   (update objects id apply-path-modifier path-modifier)))))))

(defn- calculate-modifiers
  ([state modif-tree]
   (calculate-modifiers state false false modif-tree nil))

  ([state ignore-constraints ignore-snap-pixel modif-tree page-id]
   (calculate-modifiers state ignore-constraints ignore-snap-pixel modif-tree page-id nil))

  ([state ignore-constraints ignore-snap-pixel modif-tree page-id params]
   (let [page-id
         (or page-id (:current-page-id state))

         objects
         (dsh/lookup-page-objects state page-id)

         snap-pixel?
         (and (not ignore-snap-pixel) (contains? (:workspace-layout state) :snap-pixel-grid))]

     (as-> objects $
       (apply-text-modifiers $ (get state :workspace-text-modifier))
       ;;(apply-path-modifiers $ (get-in state [:workspace-local :edit-path]))
       (gm/set-objects-modifiers modif-tree $ (merge
                                               params
                                               {:ignore-constraints ignore-constraints
                                                :snap-pixel? snap-pixel?}))))))

(defn- calculate-update-modifiers
  [old-modif-tree state ignore-constraints ignore-snap-pixel modif-tree]
  (let [objects
        (dsh/lookup-page-objects state)

        snap-pixel?
        (and (not ignore-snap-pixel) (contains? (:workspace-layout state) :snap-pixel-grid))

        objects
        (-> objects
            (apply-text-modifiers (get state :workspace-text-modifier)))]

    (gm/set-objects-modifiers
     old-modif-tree
     modif-tree
     objects
     {:ignore-constraints ignore-constraints
      :snap-pixel? snap-pixel?})))

(defn update-modifiers
  ([modif-tree]
   (update-modifiers modif-tree false))

  ([modif-tree ignore-constraints]
   (update-modifiers modif-tree ignore-constraints false))

  ([modif-tree ignore-constraints ignore-snap-pixel]
   (ptk/reify ::update-modifiers
     ptk/UpdateEvent
     (update [_ state]
       (update state :workspace-modifiers calculate-update-modifiers state ignore-constraints ignore-snap-pixel modif-tree)))))


(defn set-modifiers
  ([modif-tree]
   (set-modifiers modif-tree false))

  ([modif-tree ignore-constraints]
   (set-modifiers modif-tree ignore-constraints false))

  ([modif-tree ignore-constraints ignore-snap-pixel]
   (set-modifiers modif-tree ignore-constraints ignore-snap-pixel nil))

  ([modif-tree ignore-constraints ignore-snap-pixel params]
   (ptk/reify ::set-modifiers
     ptk/UpdateEvent
     (update [_ state]
       (let [page-id   (:current-page-id state)
             modifiers (calculate-modifiers state ignore-constraints ignore-snap-pixel modif-tree page-id params)]
         (assoc state :workspace-modifiers modifiers))))))

(defn- without-nil-ids
  "Drop nil-keyed entries from a modif-tree. A nil shape id (possible in
  production builds, where the upstream asserts are elided) would crash
  the WASM heap write with `uuid/get-u32` being called on nil."
  [modif-tree]
  (if (contains? modif-tree nil)
    (do (log/warn :hint "modif-tree contains a nil shape id; ignoring entry")
        (dissoc modif-tree nil))
    modif-tree))

(defn- parse-structure-modifiers
  [modif-tree]
  (into
   []
   (comp
    (mapcat
     (fn [[parent-id data]]
       (when (ctm/has-structure? (:modifiers data))
         (->> (concat
               (get-in data [:modifiers :structure-parent])
               (get-in data [:modifiers :structure-child]))
              (mapcat
               (fn [modifier]
                 (case (:type modifier)
                   :remove-children
                   (->> (:value modifier)
                        (map (fn [child-id]
                               {:type :remove-children
                                :parent parent-id
                                :id child-id
                                :index 0
                                :value 0})))

                   :add-children
                   (->> (:value modifier)
                        (map (fn [child-id]
                               {:type :add-children
                                :parent parent-id
                                :id child-id
                                :index (:index modifier)
                                :value 0})))

                   :scale-content
                   [{:type :scale-content
                     :parent parent-id
                     :id parent-id
                     :index 0
                     :value (:value modifier)}]
                   nil)))))))
    (filter (fn [{:keys [id parent]}]
              (and (some? id) (some? parent)))))
   modif-tree))


(def ^:private xf:parse-geometry-modifier
  (let [default-transform (gmt/matrix)]
    (keep (fn [[id data]]
            (cond
              (or (nil? id) (= id uuid/zero))
              nil

              (ctm/has-geometry? (:modifiers data))
              (let [parent (:geometry-parent (:modifiers data))
                    kind (if (d/not-empty? parent) :parent :child)]
                (d/vec2 id {:transform (ctm/modifiers->transform (:modifiers data)) :kind kind}))

              ;; Unit matrix is used for reflowing
              :else
              (d/vec2 id {:transform default-transform :kind :parent}))))))

(defn- parse-geometry-modifiers
  [modif-tree]
  (into [] xf:parse-geometry-modifier modif-tree))

(defn- extract-property-changes
  [modif-tree]
  (->> modif-tree
       (mapcat (fn [[id {:keys [modifiers]}]]
                 (->> (:structure-parent modifiers)
                      (map #(vector id %)))))
       (filter (fn [[_ {:keys [type]}]]
                 (= type :change-property)))))

(defn set-temporary-selrect
  [selrect]
  (ptk/reify ::set-temporary-selrect
    ptk/EffectEvent
    (effect [_ _ _]
      (rx/push! ms/workspace-selrect selrect))))

(defn set-temporary-modifiers
  [modifiers]
  (ptk/reify ::set-temporary-modifiers
    ptk/EffectEvent
    (effect [_ _ _]
      (rx/push! ms/wasm-modifiers (into {} modifiers)))))

(def ^:private xf:map-key (map key))

(defn- translate-selrect
  "Shift `selrect`'s center by (tx, ty). Width/height/transform are
   invariant under pure translation, so only `:center` moves."
  [selrect tx ty]
  (update selrect :center
          (fn [c] (gpt/point (+ (:x c) tx) (+ (:y c) ty)))))

(defn- cached-translation-selrect
  "Translation-only fast path for the live selection rect. Avoids a WASM
   `get-selection-rect` call per drag frame by caching the gesture-start
   base: on the first emission, ask WASM and back out the current delta
   to recover the base; on every later emission, shift the cached base
   by the new (tx, ty)."
  [ids ^js first-matrix cache]
  (let [tx (.-e first-matrix)
        ty (.-f first-matrix)]
    (if-let [base @cache]
      (translate-selrect base tx ty)
      (when-let [computed (wasm.api/get-selection-rect ids)]
        (vreset! cache (translate-selrect computed (- tx) (- ty)))
        computed))))

#_:clj-kondo/ignore
(defn set-wasm-modifiers
  [modif-tree & {:keys [ignore-constraints ignore-snap-pixel snap-ignore-axis
                        subtree-ids-by-id selection-rect-cache interactive?]
                 :or {ignore-constraints false ignore-snap-pixel false snap-ignore-axis nil
                      interactive? true}
                 :as params}]
  (let [modif-tree (without-nil-ids modif-tree)]
    (ptk/reify ::set-wasm-modifiers
      ptk/UpdateEvent
      (update [_ state]
        (let [property-changes (extract-property-changes modif-tree)]
          (if (d/not-empty? property-changes)
            (-> state
                (assoc :prev-wasm-props (:wasm-props state))
                (assoc :wasm-props property-changes))
            state)))

      ptk/WatchEvent
      (watch [_ state _]
        ;; Entering an interactive transform (drag/resize/rotate). Flip
        ;; the renderer into fast + atlas-backdrop mode so the live
        ;; preview is cheap, tiles never appear sequentially and the main
        ;; thread is not blocked. The pair is closed in
        ;; `clear-local-transform`. Previews outside a gesture pass
        ;; `:interactive? false` to keep full quality rendering.
        (when interactive?
          (ensure-interactive-transform-start!))
        (let [snap-pixel?  (and (not ignore-snap-pixel) (contains? (:workspace-layout state) :snap-pixel-grid))
              translation? (every? #(ctm/only-move? (:modifiers %)) (vals modif-tree))]

          (if translation?
            ;; Pure translation: no structure changes needed. If structure
            ;; modifiers were active from a previous non-translation frame
            ;; (e.g. shape hovered over a frame then dragged back out),
            ;; clear them now so the shape is not clipped by the old frame.
            (when @wasm-structure-modifiers-active?
              (wasm.api/clean-modifiers)
              (vreset! wasm-structure-modifiers-active? false))
            (let [objects (dsh/lookup-stored-page-objects state)]
              (set-wasm-props! objects (:prev-wasm-props state) (:wasm-props state))
              (wasm.api/clean-modifiers)
              (wasm.api/set-structure-modifiers (parse-structure-modifiers modif-tree))
              (vreset! wasm-structure-modifiers-active? true)))
          (let [geometry-entries (parse-geometry-modifiers modif-tree)
                root-modifiers   (into [] (map (fn [[id data]] [id (:transform data)])) geometry-entries)
                wasm-ready?      (wasm.api/initialized?)
                ;; While the GL context is down (lost / mid-reload), keep the
                ;; root transforms so SVG selection/preview can still move.
                ;; `propagate-modifiers` returns [] when not ready, do not
                ;; treat that as "no modifiers".
                modifiers
                (cond
                  (or (not wasm-ready?)
                      (and translation? (not snap-pixel?)))
                  root-modifiers

                  :else
                  (let [entries    (cond->> geometry-entries
                                     translation?
                                     (mapv (fn [[id data]] [id (assoc data :kind :parent)])))
                        propagated (wasm.api/propagate-modifiers entries snap-pixel? snap-ignore-axis)]
                    (if (seq propagated) propagated root-modifiers)))]
            (when wasm-ready?
              (wasm.api/set-modifiers modifiers))
            (let [ids     (into [] xf:map-key geometry-entries)
                  selrect (when wasm-ready?
                            (if (and translation? (not snap-pixel?) selection-rect-cache (seq modifiers))
                              (cached-translation-selrect ids (second (first modifiers)) selection-rect-cache)
                              (wasm.api/get-selection-rect ids)))]
              (rx/of (set-temporary-selrect selrect)
                     (set-temporary-modifiers modifiers)))))))))

(defn- child-structure-modifiers
  "The structure modifiers of `parent` that its children take. In board
  space the contents of a board follow it in its own space, so they keep
  their rotation labels when the board rotates."
  [modifiers parent board-space?]
  (let [modifiers (ctm/select-child-structre-modifiers modifiers)]
    (if (and board-space? (gbs/board? parent))
      (update modifiers :structure-child
              (fn [operations]
                (into [] (remove #(= :rotation (:type %))) operations)))
      modifiers)))

(defn propagate-structure-modifiers
  "Gives the children of each shape in `modif-tree` its child structure
  modifiers, down the tree. It reads only the tree and the board types
  of `objects`, so they may be in either space. With `wanted`, a set of
  ids, it goes down into those children only."
  ([modif-tree objects board-space?]
   (propagate-structure-modifiers modif-tree objects board-space? nil))
  ([modif-tree objects board-space? wanted]
   (loop [pending    (into [] (keys modif-tree))
          modif-tree modif-tree]
     (if-let [next (first pending)]
       (let [pending   (rest pending)
             modifiers (get-in modif-tree [next :modifiers])
             parent    (get objects next)
             children  (when (ctm/has-structure-child? modifiers)
                         (child-structure-modifiers modifiers parent board-space?))]
         (if (ctm/has-structure-child? children)
           (let [ids (cond->> (:shapes parent)
                       (some? wanted) (filterv wanted))]
             (recur (into pending ids)
                    (reduce #(update-in %1 [%2 :modifiers] ctm/add-modifiers children)
                            modif-tree
                            ids)))
           (recur pending modif-tree)))
       modif-tree))))

(defn- get-resize-ids
  "The ids of a translation whose parents need a resize: those that do
  not move with their parent."
  [objects ids transforms]
  (into []
        (remove (fn [id]
                  (let [parent-id (dm/get-in objects [id :parent-id])]
                    (and (contains? ids parent-id)
                         (= (get transforms id)
                            (get transforms parent-id))))))
        ids))

(defn- get-page-resize-ids
  "For a gesture dropped on board-space `objects` that is not a
  translation, the ids whose parents page space resizes: each shape it
  writes on the page, the contents of a board that follow the board
  included. A group or bool among those parents takes the box of its
  contents, even when it kept another one, as the svg group of an
  imported icon does, so board space resizes them too, in their own
  space. The same set page space builds, so they are resized in the
  same order: `modif-tree` comes before propagation and
  `page-transforms` are the page-space transforms of the gesture."
  [modif-tree objects page-transforms]
  (into (set (keys (propagate-structure-modifiers modif-tree objects false)))
        xf:without-uuid-zero
        (keys page-transforms)))

(defn- get-page-modif-tree
  "`modif-tree`, a gesture's modifiers before propagation, propagated as
  page space does it, down to the shapes `ids` only: page space turns
  and flips the labels of a board's contents with the board, where
  board space leaves them alone. The tree of `objects` reads the same in
  both spaces."
  [modif-tree objects ids]
  (let [wanted (into #{} (mapcat #(cons % (cfh/get-parent-ids objects %))) ids)]
    (propagate-structure-modifiers modif-tree objects false wanted)))

(defn- world-after
  "The world matrix `W'` of the space the shape `id` is stored in once a
  gesture on board-space data is done, from `world`, the one before,
  `page`, the shape's page-space transform, and `transforms`, the
  gesture's board-space transforms. Each of those holds
  `W'⁻¹ · page · W`, so `W' = page · W · transforms⁻¹`, and a shape with
  no entry follows its board: `W' = page · W`. A transform with no
  inverse, as the scale of 0 that resizes a text measured 0 by 0, gives
  no `W'` that way: it then comes from the frames, through
  `frame-world`, a delay of `cfbs/world-after-fn`."
  [id world page transforms frame-world]
  (let [mtx     (get transforms id)
        inverse (some-> mtx gmt/inverse)]
    (if (and (some? mtx) (nil? inverse))
      (@frame-world id)
      (gbs/multiply (gbs/multiply page world) inverse))))

(defn- page-labels-fn
  "For a gesture dropped on board-space data, a function of a shape the
  gesture writes, as the stored transform leaves it: the shape with the
  labels page space gives it (see `gbs/with-page-labels`). `objects` are
  the stored objects before the gesture, `page-tree` the gesture's
  modifiers as page space propagates them, `page-transforms` the
  page-space transforms of the gesture and `transforms` the same in
  board space. A shape that follows its board can still get an entry
  in `transforms`, when render-wasm's float32 transform moves it by a
  hair, so its labels need the board's turn.

  A shape that follows its board, and so has no entry in `transforms`,
  takes them only when its page view labels it otherwise (see
  `gbs/with-follower-page-labels`). A plain group that holds shapes has
  no flips then: page space regenerates it, which clears them. Page
  space labels each shape from its page points and labels before the
  gesture (`gbs/page-label-shape`). The function keeps what it gives
  for each shape, so a shape it labels twice costs one computation."
  [objects page-tree page-transforms transforms]
  (let [cache       (js/Map.)
        worlds      (volatile! {})
        frame-world (delay (cfbs/world-after-fn objects page-transforms))
        label       (fn [shape]
                      (let [id        (dm/get-prop shape :id)
                            stored    (get objects id)
                            world     (gbs/get-shape-world-matrix objects stored worlds)
                            page      (get page-transforms id)
                            follower? (not (contains? transforms id))
                            world'    (world-after id world page transforms frame-world)]
                        (if (and (gbs/translation-only? world) (gbs/translation-only? world'))
                          shape
                          (let [page-shape (-> (gbs/page-label-shape stored world)
                                               (gsh/apply-transform-labels page)
                                               (ctm/apply-structure-modifiers (dm/get-in page-tree [id :modifiers])))]
                            (if follower?
                              (gbs/with-follower-page-labels shape
                                (cond-> page-shape
                                  (and (gbs/plain-group? shape) (seq (:shapes shape)))
                                  (assoc :flip-x false :flip-y false))
                                world')
                              (gbs/with-page-labels shape page-shape world'))))))]
    (fn [shape]
      (let [id     (dm/get-prop shape :id)
            cached (.get cache id)]
        (if (and (some? cached) (identical? shape (aget cached 0)))
          (aget cached 1)
          (let [result (label shape)]
            (.set cache id #js [shape result])
            result))))))

(defn- page-transform-fn
  "For a gesture dropped on board-space data that turns, flips or
  resizes, a function of a shape the gesture writes or that follows its
  board, as the stored transform leaves it: the shape with the
  `:transform` page space gives it (see `gbs/with-page-transform`).
  Page space derives it from the shape's points each time a gesture
  turns or flips the shape (`gsh/apply-transform`). Board space keeps
  the stored one for a shape that follows its board, or that
  render-wasm's float32 transform moves by a hair: the two part when
  the points do not follow the transform, as for a path or a bool with
  flips once edited or rebuilt (`path/update-geometry`), or a masked
  group, whose points are its mask's. Such a shape also takes the box
  page space gives it, sized by the lengths of its sides on the page
  (see `gbs/with-page-box`): in a board resized along axes that are not
  its own they differ from the lengths in the board. `objects` are the
  stored objects before the gesture, `page-transforms` the page-space
  transforms of the gesture and `transforms` the same in board space.
  A check with nothing allocated clears most shapes
  (`gbs/page-transform-derived?`). The function keeps what it gives
  for a shape it changes."
  [objects page-transforms transforms]
  (let [cache       (js/Map.)
        worlds      (volatile! {})
        frame-world (delay (cfbs/world-after-fn objects page-transforms))
        compute     (fn [shape]
                      (let [id   (dm/get-prop shape :id)
                            page (get page-transforms id)]
                        (if (or (nil? page) ^boolean (gmt/move? page))
                          shape
                          ;; The gesture keeps the board of the shape
                          (let [world  (gbs/get-shape-world-matrix objects shape worlds)
                                world' (world-after id world page transforms frame-world)]
                            (if (or (and (gbs/translation-only? world) (gbs/translation-only? world'))
                                    (gbs/page-transform-derived? shape world'))
                              shape
                              (-> shape
                                  (gbs/with-page-transform
                                    (-> (gbs/page-transform-shape (get objects id) world)
                                        (gsh/apply-transform-matrices page))
                                    world')
                                  (gbs/with-page-box world')))))))]
    (fn [shape]
      (let [id     (dm/get-prop shape :id)
            cached (.get cache id)]
        (if (and (some? cached) (identical? shape (aget cached 0)))
          (aget cached 1)
          (let [result (compute shape)]
            (when-not (identical? shape result)
              (.set cache id #js [shape result]))
            result))))))

(defn- get-transform-ids
  "For a gesture dropped on board-space `objects` that is not a
  translation: the ids of `followers` (see `get-follower-ids`) whose
  page view parts from the transform page space gives them, and that
  take it (see `page-transform-fn`, of which `page-transform` is one)."
  [objects followers page-transform]
  (into #{}
        (filter (fn [id]
                  (let [shape (get objects id)]
                    (not (identical? shape (page-transform shape))))))
        followers))

(defn- get-space-rebases
  "For a gesture dropped on board-space `objects` that turns, flips or
  resizes: the boards among `ids` whose space changes when they take
  the transform page space gives them (see `page-transform-fn`, of
  which `page-transform` is one), each with the matrix that keeps the
  shapes stored in that space where the gesture puts them on the page
  (see `gbs/space-rebase`). The gesture's board-space transforms put
  those shapes in the space each board has once `transform-shape`
  moves it. Page space keeps the transform a board had when its points
  give none, as for a board of 0.01 by 0.01 with no width, and takes
  the one it derives as the identity when it is that close, while it
  turns or flips the board's contents on their own.

  A board stored in the space of another one among them takes that
  board's rebase too, so the boards go outermost first: the box of a
  board with no width keeps its offset from its points along the axes
  of its space, so that rebase moves its space other than its points.

  Each board maps to `:matrix`, its rebase, and `:world`, the world
  matrix of its space as the board-space transforms leave it, before
  the rebase, so the shapes in it keep the labels of their page view
  (see `gbs/rebase-shape`). `page-transforms` and `transforms` are the
  gesture's transforms in page and board space."
  [objects ids transform-shape page-transform page-transforms transforms]
  (let [worlds      (volatile! {})
        frame-world (delay (cfbs/world-after-fn objects page-transforms))]
    (->> ids
         (filter #(and (not= % uuid/zero) (cfh/frame-shape? (get objects %))))
         (sort-by #(count (cfh/get-parent-ids objects %)))
         (reduce (fn [result id]
                   (let [shape   (get objects id)
                         written (transform-shape shape)
                         rebase  (gbs/space-rebase written (page-transform written)
                                                   (dm/get-in result [(dm/get-prop shape :frame-id) :matrix]))]
                     (if (nil? rebase)
                       result
                       (let [world  (gbs/get-shape-world-matrix objects shape worlds)
                             world' (world-after id world (get page-transforms id) transforms frame-world)]
                         (assoc result id {:matrix rebase
                                           :world  (gbs/multiply world' (gbs/space-matrix written))})))))
                 {}))))

(defn- get-follower-ids
  "For a gesture dropped on board-space `objects`: the shapes that
  follow their board, so `transforms`, the gesture's board-space
  transforms, leave them out, while `page-transforms`, its page-space
  transforms, turn, flip or resize them on the page. Page space labels
  them on its own (see `gbs/with-follower-page-labels`), which their
  page view can part from."
  [objects page-transforms transforms]
  (into []
        (filter (fn [id]
                  (and (not (contains? transforms id))
                       (contains? objects id)
                       (not (gbs/translation-only? (get page-transforms id))))))
        (keys page-transforms)))

(defn- turned-sides
  "The sides of `shape`, stored in the space whose world matrix is
  `world`, that page space turns over when `mtx` transforms it on the
  page: 1 for its x side, 2 for its y side, 3 for both and 0 for none,
  as `gsh/apply-transform-labels` reads them from its page points."
  [shape world mtx]
  (let [labeled (gsh/apply-transform-labels {:points (gbs/page-points shape world)} mtx)]
    (+ (if (true? (:flip-x labeled)) 1 0)
       (if (true? (:flip-y labeled)) 2 0))))

(defn- same-linear?
  "True when the linear parts of `m1` and `m2` part by less than the
  rounding of composing board matrices: the translation of a gesture
  changes no label."
  [m1 m2]
  (and (mth/close? (dm/get-prop m1 :a) (dm/get-prop m2 :a) 1e-9)
       (mth/close? (dm/get-prop m1 :b) (dm/get-prop m2 :b) 1e-9)
       (mth/close? (dm/get-prop m1 :c) (dm/get-prop m2 :c) 1e-9)
       (mth/close? (dm/get-prop m1 :d) (dm/get-prop m2 :d) 1e-9)))

(defn- get-label-ids
  "For a gesture dropped on board-space `objects` that is not a
  translation: the ids of `followers` (see `get-follower-ids`) whose
  page view parts from the labels page space gives them, and that take
  those labels (see `gbs/with-follower-page-labels`). `modif-tree` holds
  the gesture's modifiers before propagation, `page-transforms` and
  `transforms` its transforms in page and board space.

  Page space toggles the flip of each side of a shape that the gesture
  turns over on the page, as it reads it from the shape's points,
  negates the rotation when one side turns over, and adds the turn of
  the gesture. Shapes with the same parent and page transform that turn
  over the same sides share the space and the turn, so they part from
  their page view alike, whatever their labels: the function labels one
  of each such set, and the others only when it parts. A plain group,
  whose page view keeps its flips, and a shape with modifiers of its
  own are labelled each. A gesture that parts no shape labels a few."
  [objects modif-tree page-transforms transforms followers]
  (let [worlds (volatile! {})

        ;; Sets of shapes, from [parent-id sides] to [mtx ids], and the
        ;; shapes labelled each
        [sets singles]
        (loop [ids     (seq followers)
               sets    (transient {})
               singles (transient [])]
          (if-let [id (first ids)]
            (let [shape (get objects id)
                  mtx   (get page-transforms id)]
              (if (or (gbs/plain-group? shape) (contains? modif-tree id))
                (recur (next ids) sets (conj! singles id))
                (let [world (gbs/get-shape-world-matrix objects shape worlds)
                      key   [(dm/get-prop shape :parent-id) (turned-sides shape world mtx)]
                      entry (get sets key)]
                  (cond
                    (nil? entry)
                    (recur (next ids) (assoc! sets key [mtx [id]]) singles)

                    (same-linear? mtx (nth entry 0))
                    (recur (next ids) (assoc! sets key (update entry 1 conj id)) singles)

                    :else
                    (recur (next ids) sets (conj! singles id))))))
            [(persistent! sets) (persistent! singles)]))

        sets      (update-vals sets #(nth % 1))
        labelled  (into singles (map #(nth (val %) 0)) sets)
        page-tree (get-page-modif-tree modif-tree objects labelled)
        label     (page-labels-fn objects page-tree page-transforms transforms)
        parts?    (fn [id]
                    (let [shape (get objects id)]
                      (not (identical? shape (label shape)))))]
    (-> #{}
        (into (filter parts?) singles)
        (into (comp (map val)
                    (filter #(parts? (nth % 0)))
                    cat)
              sets))))

(defn- get-page-touched
  "For a gesture dropped on board-space data that turns, flips or
  resizes: the `:touched` page space gives each of the copies `ids`, a
  map from id to the value. Board space would decide it on the values
  each copy stores, which do not change for a copy that follows its
  board and turn the other way in a flipped board, so the commit takes
  page space's decision for each copy the gesture moves on the page.
  `page-tree` holds the gesture's modifiers as page space propagates
  them."
  [page-objects page-tree page-transforms ids]
  (let [transform   (cached-transform page-transforms)
        ignore-tree (calculate-ignore-tree-wasm page-transforms page-objects transform nil)]
    (reduce (fn [result id]
              (let [shape (get page-objects id)
                    moved (-> (transform shape)
                              (ctm/apply-structure-modifiers (dm/get-in page-tree [id :modifiers])))]
                (assoc result id
                       (:touched (reduce (fn [shape attr]
                                           (let [value (get moved attr)]
                                             (if (= value (get shape attr))
                                               shape
                                               (ctn/set-shape-attr shape attr value
                                                                   :ignore-geometry (get ignore-tree id)))))
                                         shape
                                         transform-attrs)))))
            {}
            ids)))

#_:clj-kondo/ignore
(defn apply-wasm-modifiers
  [modif-tree & {:keys [ignore-constraints ignore-snap-pixel snap-ignore-axis undo-transation?
                        subtree-ids-by-id]
                 :or {ignore-constraints false ignore-snap-pixel false snap-ignore-axis nil undo-transation? true}
                 :as params}]
  (let [modif-tree (without-nil-ids modif-tree)]
    (ptk/reify ::apply-wasm-modifiers
      ptk/WatchEvent
      (watch [_ state _]
        (let [translation?
              (every? #(ctm/only-move? (:modifiers %)) (vals modif-tree))]
          (wasm.api/clean-modifiers)
          (when-not translation?
            (wasm.api/set-structure-modifiers (parse-structure-modifiers modif-tree)))

          ;; Apply property changes (e.g. grow-type) to WASM shapes before
          ;; propagating geometry, so propagate_modifiers sees the updated state.
          (doseq [[id {:keys [property value]}] (extract-property-changes modif-tree)]
            (when (= property :grow-type)
              (wselect/use-shape id)
              (wasm.api/set-shape-grow-type value)))

          (let [;; Board-space shapes follow their board: a move writes the
                ;; shapes that share the moved shape's space only. The
                ;; commit works on the stored values.
                board-space?
                (cfbs/board-space-data? (dsh/lookup-file-data state))

                objects
                (if board-space?
                  (dsh/lookup-stored-page-objects state)
                  (dsh/lookup-page-objects state))

                subtree-ids
                (fn [id]
                  (if board-space?
                    (gbs/space-members objects id)
                    (or (get subtree-ids-by-id id)
                        (cfh/get-children-ids-with-self objects id))))

                geometry-entries
                (parse-geometry-modifiers modif-tree)

                snap-pixel?
                (and (not ignore-snap-pixel) (contains? (:workspace-layout state) :snap-pixel-grid))

                transforms
                (cond
                  (and translation? (not snap-pixel?))
                  ;; Mirror WASM `propagate_modifiers` in CLJS: splat the
                  ;; translation matrix onto every descendant. Without
                  ;; this step the commit would only touch the dragged
                  ;; primaries and descendants would snap back to their
                  ;; pre-drag positions on drop.
                  ;;
                  ;; Only without `snap-pixel?`: the delta that lands
                  ;; the shape on the pixel grid is known to WASM alone.
                  (reduce
                   (fn [acc [id data]]
                     (let [t (:transform data)]
                       (reduce (fn [a sid] (assoc a sid t)) acc (subtree-ids id))))
                   {}
                   geometry-entries)

                  ;; Board space: render-wasm snaps the roots only, as in
                  ;; `set-wasm-modifiers`, and the move is splatted onto the
                  ;; shapes that share each root's space. Board contents
                  ;; follow their board, so they need no entry.
                  (and board-space? translation?)
                  (let [entries (mapv (fn [[id data]] [id (assoc data :kind :parent)])
                                      geometry-entries)
                        roots   (into {} (wasm.api/propagate-modifiers entries snap-pixel? snap-ignore-axis))]
                    (reduce
                     (fn [acc [id data]]
                       (let [t (get roots id (:transform data))]
                         (reduce (fn [a sid] (assoc a sid t)) acc (subtree-ids id))))
                     {}
                     geometry-entries))

                  ;; Context lost / mid-reload: do not call into WASM. Use
                  ;; root transforms (and splat translation onto descendants
                  ;; when we can) so the commit still lands in file data.
                  (not (wasm.api/initialized?))
                  (if translation?
                    (reduce
                     (fn [acc [id data]]
                       (let [t (:transform data)]
                         (reduce (fn [a sid] (assoc a sid t)) acc (subtree-ids id))))
                     {}
                     geometry-entries)
                    (into {}
                          (map (fn [[id data]] [id (:transform data)]))
                          geometry-entries))

                  :else
                  (into {} (wasm.api/propagate-modifiers geometry-entries snap-pixel? snap-ignore-axis)))

                ;; Guides and comment threads live in page space
                page-transforms
                transforms

                transforms
                (cond-> transforms
                  board-space? (as-> $ (cfbs/page-transforms->board objects $)))

                transform-shape
                (cached-transform transforms)

                ignore-tree
                (calculate-ignore-tree-wasm transforms objects transform-shape
                                            {:members-only board-space?})

                ;; Board space, when the gesture turns, flips or resizes:
                ;; labels and touched flags as page space sets them
                page-objects
                (when (and board-space? (not translation?))
                  (dsh/lookup-page-objects state))

                copy-ids
                (when (some? page-objects)
                  (into [] (filter #(ctk/in-component-copy? (get objects %))) (keys page-transforms)))

                followers
                (when (some? page-objects)
                  (get-follower-ids objects page-transforms transforms))

                ;; The shapes that follow their board and need the labels
                ;; page space gives them
                label-ids
                (if (some? page-objects)
                  (get-label-ids objects modif-tree page-transforms transforms followers)
                  #{})

                page-tree
                (when (some? page-objects)
                  (get-page-modif-tree modif-tree objects (-> copy-ids
                                                              (into (keys transforms))
                                                              (into label-ids))))

                page-labels
                (when (some? page-objects)
                  (page-labels-fn objects page-tree page-transforms transforms))

                ;; The transform page space derives from the points of
                ;; each shape it turns or flips
                page-transform
                (when (some? page-objects)
                  (page-transform-fn objects page-transforms transforms))

                ;; The shapes that follow their board and need it
                transform-ids
                (if (some? page-objects)
                  (get-transform-ids objects followers page-transform)
                  #{})

                ;; The boards whose space that transform changes, and the
                ;; shapes stored in it, which keep their place on the page
                rebases
                (if (some? page-objects)
                  (get-space-rebases objects (concat (keys transforms) transform-ids)
                                     transform-shape page-transform page-transforms transforms)
                  {})

                rebase-ids
                (into #{} (mapcat #(cfbs/frame-member-ids objects %)) (keys rebases))

                ;; A commit that ignores touched, as a layout pass, marks
                ;; no copy in page space either
                page-touched
                (when (and (seq copy-ids) (not (:ignore-touched params)))
                  (get-page-touched page-objects page-tree page-transforms copy-ids))

                ;; The copies take page space's touched flags: their
                ;; stored geometry marks nothing
                ignore-tree
                (reduce #(assoc %1 %2 true) ignore-tree copy-ids)

                options
                (-> params
                    (assoc :reg-objects? true)
                    (assoc :ignore-tree ignore-tree)
                    (assoc :translation? translation?)
                    (assoc :stored-geometry board-space?)
                    ;; Attributes that can change in the transform. This
                    ;; way we don't have to check all the attributes
                    (assoc :attrs (cond-> transform-attrs
                                    (some? page-touched)
                                    (conj :touched :remote-synced))))

                ;; Before propagation, for `get-page-resize-ids`, which
                ;; propagates it with page-space rules
                unpropagated-tree
                modif-tree

                modif-tree
                (propagate-structure-modifiers modif-tree (dsh/lookup-page-objects state) board-space?)

                ids
                (-> (set (keys modif-tree))
                    (into xf:without-uuid-zero (keys transforms))
                    (into (filter #(not= (get page-touched %) (dm/get-in objects [% :touched])))
                          copy-ids)
                    (into label-ids)
                    (into transform-ids)
                    (into rebase-ids))

                options
                (cond-> options
                  translation?
                  (assoc :resize-ids (get-resize-ids objects ids transforms))

                  ;; Board contents that follow their board are not
                  ;; written, but page space regenerates the groups and
                  ;; bools that hold them
                  (and board-space? (not translation?))
                  (assoc :resize-ids (into (get-page-resize-ids unpropagated-tree objects page-transforms)
                                           ids)))

                update-shape
                (fn [shape]
                  (let [id        (dm/get-prop shape :id)
                        modifiers (dm/get-in modif-tree [id :modifiers])
                        rebase    (get rebases (dm/get-prop shape :frame-id))]
                    (cond-> (-> shape
                                (transform-shape)
                                (ctm/apply-structure-modifiers modifiers))
                      (and (some? page-transform)
                           (or (contains? transforms id) (contains? transform-ids id)))
                      (page-transform)

                      (and (some? page-labels)
                           (or (contains? transforms id) (contains? label-ids id)))
                      (page-labels)

                      (and (contains? page-touched id)
                           (not= (get page-touched id) (:touched shape)))
                      (-> (assoc :touched (get page-touched id))
                          (dissoc :remote-synced))

                      (some? rebase)
                      (gbs/rebase-shape (:matrix rebase) (:world rebase)))))

                undo-id (js/Symbol)]

            (rx/concat
             (if undo-transation?
               (rx/of (dwu/start-undo-transaction undo-id))
               (rx/empty))
             (rx/of
              (clear-local-transform)
              (ptk/event ::dwg/move-frame-guides {:ids ids :transforms page-transforms})
              (ptk/event ::dwcm/move-frame-comment-threads page-transforms)
              (dwsh/update-shapes ids update-shape options))

             (if undo-transation?
               (rx/of (dwu/commit-undo-transaction undo-id))
               (rx/empty)))))))))

(def ^:private
  xf-rotation-shape
  (comp
   (remove #(get % :blocked false))
   (filter #(:rotation (get editable-attrs (:type %))))
   (map :id)))

(defn set-rotation-modifiers
  ([angle shapes]
   (set-rotation-modifiers angle shapes (-> shapes gsh/shapes->rect grc/rect->center)))

  ([angle shapes center]
   (ptk/reify ::set-rotation-modifiers
     ptk/UpdateEvent
     (update [_ state]
       (let [objects (dsh/lookup-page-objects state)
             ids     (sequence xf-rotation-shape shapes)

             get-modifier
             (fn [shape]
               (ctm/rotation-modifiers shape center angle))

             modif-tree
             (-> (build-modif-tree ids objects get-modifier)
                 (gm/set-objects-modifiers objects))]

         (assoc state :workspace-modifiers modif-tree))))))

;; This function is similar to set-rotation-modifiers but:
;; - It consideres the center for everyshape instead of the center of the total selrect
;; - The angle param is the desired final value, not a delta
(defn set-delta-rotation-modifiers
  [angle shapes {:keys [center delta? page-id] :or {center nil delta? false}}]
  (ptk/reify ::set-delta-rotation-modifiers
    ptk/UpdateEvent
    (update [_ state]
      (let [page-id (or page-id (:current-page-id state))
            objects (dsh/lookup-page-objects state page-id)
            ids
            (->> shapes
                 (remove #(get % :blocked false))
                 (filter #(contains? (get editable-attrs (:type %)) :rotation))
                 (map :id))

            get-modifier
            (fn [shape]
              (let [delta  (if delta? angle (- angle (:rotation shape)))
                    center (or center (gsh/shape->center shape))]
                (ctm/rotation-modifiers shape center delta)))

            modif-tree
            (-> (build-modif-tree ids objects get-modifier)
                (gm/set-objects-modifiers objects))]

        (assoc state :workspace-modifiers modif-tree)))))

(defn apply-modifiers*
  "A lower-level version of apply-modifiers, that expects receive ready
  to use objects, object-modifiers and text-modifiers."
  [objects object-modifiers text-modifiers options]
  (ptk/reify ::apply-modifiers*
    ptk/WatchEvent
    (watch [_ _ _]
      (let [ids
            (into [] xf:without-uuid-zero (keys object-modifiers))

            ids-with-children
            (into ids
                  (mapcat (partial cfh/get-children-ids objects))
                  ids)

            ignore-tree
            (calculate-ignore-tree object-modifiers objects)

            options
            (-> options
                (assoc :reg-objects? true)
                (assoc :ignore-tree ignore-tree)
                ;; Attributes that can change in the transform. This
                ;; way we don't have to check all the attributes
                (assoc :attrs transform-attrs))

            update-shape
            (fn [shape]
              (let [shape-id    (dm/get-prop shape :id)
                    modifiers   (dm/get-in object-modifiers [shape-id :modifiers])
                    text-shape? (cfh/text-shape? shape)
                    pos-data    (when ^boolean text-shape?
                                  (dm/get-in text-modifiers [shape-id :position-data]))]

                (-> shape
                    (gsh/transform-shape modifiers)
                    (cond-> (d/not-empty? pos-data)
                      (assoc-position-data pos-data shape)))))]

        (rx/of (ptk/event ::dwg/move-frame-guides {:ids ids-with-children :modifiers object-modifiers})
               (ptk/event ::dwcm/move-frame-comment-threads ids-with-children)
               (dwsh/update-shapes ids update-shape options))))))

(defn apply-modifiers
  ([]
   (apply-modifiers nil))
  ([{:keys [modifiers undo-transation? ignore-constraints
            ignore-snap-pixel page-id]
     :or {undo-transation? true  ignore-constraints false
          ignore-snap-pixel false}
     :as options}]
   (ptk/reify ::apply-modifiers
     ptk/WatchEvent
     (watch [_ state _]
       (let [text-modifiers (get state :workspace-text-modifier)
             page-id        (or page-id (:current-page-id state))
             objects        (dsh/lookup-page-objects state page-id)

             object-modifiers
             (if (some? modifiers)
               (calculate-modifiers state ignore-constraints ignore-snap-pixel modifiers page-id)
               (get state :workspace-modifiers))

             undo-id
             (js/Symbol)]

         (rx/concat
          (if undo-transation?
            (rx/of (dwu/start-undo-transaction undo-id))
            (rx/empty))
          (rx/of (apply-modifiers* objects object-modifiers text-modifiers options)
                 (fn [state]
                   (let [ids (into [] xf:without-uuid-zero (keys object-modifiers))]
                     (update state :workspace-text-modifier #(apply dissoc % ids)))))
          (if (nil? modifiers)
            (rx/of (clear-local-transform))
            (rx/empty))
          (if undo-transation?
            (rx/of (dwu/commit-undo-transaction undo-id))
            (rx/empty))))))))

;; Pure function to determine next grow-type for text layers
(defn next-grow-type
  [current-grow-type scalev]
  (cond
    (= current-grow-type :fixed)
    :fixed

    (and (not (mth/close? (:y scalev) 1.0))
         (or (= current-grow-type :auto-width)
             (= current-grow-type :auto-height)))
    :fixed

    (and (not (mth/close? (:x scalev) 1.0))
         (= current-grow-type :auto-width))
    :auto-height

    :else
    current-grow-type))
