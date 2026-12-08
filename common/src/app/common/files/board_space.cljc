;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS SUBSIDIARY SL

(ns app.common.files.board-space
  "Conversion of whole containers and file data between page space and
  board space (see `app.common.geom.board-space`).

  A file with the `feature` stores its geometry in board space, other
  files in page space. When a client works in the other space, its data
  is converted where it is served, and its changes are applied in its
  space and written back in the file's (`write-back-objects`,
  `write-back-board`). Data held in board space carries
  `[:options :board-space]`, so code that applies changes, such as the
  rebase of moved shapes in `:mov-objects`, knows which space it works
  in."
  (:require
   [app.common.data.macros :as dm]
   [app.common.files.helpers :as cfh]
   [app.common.geom.board-space :as gbs]
   [app.common.geom.shapes :as gsh]
   [app.common.math :as mth]
   [app.common.types.path :as path]
   [app.common.types.path.impl :as path.impl]
   [app.common.uuid :as uuid]))

#?(:clj (set! *warn-on-reflection* true))

(def feature
  "File and client feature: a file with it stores board-space geometry,
  and a client that declares it works in board space."
  "fdata/board-space")

(defn board-space-data?
  "True when the file data holds board-space geometry."
  [data]
  (true? (dm/get-in data [:options :board-space])))

(def ^:private none
  "Stands for a cached nil."
  #?(:cljs #js {} :clj (Object.)))

(defn- frame-cache
  "A mutable map frame id => matrix for one conversion. CLJS keys it by
  the id's string, which is cheaper to hash than the id."
  []
  #?(:cljs (js/Map.) :clj (java.util.HashMap.)))

(defn- cached-for-frame
  "The value `(compute frame-id)` kept in `cache`."
  [cache frame-id compute]
  #?(:cljs
     (let [key   (str frame-id)
           found (.get ^js cache key)]
       (if (some? found)
         (when-not (identical? found none) found)
         (let [result (compute frame-id)]
           (.set ^js cache key (if (nil? result) none result))
           result)))
     :clj
     (let [^java.util.HashMap cache cache
           found (.get cache frame-id)]
       (if (some? found)
         (when-not (identical? found none) found)
         (let [result (compute frame-id)]
           (.put cache frame-id (if (nil? result) none result))
           result)))))

(defn- frame-page-space
  "Space of the frame of `shape` in page-space `objects`: the board's
  own space matrix, since its stored geometry is already in page
  space. `cache` comes from `frame-cache`."
  [objects shape cache]
  (let [frame-id (dm/get-prop shape :frame-id)]
    (when-not (or (nil? frame-id)
                  (= frame-id uuid/zero)
                  (= frame-id (dm/get-prop shape :id)))
      (cached-for-frame cache frame-id
                        (fn [frame-id]
                          (let [frame (get objects frame-id)]
                            (when (gbs/board? frame)
                              (gbs/inverse (gbs/space-matrix frame)))))))))

(defn- editable?
  [objects]
  #?(:cljs (implements? IEditableCollection objects)
     :clj (instance? clojure.lang.IEditableCollection objects)))

(defn- update-shapes
  "Applies `f` to every shape of `objects`, keeping the shapes `f`
  returns unchanged as they are, so lazily decoded maps keep them
  encoded. Returns `objects` itself when `f` changes no shape."
  [objects f]
  (if (editable? objects)
    (let [result (reduce-kv (fn [result id shape]
                              (let [shape' (f shape)]
                                (if (identical? shape shape')
                                  result
                                  (assoc! (if (nil? result) (transient objects) result) id shape'))))
                            nil
                            objects)]
      (if (nil? result) objects (persistent! result)))
    (reduce-kv (fn [result id shape]
                 (let [shape' (f shape)]
                   (if (identical? shape shape')
                     result
                     (assoc result id shape'))))
               objects
               objects)))

(defn- nearest-board-id
  "Id of the nearest board among the ancestors of shape `id`, the root
  frame at the top. A shape whose parent chain is broken keeps the
  `:frame-id` it has."
  [objects id cache]
  (loop [id id depth 0 pending []]
    (let [cached (get @cache id)]
      (if (some? cached)
        (do (run! #(vswap! cache assoc % cached) pending) cached)
        (let [shape     (get objects id)
              parent-id (get shape :parent-id)
              parent    (get objects parent-id)
              result    (cond
                          (= parent-id uuid/zero)
                          uuid/zero

                          (or (nil? parent) (= parent-id id) (> depth 256))
                          (get shape :frame-id)

                          (gbs/board? parent)
                          parent-id

                          :else
                          ::parent)]
          (if (= result ::parent)
            (recur parent-id (inc depth) (conj pending id))
            (do (run! #(vswap! cache assoc % result) (conj pending id))
                result)))))))

(defn repair-frame-ids
  "`objects` with the `:frame-id` of every shape naming the nearest board
  among its ancestors, or the root frame. Board-space geometry is stored
  in the space of that shape, so a stale value places the shape wrongly.
  Returns `objects` itself when every value is right."
  [objects]
  (let [cache (volatile! {})]
    (reduce-kv (fn [result id shape]
                 (if (= id uuid/zero)
                   result
                   (let [frame-id (nearest-board-id objects id cache)]
                     (if (= frame-id (get shape :frame-id))
                       result
                       (assoc result id (assoc shape :frame-id frame-id))))))
               objects
               objects)))

(defn objects->board-space
  "Converts page-space `objects` to board space."
  [objects]
  (let [cache (frame-cache)]
    (update-shapes objects
                   (fn [shape]
                     (gbs/transform-geometry shape (frame-page-space objects shape cache))))))

(def ^:private max-depth
  "Frame chains deeper than this are broken data (see
  `gbs/get-frame-world-matrix`)."
  256)

(defn- frame-world
  "World matrix of the space of board `frame-id` in board-space
  `objects`, as `gbs/get-frame-world-matrix` gives it, kept in `cache`
  (see `frame-cache`) along the frame chain."
  [objects cache frame-id depth]
  (when-not (or (nil? frame-id) (= frame-id uuid/zero) (> depth max-depth))
    (cached-for-frame cache frame-id
                      (fn [frame-id]
                        (let [frame (get objects frame-id)]
                          (when (gbs/board? frame)
                            (let [parent (dm/get-prop frame :frame-id)]
                              (gbs/multiply (when-not (= parent frame-id)
                                              (frame-world objects cache parent (inc depth)))
                                            (gbs/space-matrix frame)))))))))

(defn world-matrices
  "A function from a frame id to the world matrix of its space in
  board-space `objects`, nil for the identity (see
  `gbs/get-frame-world-matrix`). It keeps the matrices it computes, so
  it serves one version of `objects`."
  [objects]
  (let [cache (frame-cache)]
    (fn [frame-id]
      (frame-world objects cache frame-id 0))))

(defn objects->page-space
  "Converts board-space `objects` to page space. A broken board that
  names itself as its frame stays as it is, as `objects->board-space`
  leaves it. With `all-objects`, `objects` is a part of the board-space
  `all-objects`, such as a board's subtree: only its shapes are
  converted, and their frame chains are read from `all-objects`, so each
  comes out as converting all of `all-objects` gives it."
  ([objects]
   (objects->page-space objects objects))
  ([objects all-objects]
   (let [cache (frame-cache)]
     (update-shapes objects
                    (fn [shape]
                      (let [frame-id (dm/get-prop shape :frame-id)]
                        (if (or (nil? frame-id)
                                (= frame-id uuid/zero)
                                (= frame-id (dm/get-prop shape :id)))
                          shape
                          (gbs/transform-geometry shape (frame-world all-objects cache frame-id 0)))))))))

(defn shape->page-space
  "Page-space version of the board-space `shape`, using the frame chain
  in board-space `objects`. `cache` is an optional volatile map that
  keeps world matrices by frame id."
  ([objects shape]
   (gbs/shape->page objects shape))
  ([objects shape cache]
   (gbs/shape->page objects shape cache)))

(defn- update-containers
  [data f]
  (cond-> data
    (contains? data :pages-index)
    (update :pages-index
            (fn [pages-index]
              (reduce-kv (fn [result id page]
                           (if (contains? page :objects)
                             (assoc result id (update page :objects f))
                             result))
                         pages-index
                         pages-index)))

    (contains? data :components)
    (update :components
            (fn [components]
              (reduce-kv (fn [result id component]
                           (if (contains? component :objects)
                             (assoc result id (update component :objects f))
                             result))
                         components
                         components)))))

(defn data->board-space
  "Converts page-space file data to board space and marks it."
  [data]
  (if (board-space-data? data)
    data
    (-> data
        (update-containers objects->board-space)
        (assoc-in [:options :board-space] true))))

(defn unmark
  "`data` without the board-space mark. `:options` goes too when the
  mark was all it held, as in data that had no options before it was
  marked."
  [data]
  (let [options (dissoc (:options data) :board-space)]
    (if (empty? options)
      (dissoc data :options)
      (assoc data :options options))))

(defn data->page-space
  "Converts board-space file data to page space and clears the mark."
  [data]
  (if (board-space-data? data)
    (-> data
        (update-containers objects->page-space)
        (unmark))
    data))

(def ^:private geometry-keys
  [:x :y :width :height :selrect :points :transform :transform-inverse
   :rotation :flip-x :flip-y :content :position-data :svg-viewbox])

(defn same-geometry?
  "True when `a` and `b` hold the very same geometry values."
  [a b]
  (every? (fn [k] (identical? (get a k) (get b k))) geometry-keys))

(defn with-stored-geometry
  "`shape` with the geometry of `stored`, the same shape in another
  space."
  [shape stored]
  (reduce (fn [shape k]
            (if (contains? stored k)
              (assoc shape k (get stored k))
              (dissoc shape k)))
          shape
          geometry-keys))

(defn- get-rect-center
  "The centre of `rect`, as `[x y]`."
  [rect]
  [(+ (:x rect) (/ (:width rect) 2))
   (+ (:y rect) (/ (:height rect) 2))])

(defn update-group-selrect
  "`gsh/update-group-selrect` for `group`, stored in board-space
  `objects`: the group takes the box of its `children`, in its own
  space. Its `:svg-viewbox`, which board space stores as page space
  does (see `app.common.geom.board-space`), moves by the offsets of the
  group's box on the page, as in page space: in a turned or flipped
  board they are not the offsets in the board when the centre of the
  box moves."
  [objects group children]
  (let [resized (gsh/update-group-selrect group children)
        before  (:selrect group)
        after   (:selrect resized)
        world   (when (and (some? (:svg-viewbox group)) (some? before) (some? after))
                  (gbs/get-shape-world-matrix objects group))]
    (if (gbs/translation-only? world)
      resized
      (let [[bx by] (get-rect-center before)
            [ax ay] (get-rect-center after)
            dx      (- ax bx)
            dy      (- ay by)
            ;; The page offset of the centre, the linear part of `world`
            ;; applied to its offset in the board, less that offset
            px      (- (+ (* (dm/get-prop world :a) dx) (* (dm/get-prop world :c) dy)) dx)
            py      (- (+ (* (dm/get-prop world :b) dx) (* (dm/get-prop world :d) dy)) dy)]
        (update resized :svg-viewbox
                (fn [viewbox]
                  (-> viewbox
                      (update :x + px)
                      (update :y + py))))))))

(def ^:private content-tolerance
  "Path coordinates of a bool built again on the page that part from
  the ones it stores by less than this, on the page, are the same: the
  way to the page and back rounds them to float32 twice, at the size
  of the page values. Half a thousandth, so the page view of the stored
  path stays within a thousandth of the path page space builds."
  5e-4)

(def ^:private content-relative-tolerance
  "The same, for large coordinates: about two float32 ulps of the
  value."
  2.5e-7)

(defn- close-coord?
  [a b]
  (<= (mth/abs (- a b))
      (max content-tolerance
           (* content-relative-tolerance (max (mth/abs a) (mth/abs b))))))

(defn- close-point?
  "True when the points (`x`, `y`) and (`x'`, `y'`), stored in the
  space whose world matrix is `world`, are close on the page."
  [world x y x' y']
  (let [a (dm/get-prop world :a)
        b (dm/get-prop world :b)
        c (dm/get-prop world :c)
        d (dm/get-prop world :d)
        e (dm/get-prop world :e)
        f (dm/get-prop world :f)]
    (and (close-coord? (+ (* a x) (* c y) e) (+ (* a x') (* c y') e))
         (close-coord? (+ (* b x) (* d y) f) (+ (* b x') (* d y') f)))))

(defn- close-points?
  "True when the points `a` and `b` of a shape, stored in the space
  whose world matrix is `world`, are close on the page, in the same
  order."
  [world a b]
  (and (vector? a)
       (vector? b)
       (== (count a) (count b))
       (every? true? (map (fn [p q]
                            (close-point? world
                                          (dm/get-prop p :x) (dm/get-prop p :y)
                                          (dm/get-prop q :x) (dm/get-prop q :y)))
                          a b))))

(defn- segment-values
  [type c1x c1y c2x c2y x y]
  [type c1x c1y c2x c2y x y])

(defn- close-segment?
  "True when the segments `a` and `b`, each `[type c1x c1y c2x c2y x
  y]` of a path stored in the space whose world matrix is `world`, have
  one type and points close on the page in the slots it reads: the end
  of a move or a line, the handles too for a curve, none for a close
  path, where render-wasm leaves numbers (see `cfpv/same-segments?`)."
  [world a b]
  (and (= (nth a 0) (nth b 0))
       (case (nth a 0)
         (:move-to :line-to)
         (close-point? world (nth a 5) (nth a 6) (nth b 5) (nth b 6))

         :curve-to
         (and (close-point? world (nth a 1) (nth a 2) (nth b 1) (nth b 2))
              (close-point? world (nth a 3) (nth a 4) (nth b 3) (nth b 4))
              (close-point? world (nth a 5) (nth a 6) (nth b 5) (nth b 6)))

         :close-path
         true)))

(defn- close-content?
  "True when path contents `a` and `b`, stored in the space whose world
  matrix is `world`, hold the same segments, with the points each type
  reads within `content-tolerance` on the page (see `close-segment?`)."
  [world a b]
  (and (path.impl/path-data? a)
       (path.impl/path-data? b)
       (let [size (count a)]
         (and (== size (count b))
              (loop [index 0]
                (or (>= index size)
                    (and (close-segment? world
                                         (path.impl/-lookup a index segment-values)
                                         (path.impl/-lookup b index segment-values))
                         (recur (inc index)))))))))

(defn update-bool-shape
  "`path/update-bool-shape` for `bool`, stored in board-space `objects`:
  the bool takes the path its contents give it, in its own space. In a
  space that turns or flips, it is built on the page and brought back,
  as page space builds it there. The path algorithms do not give the
  same result in every space: a union of parts that a flip turned over
  runs the other way, and the edges that two parts share, or that meet
  at a corner, split in one space and not in another. The flips of the
  bool, which the page view toggles on x, set the order of its points.
  The bool keeps the path it stores when the new one parts from it, in
  the slots each segment type reads, by the rounding of the way there
  and back alone, and stays as stored when its points do too, so a turn
  of its board does not write it. That rounding grows with the page
  values, so both checks measure on the page."
  [objects bool]
  (let [world (gbs/get-shape-world-matrix objects bool)]
    (if (gbs/translation-only? world)
      (path/update-bool-shape bool objects)
      (let [cache  (volatile! {})
            page   (reduce (fn [result id]
                             (assoc result id (gbs/shape->page objects (get objects id) cache)))
                           objects
                           (cfh/get-children-ids objects (dm/get-prop bool :id)))
            built  (-> (gbs/transform-geometry bool world)
                       (path/update-bool-shape page)
                       (gbs/transform-geometry (gbs/inverse world)))
            stored (:content bool)]
        (cond
          (not (close-content? world (:content built) stored))
          built

          (close-points? world (:points built) (:points bool))
          bool

          :else
          (assoc built :content stored))))))

(defn- board-moved?
  "True when board `after` has a different space than `before`, so its
  contents move on the page."
  [before after]
  (and (gbs/board? after)
       (or (nil? before)
           (not= (dm/get-prop before :frame-id) (dm/get-prop after :frame-id))
           (and (not (same-geometry? before after))
                (not= (gbs/space-matrix before) (gbs/space-matrix after))))))

(defn- into-descendants
  [objects result id]
  (reduce (fn [result child-id]
            (into-descendants objects (conj result child-id) child-id))
          result
          (dm/get-prop (get objects id) :shapes)))

(defn page-changed-ids
  "`ids`, the shapes that differ between board-space objects `before`
  and `after`, with the descendants of the boards among them whose
  space changed: the shapes whose page geometry may differ."
  [before after ids]
  (reduce (fn [result id]
            (if (board-moved? (get before id) (get after id))
              (into-descendants after result id)
              result))
          (set ids)
          ids))

(defn write-back-objects
  "Page-space `stored` objects updated with the changes that took their
  board-space version `before` to `after`. Only changed shapes and the
  contents of boards whose space changed are converted: every other
  shape keeps its stored value. A changed shape whose geometry and frame
  did not change keeps its stored geometry, so it carries no rounding
  from the round trip."
  [stored before after]
  (let [changed   (persistent!
                   (reduce-kv (fn [result id shape]
                                (if (identical? shape (get before id))
                                  result
                                  (conj! result id)))
                              (transient [])
                              after))
        followers (reduce (fn [result id]
                            (if (board-moved? (get before id) (get after id))
                              (into-descendants after result id)
                              result))
                          #{}
                          changed)
        cache     (volatile! {})
        write     (fn [result id]
                    (let [shape    (get after id)
                          previous (get before id)]
                      (assoc result id
                             (if (and (some? previous)
                                      (not (contains? followers id))
                                      (= (dm/get-prop previous :frame-id)
                                         (dm/get-prop shape :frame-id))
                                      (same-geometry? previous shape))
                               (with-stored-geometry shape (get stored id))
                               (gbs/shape->page after shape cache)))))
        result    (reduce write stored changed)
        result    (reduce write result (remove (set changed) followers))]
    (reduce-kv (fn [result id _]
                 (if (contains? after id)
                   result
                   (dissoc result id)))
               result
               before)))

(defn frame-member-ids
  "Ids stored in the space of board `frame-id`: its descendants, down to
  and including nested boards."
  [objects frame-id]
  (letfn [(walk [result id]
            (reduce (fn [result child-id]
                      (let [child (get objects child-id)]
                        (cond
                          (nil? child)
                          result

                          (gbs/board? child)
                          (conj! result child-id)

                          :else
                          (walk (conj! result child-id) child-id))))
                    result
                    (dm/get-prop (get objects id) :shapes)))]
    (persistent! (walk (transient []) frame-id))))

(defn write-back-board
  "Board-space `stored` objects updated with the changes that took their
  page-space version `before` to `after`, the other way round from
  `write-back-objects`. Changed shapes are converted to the space their board
  has after the changes, and so are the shapes stored in the space of a
  board whose space changed, since they keep their page position. A
  changed shape that is neither, and whose geometry and frame did not
  change, keeps its stored geometry. Every other shape keeps its stored
  value."
  [stored before after]
  (let [changed   (persistent!
                   (reduce-kv (fn [result id shape]
                                (if (identical? shape (get before id))
                                  result
                                  (conj! result id)))
                              (transient [])
                              after))
        removed   (persistent!
                   (reduce-kv (fn [result id _]
                                (if (contains? after id)
                                  result
                                  (conj! result id)))
                              (transient [])
                              before))
        followers (reduce (fn [result id]
                            (if (board-moved? (get before id) (get after id))
                              (into result (frame-member-ids after id))
                              result))
                          #{}
                          changed)
        cache     (frame-cache)
        write     (fn [result id]
                    (let [shape (get after id)]
                      (assoc result id
                             (if (and (not (contains? followers id))
                                      (= (dm/get-prop (get before id) :frame-id)
                                         (dm/get-prop shape :frame-id))
                                      (same-geometry? (get before id) shape))
                               (with-stored-geometry shape (get stored id))
                               (gbs/transform-geometry shape (frame-page-space after shape cache))))))
        result    (reduce write stored changed)
        result    (reduce write result (remove (set changed) followers))]
    (reduce dissoc result removed)))

(defn get-rebase-matrix
  "Matrix that moves a shape stored in the space of board `from-id` to
  the space of board `to-id`, keeping its page position. Both frames
  are read from board-space `objects`. nil when it is the identity."
  [objects from-id to-id cache]
  (when-not (= from-id to-id)
    (gbs/multiply (gbs/inverse (gbs/get-frame-world-matrix objects to-id cache))
                  (gbs/get-frame-world-matrix objects from-id cache))))

(defn- follower-matrix?
  "True when `mtx` moves a shape by less than the rounding of composing
  board matrices: the shape only follows its board."
  [mtx]
  (or (nil? mtx)
      (and (mth/close? 1 (dm/get-prop mtx :a) 1e-9)
           (mth/close? 0 (dm/get-prop mtx :b) 1e-9)
           (mth/close? 0 (dm/get-prop mtx :c) 1e-9)
           (mth/close? 1 (dm/get-prop mtx :d) 1e-9)
           (mth/close? 0 (dm/get-prop mtx :e) 1e-6)
           (mth/close? 0 (dm/get-prop mtx :f) 1e-6))))

(defn- gesture-spaces
  "For a gesture with the page-space `transforms` on board-space
  `objects`, two functions that share their caches: the transform of a
  shape id in the space it is stored in, `W'⁻¹ · M · W` (nil when
  `transforms` has none), and the world matrix `W'` of the space a
  shape id is stored in once the gesture is done (nil for the
  identity). `W` and `W'` are the world matrices of the shape's frame
  before and after the gesture."
  [objects transforms]
  (let [old-cache (volatile! {})
        new-cache (volatile! {})
        inv-cache (volatile! {})]
    (letfn [(frame-of [id]
              (let [frame-id (dm/get-in objects [id :frame-id])]
                (if (= frame-id id) uuid/zero frame-id)))

            (new-world [frame-id]
              (if (or (nil? frame-id) (= frame-id uuid/zero))
                nil
                (let [cached (get @new-cache frame-id ::none)]
                  (if (not= cached ::none)
                    cached
                    (let [frame  (get objects frame-id)
                          local  (to-board frame-id)
                          frame' (cond-> frame (some? local) (gsh/apply-transform local))
                          result (when (gbs/board? frame)
                                   (gbs/multiply (new-world (frame-of frame-id))
                                                 (gbs/space-matrix frame')))]
                      (vswap! new-cache assoc frame-id result)
                      result)))))

            (new-world-inverse [frame-id]
              (let [cached (get @inv-cache frame-id ::none)]
                (if (not= cached ::none)
                  cached
                  (let [result (gbs/inverse (new-world frame-id))]
                    (vswap! inv-cache assoc frame-id result)
                    result))))

            (to-board [id]
              (when-let [mtx (get transforms id)]
                (let [frame-id (frame-of id)]
                  (gbs/multiply (new-world-inverse frame-id)
                                (gbs/multiply mtx (gbs/get-frame-world-matrix objects frame-id old-cache))))))]

      [to-board
       (fn [id]
         (new-world (frame-of id)))])))

(defn world-after-fn
  "For a gesture with the page-space `transforms` on board-space
  `objects`: a function from a shape id to the world matrix of the
  space the shape is stored in once the gesture is done, nil for the
  identity. It is the `W'` of `page-transforms->board`."
  [objects transforms]
  (nth (gesture-spaces objects transforms) 1))

(defn page-transforms->board
  "Converts the page-space `transforms` of a gesture, a map from shape id
  to matrix, to the space each shape is stored in, in board-space
  `objects`: `W'⁻¹ · M · W`, with `W` and `W'` the world matrices of the
  shape's frame before and after the gesture. Shapes that only follow
  their board are left out, so a moved board writes itself only, and
  shapes missing from `transforms` follow their board too: a shape that
  stays on the page while its board's space changes needs an entry,
  even the identity."
  [objects transforms]
  (let [to-board (nth (gesture-spaces objects transforms) 0)]
    (reduce-kv (fn [result id _]
                 (let [mtx (to-board id)]
                   (if (follower-matrix? mtx)
                     result
                     (assoc result id mtx))))
               {}
               transforms)))
