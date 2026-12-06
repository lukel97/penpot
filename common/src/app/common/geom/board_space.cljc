;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS SUBSIDIARY SL

(ns app.common.geom.board-space
  "Board-space shape geometry.

  In board space every shape keeps its geometry (`:x`, `:y`,
  `:selrect`, `:points`, `:transform`, `:transform-inverse`,
  `:rotation`, `:flip-x`, `:flip-y`, path and bool `:content`, text
  `:position-data` and `:svg-viewbox`) in the space of its nearest
  board, the shape named by `:frame-id`. A board is stored in the space
  of its own parent board. Shapes on the page root, or whose
  `:frame-id` is missing or names something that is not a board, live
  in page space.

  The space of a board B is the affine map `A = [T | o]` that takes a
  point in B's space to B's parent space: `T` is the linear part of
  B's `:transform` and `o` is where B's unrotated top-left corner
  lands. Moving, rotating or flipping a board changes `A` alone, so its
  contents keep their stored values.

  The world (page) matrix of a board is the product of the spaces along
  its `:frame-id` chain, outermost first. Conversions use plain matrix
  products, never snapping, so the JVM and the browser agree."
  (:require
   [app.common.data :as d]
   [app.common.data.macros :as dm]
   [app.common.geom.matrix :as gmt]
   [app.common.geom.point :as gpt]
   [app.common.geom.rect :as grc]
   [app.common.math :as mth]
   [app.common.types.path :as path]
   [app.common.uuid :as uuid]))

#?(:clj (set! *warn-on-reflection* true))

(def ^:private max-depth
  "Frame chains deeper than this are treated as broken data."
  256)

(defn board?
  "True when `shape` is a board (a frame shape)."
  [shape]
  (and (some? shape) (= :frame (dm/get-prop shape :type))))

;; --- Matrices

(defn identity-matrix?
  "True when `mtx` is nil or exactly the identity. No tolerance."
  [mtx]
  (or (nil? mtx)
      (and (== 1 (dm/get-prop mtx :a))
           (== 0 (dm/get-prop mtx :b))
           (== 0 (dm/get-prop mtx :c))
           (== 1 (dm/get-prop mtx :d))
           (== 0 (dm/get-prop mtx :e))
           (== 0 (dm/get-prop mtx :f)))))

(defn translation-only?
  "True when the linear part of `mtx` is exactly the identity."
  [mtx]
  (or (nil? mtx)
      (and (== 1 (dm/get-prop mtx :a))
           (== 0 (dm/get-prop mtx :b))
           (== 0 (dm/get-prop mtx :c))
           (== 1 (dm/get-prop mtx :d)))))

(defn multiply
  "`m1 · m2` (`m2` applies first). A nil matrix is the identity, and
  nil is returned when both are."
  [m1 m2]
  (cond
    (nil? m1) m2
    (nil? m2) m1
    :else     (gmt/multiply m1 m2)))

(defn inverse
  "Inverse of the affine `mtx`, or nil (the identity) when `mtx` is nil.
  A singular matrix inverts as its translation alone."
  [mtx]
  (when (some? mtx)
    (or (gmt/inverse mtx)
        (gmt/matrix 1 0 0 1
                    (- (dm/get-prop mtx :e))
                    (- (dm/get-prop mtx :f))))))

(defn- linear
  "The linear part of `mtx`, without its translation."
  [mtx]
  (gmt/matrix (dm/get-prop mtx :a) (dm/get-prop mtx :b)
              (dm/get-prop mtx :c) (dm/get-prop mtx :d)
              0 0))

(defn- map-x
  [mtx x y]
  (+ (* (dm/get-prop mtx :a) x) (* (dm/get-prop mtx :c) y) (dm/get-prop mtx :e)))

(defn- map-y
  [mtx x y]
  (+ (* (dm/get-prop mtx :b) x) (* (dm/get-prop mtx :d) y) (dm/get-prop mtx :f)))

(defn transform-point
  "Applies `mtx` to `point`. A nil matrix returns the point as is."
  [point mtx]
  (if (nil? mtx)
    point
    (let [x (dm/get-prop point :x)
          y (dm/get-prop point :y)]
      (gpt/point (map-x mtx x y) (map-y mtx x y)))))

;; --- Space of a board

(defn space-matrix
  "The space of `board`: the affine map from the board's space to its
  parent's. nil when it is the identity (an unrotated board at the
  origin of its parent)."
  [board]
  (let [selrect (dm/get-prop board :selrect)
        x       (d/nilv (:x selrect) 0)
        y       (d/nilv (:y selrect) 0)
        tf      (:transform board)]
    (if (or (nil? tf) (translation-only? tf))
      ;; Exactly (x, y) for unrotated boards: no float noise from (I - T).
      (when-not (and (== 0 x) (== 0 y))
        (gmt/matrix 1 0 0 1 x y))
      (let [hw (/ (d/nilv (:width selrect) 0) 2)
            hh (/ (d/nilv (:height selrect) 0) 2)
            a  (dm/get-prop tf :a)
            b  (dm/get-prop tf :b)
            c  (dm/get-prop tf :c)
            d  (dm/get-prop tf :d)
            ;; o = (x, y) + (I - T)·(w/2, h/2)
            ox (+ x (- hw (+ (* a hw) (* c hh))))
            oy (+ y (- hh (+ (* b hw) (* d hh))))]
        (gmt/matrix a b c d ox oy)))))

(defn get-frame-world-matrix
  "World matrix of the space whose shapes have `:frame-id` = `frame-id`,
  given board-space `objects`: the product of the spaces of the boards
  along the chain, outermost first. nil means the identity."
  ([objects frame-id]
   (get-frame-world-matrix objects frame-id nil))
  ([objects frame-id cache]
   (letfn [(world [frame-id depth]
             (if (or (nil? frame-id) (= frame-id uuid/zero) (> depth max-depth))
               nil
               (let [cached (if (some? cache) (get @cache frame-id ::none) ::none)]
                 (if (not= cached ::none)
                   cached
                   (let [frame  (get objects frame-id)
                         result (when (board? frame)
                                  (let [parent (dm/get-prop frame :frame-id)]
                                    (multiply (when-not (= parent frame-id)
                                                (world parent (inc depth)))
                                              (space-matrix frame))))]
                     (when (some? cache)
                       (vswap! cache assoc frame-id result))
                     result)))))]
     (world frame-id 0))))

(defn get-shape-world-matrix
  "World matrix of the space `shape` is stored in. A broken board that
  names itself as its frame is stored on the page."
  ([objects shape]
   (get-shape-world-matrix objects shape nil))
  ([objects shape cache]
   (let [frame-id (dm/get-prop shape :frame-id)]
     (when-not (= frame-id (dm/get-prop shape :id))
       (get-frame-world-matrix objects frame-id cache)))))

;; --- Labels

(defn- matrix-labels
  "Splits the linear part of `mtx` as `Rot(phi)·S(g)·P`, with `g` either
  no flip or a flip on x and `P` symmetric positive: `Rot(phi)·S(g)` is
  the orthogonal factor of its polar decomposition. Returns [phi
  flip-x]. The inverse of `mtx` splits with `Rot(-phi)`, or with the
  same factor when it flips, so a shape converted to a space and back
  keeps its labels, skew included. Without skew phi is the angle of the
  first column."
  [mtx]
  (let [a   (dm/get-prop mtx :a)
        b   (dm/get-prop mtx :b)
        c   (dm/get-prop mtx :c)
        d   (dm/get-prop mtx :d)
        det (- (* a d) (* b c))]
    (if (neg? det)
      ;; `mtx·diag(-1, 1)` has no flip and the same rotation
      [(mth/degrees (mth/atan2 (- (- b) c) (- d a))) true]
      [(mth/degrees (mth/atan2 (- b c) (+ a d))) false])))

(defn- normalize-angle
  [angle]
  (let [angle (mod angle 360)]
    (if (mth/close? angle 360 1e-9) 0 angle)))

(defn- transform-labels
  "Labels of `shape` after its transform is premultiplied by the linear
  part of `mtx`. With `T = Rot(rho)·S(f)` and `lin(mtx) = Rot(phi)·S(g)`,
  `lin(mtx)·T = Rot(phi + s·rho)·S(g xor f)`, where `s` is -1 when `g`
  flips."
  [shape mtx]
  (let [[phi flip?] (matrix-labels mtx)
        rotation    (d/nilv (:rotation shape) 0)
        rotation    (normalize-angle (if flip? (- phi rotation) (+ phi rotation)))]
    (cond-> (assoc shape :rotation rotation)
      flip?
      (assoc :flip-x (not (true? (:flip-x shape)))))))

;; --- Shape conversion

(defn- translate-rect
  [rect dx dy]
  (let [x (+ (dm/get-prop rect :x) dx)
        y (+ (dm/get-prop rect :y) dy)
        w (dm/get-prop rect :width)
        h (dm/get-prop rect :height)]
    (grc/pos->Rect x y w h x y (+ x w) (+ y h))))

(defn- centered-rect
  "Rect of `w` x `h` centered on (cx, cy). Unlike `grc/make-rect` it
  keeps collapsed sizes as they are."
  [cx cy w h]
  (let [x (- cx (/ w 2))
        y (- cy (/ h 2))]
    (grc/pos->Rect x y w h x y (+ x w) (+ y h))))

(defn- shift-position-data
  [position-data dx dy]
  (if (sequential? position-data)
    (mapv (fn [entry]
            (let [x (get entry :x)
                  y (get entry :y)]
              (cond-> entry
                (some? x) (assoc :x (d/safe+ x dx))
                (some? y) (assoc :y (d/safe+ y dy)))))
          position-data)
    position-data))

(defn- shift-viewbox
  [viewbox dx dy]
  (if (map? viewbox)
    (-> viewbox
        (d/update-when :x d/safe+ dx)
        (d/update-when :y d/safe+ dy))
    viewbox))

(defn- path-like?
  [shape]
  (let [type (dm/get-prop shape :type)]
    (or (= :path type) (= :bool type))))

(defn- valid-geometry?
  [shape]
  (let [selrect (dm/get-prop shape :selrect)]
    (and (some? selrect)
         (d/num? (dm/get-prop selrect :x)
                 (dm/get-prop selrect :y)
                 (dm/get-prop selrect :width)
                 (dm/get-prop selrect :height)))))

(defn- map-points
  "`f` applied to each of `points`. Shapes have four points, which a
  vector literal builds faster than `mapv`."
  [f points]
  (if (and (vector? points) (== 4 (count points)))
    #?(:cljs (let [^not-native points points]
               [(f (-nth points 0)) (f (-nth points 1)) (f (-nth points 2)) (f (-nth points 3))])
       :clj [(f (nth points 0)) (f (nth points 1)) (f (nth points 2)) (f (nth points 3))])
    (mapv f points)))

(defn- translate-point
  [point dx dy]
  (gpt/point (+ (dm/get-prop point :x) dx) (+ (dm/get-prop point :y) dy)))

(defn- translate-shape
  [shape dx dy]
  (let [x             (dm/get-prop shape :x)
        y             (dm/get-prop shape :y)
        points        (dm/get-prop shape :points)
        position-data (get shape :position-data)
        svg-viewbox   (get shape :svg-viewbox)
        content       (when (path-like? shape) (get shape :content))]
    (cond-> (assoc shape :selrect (translate-rect (dm/get-prop shape :selrect) dx dy))
      (some? x)
      (assoc :x (d/safe+ x dx))

      (some? y)
      (assoc :y (d/safe+ y dy))

      (sequential? points)
      (assoc :points (map-points #(translate-point % dx dy) points))

      (some? position-data)
      (assoc :position-data (shift-position-data position-data dx dy))

      (some? svg-viewbox)
      (assoc :svg-viewbox (shift-viewbox svg-viewbox dx dy))

      (some? content)
      (assoc :content (path/move-content content (gpt/point dx dy))))))

(defn- affine-shape
  [shape mtx]
  (let [selrect (:selrect shape)
        w       (:width selrect)
        h       (:height selrect)
        cx      (+ (:x selrect) (/ w 2))
        cy      (+ (:y selrect) (/ h 2))
        cx'     (map-x mtx cx cy)
        cy'     (map-y mtx cx cy)
        dx      (- cx' cx)
        dy      (- cy' cy)
        selrect (centered-rect cx' cy' w h)
        lin     (linear mtx)
        tf      (multiply lin (:transform shape))
        tf-inv  (or (some-> tf gmt/inverse)
                    (:transform-inverse shape))]
    (cond-> shape
      (some? (:x shape))
      (assoc :x (:x selrect))

      (some? (:y shape))
      (assoc :y (:y selrect))

      :always
      (assoc :selrect selrect
             :transform tf
             :transform-inverse tf-inv)

      (sequential? (:points shape))
      (update :points (fn [points] (map-points #(transform-point % mtx) points)))

      :always
      (transform-labels mtx)

      (some? (:position-data shape))
      (update :position-data shift-position-data dx dy)

      (some? (:svg-viewbox shape))
      (update :svg-viewbox shift-viewbox dx dy)

      (and (path-like? shape) (some? (:content shape)))
      (update :content path/transform-content mtx))))

(defn transform-geometry
  "Maps the geometry of `shape` with the affine `mtx`: its box, points,
  transform, labels and content. Sizes and every other attr stay as
  they are. Returns `shape` itself when `mtx` is the identity, and
  leaves shapes with invalid geometry unchanged."
  [shape mtx]
  (cond
    (or (nil? shape) (identity-matrix? mtx))
    shape

    (not (valid-geometry? shape))
    shape

    (translation-only? mtx)
    (translate-shape shape (dm/get-prop mtx :e) (dm/get-prop mtx :f))

    :else
    (affine-shape shape mtx)))

(defn transform-box
  "`shape` with its box, `:selrect` and `:points`, mapped with `mtx` as
  `transform-geometry` maps them, when `mtx` is a translation, and the
  rest kept as it is. Otherwise its whole geometry is mapped. Cheaper
  than `transform-geometry` for readers of the box and the labels
  alone, such as snapping."
  [shape mtx]
  (cond
    (or (nil? shape) (identity-matrix? mtx))
    shape

    (not (valid-geometry? shape))
    shape

    (translation-only? mtx)
    (let [dx     (dm/get-prop mtx :e)
          dy     (dm/get-prop mtx :f)
          points (dm/get-prop shape :points)]
      (cond-> (assoc shape :selrect (translate-rect (dm/get-prop shape :selrect) dx dy))
        (sequential? points)
        (assoc :points (map-points #(translate-point % dx dy) points))))

    :else
    (affine-shape shape mtx)))

(defn transform-rect
  "`rect` mapped with `mtx`: moved when `mtx` is a translation, and
  otherwise the box of its mapped corners."
  [rect mtx]
  (cond
    (identity-matrix? mtx)
    rect

    (translation-only? mtx)
    (translate-rect rect (dm/get-prop mtx :e) (dm/get-prop mtx :f))

    :else
    (grc/points->rect (map-points #(transform-point % mtx) (grc/rect->points rect)))))

;; --- Page geometry of board-space shapes

(defn shape->page
  "`shape`, stored in board space, with its geometry in page space.
  `objects` must be board-space objects holding the shape's frame
  chain."
  ([objects shape]
   (transform-geometry shape (get-shape-world-matrix objects shape)))
  ([objects shape cache]
   (transform-geometry shape (get-shape-world-matrix objects shape cache))))

(defn shape->board
  "`shape`, with its geometry in page space, converted to the space of
  board `frame-id` in board-space `objects`."
  [objects frame-id shape]
  (transform-geometry shape (inverse (get-frame-world-matrix objects frame-id))))

(defn page-matrix->board
  "Conjugates the page-space transform `mtx` of a shape stored in the
  space whose world matrix is `world`: the same motion expressed in
  board space, `world⁻¹ · mtx · world`."
  [world mtx]
  (if (nil? world)
    mtx
    (multiply (inverse world) (multiply mtx world))))

(defn space-members
  "Ids that share the space of `id` and move with it when it moves on
  its own: `id`, and when it is not a board, its descendants down to and
  including the nested boards, but not their contents."
  [objects id]
  (let [shape (get objects id)]
    (if (or (nil? shape) (board? shape))
      [id]
      (loop [pending (vec (:shapes shape))
             result  (transient [id])]
        (if-let [child-id (peek pending)]
          (let [pending (pop pending)
                child   (get objects child-id)]
            (cond
              (nil? child)
              (recur pending result)

              (board? child)
              (recur pending (conj! result child-id))

              :else
              (recur (into pending (:shapes child)) (conj! result child-id))))
          (persistent! result))))))
