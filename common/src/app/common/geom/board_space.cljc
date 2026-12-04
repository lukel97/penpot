;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS SUBSIDIARY SL

(ns app.common.geom.board-space
  "Board-space shape geometry.

  In board space every shape keeps its geometry (`:x`, `:y`,
  `:selrect`, `:points`, `:transform`, `:transform-inverse`,
  `:rotation`, `:flip-x`, `:flip-y`, path and bool `:content` and text
  `:position-data`) in the space of its nearest board, the shape named
  by `:frame-id`. A board is stored in the space of its own parent
  board. Shapes on the page root, or whose `:frame-id` is missing or
  names something that is not a board, live in page space.

  `:svg-viewbox` is stored as it is in page space: no transform moves
  it there. A shape keeps the user space of the SVG it came from, and a
  group's box moves only when its contents move inside it
  (`update-group-selrect`), never when the group or its board moves.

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
        x       (d/nilv (dm/get-prop selrect :x) 0)
        y       (d/nilv (dm/get-prop selrect :y) 0)
        tf      (dm/get-prop board :transform)]
    (if (or (nil? tf) (translation-only? tf))
      ;; Exactly (x, y) for unrotated boards: no float noise from (I - T).
      (when-not (and (== 0 x) (== 0 y))
        (gmt/matrix 1 0 0 1 x y))
      (let [hw (/ (d/nilv (dm/get-prop selrect :width) 0) 2)
            hh (/ (d/nilv (dm/get-prop selrect :height) 0) 2)
            a  (dm/get-prop tf :a)
            b  (dm/get-prop tf :b)
            c  (dm/get-prop tf :c)
            d  (dm/get-prop tf :d)
            ;; o = (x, y) + (I - T)·(w/2, h/2)
            ox (+ x (- hw (+ (* a hw) (* c hh))))
            oy (+ y (- hh (+ (* b hw) (* d hh))))]
        (gmt/matrix a b c d ox oy)))))

(declare transform-geometry)

(defn- near-identity?
  "True when `mtx` moves a point by less than the rounding of composing
  board matrices."
  [mtx]
  (or (nil? mtx)
      (and (mth/close? 1 (dm/get-prop mtx :a) 1e-9)
           (mth/close? 0 (dm/get-prop mtx :b) 1e-9)
           (mth/close? 0 (dm/get-prop mtx :c) 1e-9)
           (mth/close? 1 (dm/get-prop mtx :d) 1e-9)
           (mth/close? 0 (dm/get-prop mtx :e) 1e-6)
           (mth/close? 0 (dm/get-prop mtx :f) 1e-6))))

(defn space-rebase
  "Matrix that keeps the shapes stored in the space of `board` where
  they are on the page when the board becomes `board'` in the same
  parent space: `S'⁻¹ · S`, with `S` and `S'` the spaces of `board` and
  `board'`. nil when both have the same space.

  With `rebase`, the matrix of this kind that the parent space takes,
  `board'` takes it too: `S''⁻¹ · rebase · S`, with `S''` the space of
  `board'` mapped with `rebase` (`transform-geometry`). `S''` is not
  `rebase · S'` when the box of `board'` sits off the centre of its
  points, as the box of a board with no width does. nil when it moves
  nothing."
  ([board board']
   (let [space  (space-matrix board)
         space' (space-matrix board')]
     (when-not (= space space')
       (multiply (inverse space') space))))
  ([board board' rebase]
   (if (nil? rebase)
     (space-rebase board board')
     (let [mtx (multiply (inverse (space-matrix (transform-geometry board' rebase)))
                         (multiply rebase (space-matrix board)))]
       (when-not (near-identity? mtx)
         mtx)))))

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

(defn- plain-group?
  "True for a group that masks nothing. Page space clears its flips each
  time it regenerates it from its contents, whatever turns them, so its
  flips are the same in every space."
  [shape]
  (and (= :group (:type shape))
       (not (:masked-group shape))))

(defn- transform-labels
  "Labels of `shape` after its transform is premultiplied by the linear
  part of `mtx`. With `T = Rot(rho)·S(f)` and `lin(mtx) = Rot(phi)·S(g)`,
  `lin(mtx)·T = Rot(phi + s·rho)·S(g xor f)`, where `s` is -1 when `g`
  flips. A plain group keeps its flips (see `plain-group?`)."
  [shape mtx]
  (let [[phi flip?] (matrix-labels mtx)
        rotation    (d/nilv (:rotation shape) 0)
        rotation    (normalize-angle (if flip? (- phi rotation) (+ phi rotation)))]
    (cond-> (assoc shape :rotation rotation)
      (and flip? (not (plain-group? shape)))
      (assoc :flip-x (not (true? (:flip-x shape)))))))

(defn- same-angle?
  ([a b]
   (same-angle? a b 1e-6))
  ([a b tolerance]
   (let [delta (mod (- a b) 360)]
     (or (< delta tolerance) (> delta (- 360 tolerance))))))

(defn with-page-labels
  "`shape`, stored in the space whose world matrix is `world`, with the
  labels (`:rotation`, `:flip-x` and `:flip-y`) of `page-shape`, the
  same shape in page space, brought to that space. A gesture computes
  labels in the space it works in: a flip negates the rotation label
  there and a rotation adds to it, so in a rotated or flipped board the
  labels of the stored geometry differ from the ones page space gives.
  Returns `shape` itself when it already has those labels."
  [shape page-shape world]
  (let [labels   (if (identity-matrix? world)
                   page-shape
                   (transform-labels page-shape (inverse world)))
        rotation (d/nilv (:rotation labels) 0)
        flip-x   (true? (:flip-x labels))
        flip-y   (true? (:flip-y labels))]
    (cond-> shape
      (not (same-angle? (d/nilv (:rotation shape) 0) rotation))
      (assoc :rotation rotation)

      (not= (true? (:flip-x shape)) flip-x)
      (assoc :flip-x flip-x)

      (not= (true? (:flip-y shape)) flip-y)
      (assoc :flip-y flip-y))))

(def ^:private follower-label-tolerance
  "Degrees within which the page view of a shape that follows its board
  turns it as page space does: a tenth of a thousandth of a degree, far
  above the few millionths of a degree by which render-wasm's float32
  transforms turn a board."
  1e-4)

(defn- same-labels?
  "True when `a` and `b` have the same flips and rotation, within
  `follower-label-tolerance`."
  [a b]
  (and (= (true? (:flip-x a)) (true? (:flip-x b)))
       (= (true? (:flip-y a)) (true? (:flip-y b)))
       (same-angle? (d/nilv (:rotation a) 0)
                    (d/nilv (:rotation b) 0)
                    follower-label-tolerance)))

(defn with-follower-page-labels
  "`shape`, stored in the space whose world matrix is `world`, with the
  labels of `page-shape`, the same shape as page space has it after a
  gesture that moved that space on the page and left the shape in it,
  when its page view would label it otherwise.

  Page space labels each shape a gesture moves by the sides it turns
  over (`gsh/apply-transform-labels`): it toggles the flip of each such
  side, and negates the rotation when one side turns over. The page
  view labels the stored shape with the matrix of its space, which it
  splits as a turn and a flip on x (see `with-page-labels`). So they
  part after a flip on y for every shape, after a flip on x for a shape
  whose y side it turns over, after a mirror across a turned axis, and
  after a turn past a quarter turn, which turns both sides of every
  shape over.

  Both forms must hold the same labels, not just labels that turn the
  shape the same way, since page space reads the flips again later: it
  builds the points of a path or a bool from them when it edits or
  rebuilds one, picks the corner of a radius by them, and clears those
  of a plain group (see `plain-group?`) each time it regenerates it.
  Returns `shape` itself when its labels are those of `page-shape`,
  within the float noise of render-wasm, so a gesture that does not
  part them writes nothing."
  [shape page-shape world]
  (let [labeled (with-page-labels shape page-shape world)]
    (if (same-labels? shape labeled)
      shape
      labeled)))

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

      (some? content)
      (assoc :content (path/move-content content (gpt/point dx dy))))))

(def ^:private box-offset-tolerance
  "A box farther than this from the centre of the points of its shape
  sits off it for real, as the box of a shape with no width does.
  Closer, the offset is the rounding of the geometry alone."
  1e-6)

(defn- mapped-box-centre
  "The centre of the box `selrect` of a shape with `points` after the
  affine `mtx` that is not a translation. Page space centres the box on
  the points each time it transforms a shape, but a side shorter than
  0.01 grows to 0.01 from the corner (`grc/make-rect`), so the box of a
  shape with no width sits off the centre by up to 0.005, along the
  page axes, whatever turns the shape: such a box keeps its offset from
  the centre of the points, which moves with them. Any other box goes
  to the map of its own centre, so its page view stays bit for bit the
  one it was before boards with no width needed this."
  [selrect points mtx]
  (let [w     (dm/get-prop selrect :width)
        h     (dm/get-prop selrect :height)
        cx    (+ (dm/get-prop selrect :x) (/ w 2))
        cy    (+ (dm/get-prop selrect :y) (/ h 2))
        four? (and (vector? points) (== 4 (count points)))
        ;; The centre of the points: the middle of a diagonal, which an
        ;; affine map keeps
        px    (if four?
                (/ (+ (dm/get-prop (nth points 0) :x) (dm/get-prop (nth points 2) :x)) 2)
                cx)
        py    (if four?
                (/ (+ (dm/get-prop (nth points 0) :y) (dm/get-prop (nth points 2) :y)) 2)
                cy)]
    (if (or (> (mth/abs (- cx px)) box-offset-tolerance)
            (> (mth/abs (- cy py)) box-offset-tolerance))
      (gpt/point (+ (map-x mtx px py) (- cx px))
                 (+ (map-y mtx px py) (- cy py)))
      (gpt/point (map-x mtx cx cy)
                 (map-y mtx cx cy)))))

(defn- affine-shape
  "`transform-geometry` of `shape` for a `mtx` that is not a
  translation. The box keeps its size, centred where
  `mapped-box-centre` puts it."
  [shape mtx]
  (let [selrect (:selrect shape)
        w       (:width selrect)
        h       (:height selrect)
        cx      (+ (:x selrect) (/ w 2))
        cy      (+ (:y selrect) (/ h 2))
        centre  (mapped-box-centre selrect (:points shape) mtx)
        cx'     (dm/get-prop centre :x)
        cy'     (dm/get-prop centre :y)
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
  `transform-geometry` maps them. When `mtx` turns, flips or scales,
  `:x` and `:y` follow the box too; a translation leaves them as stored.
  Transforms, labels and content stay as stored, so this is cheaper
  than `transform-geometry` for readers of the box alone, such as
  snapping."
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
    (let [selrect (dm/get-prop shape :selrect)
          points  (dm/get-prop shape :points)
          centre  (mapped-box-centre selrect points mtx)
          selrect (centered-rect (dm/get-prop centre :x) (dm/get-prop centre :y)
                                 (dm/get-prop selrect :width) (dm/get-prop selrect :height))]
      (cond-> (assoc shape :selrect selrect)
        (some? (dm/get-prop shape :x))
        (assoc :x (dm/get-prop selrect :x))

        (some? (dm/get-prop shape :y))
        (assoc :y (dm/get-prop selrect :y))

        (sequential? points)
        (assoc :points (map-points #(transform-point % mtx) points))))))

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

(defn page-points
  "The `:points` of the page view of `shape` (see `shape->page`), stored
  in the space whose world matrix is `world`."
  [shape world]
  (let [points (dm/get-prop shape :points)]
    (cond
      (or (identity-matrix? world)
          (not (sequential? points))
          (not (valid-geometry? shape)))
      points

      (translation-only? world)
      (let [dx (dm/get-prop world :e)
            dy (dm/get-prop world :f)]
        (map-points #(translate-point % dx dy) points))

      :else
      (map-points #(transform-point % world) points))))

(defn page-label-shape
  "`shape`, stored in the space whose world matrix is `world`, with the
  `:points` and labels of its page view (see `shape->page`) and every
  other attr as stored: what page space reads to label a shape it
  transforms (`gsh/apply-transform-labels`), for much less than the
  whole page view, as it maps no box, path content or text runs."
  [shape world]
  (cond
    (or (nil? shape) (identity-matrix? world) (not (valid-geometry? shape)))
    shape

    (translation-only? world)
    (cond-> shape
      (sequential? (:points shape))
      (assoc :points (page-points shape world)))

    :else
    (cond-> (transform-labels shape world)
      (sequential? (:points shape))
      (assoc :points (page-points shape world)))))

(defn page-transform-shape
  "`shape`, stored in the space whose world matrix is `world`, with the
  `:points`, `:transform` and `:transform-inverse` of its page view
  (see `shape->page`) and every other attr as stored: what page space
  reads to give a shape it turns or flips its transform
  (`gsh/apply-transform-matrices`)."
  [shape world]
  (cond
    (or (nil? shape) (identity-matrix? world) (not (valid-geometry? shape)))
    shape

    (translation-only? world)
    (cond-> shape
      (sequential? (:points shape))
      (assoc :points (page-points shape world)))

    :else
    (let [tf (multiply (linear world) (:transform shape))]
      (cond-> (assoc shape
                     :transform tf
                     :transform-inverse (or (some-> tf gmt/inverse)
                                            (:transform-inverse shape)))
        (sequential? (:points shape))
        (assoc :points (page-points shape world))))))

(def ^:private transform-tolerance
  "Entries of the linear part of a transform closer than this are equal:
  render-wasm's float32 transforms part them by about a ten-millionth,
  a tenth of this."
  1e-6)

(def ^:private unit-tolerance
  "Page space takes a transform it derives this close to the identity
  as the identity (`gmt/unit?`)."
  mth/float-equal-precision)

(def ^:private min-side
  "Sides of a shape shorter than this, on the page, may give page space
  no transform to derive."
  1e-3)

(def ^:private min-determinant
  "A transform page space derives with a smaller determinant may have no
  valid inverse, and page space then keeps the one it had."
  1e-9)

(defn- close-to?
  [a b]
  (<= (mth/abs (- a b)) transform-tolerance))

(defn page-transform-derived?
  "True when the page view of `shape`, stored in the space whose world
  matrix is `world`, has the transform page space derives from its
  points (see `gsh/apply-transform-matrices`), within tolerance. Page
  space derives it again each time a gesture turns or flips the shape,
  and the page view of a shape that follows its board keeps the stored
  one: they part when the points do not follow the transform, as those
  page space builds for a path or a bool from its flips do
  (`path/update-geometry`), and those of a masked group, which are its
  mask's. False also when the points may give page space no transform,
  as it then keeps the one the shape had. A few products, with nothing
  allocated, for a scan of every shape that follows a board."
  [shape world]
  (let [points (dm/get-prop shape :points)]
    (if-not (and (vector? points) (== 4 (count points)))
      true
      (let [p0  (nth points 0)
            p1  (nth points 1)
            p3  (nth points 3)
            wa  (if (nil? world) 1 (dm/get-prop world :a))
            wb  (if (nil? world) 0 (dm/get-prop world :b))
            wc  (if (nil? world) 0 (dm/get-prop world :c))
            wd  (if (nil? world) 1 (dm/get-prop world :d))
            sx  (- (dm/get-prop p1 :x) (dm/get-prop p0 :x))
            sy  (- (dm/get-prop p1 :y) (dm/get-prop p0 :y))
            tx  (- (dm/get-prop p3 :x) (dm/get-prop p0 :x))
            ty  (- (dm/get-prop p3 :y) (dm/get-prop p0 :y))
            ;; The sides of the shape on the page
            ux  (+ (* wa sx) (* wc sy))
            uy  (+ (* wb sx) (* wd sy))
            vx  (+ (* wa tx) (* wc ty))
            vy  (+ (* wb tx) (* wd ty))
            w   (mth/sqrt (+ (* ux ux) (* uy uy)))
            h   (mth/sqrt (+ (* vx vx) (* vy vy)))]
        (if-not (and (> w min-side) (> h min-side))
          false
          (let [;; The linear part page space derives: the sides, made
                ;; unit long
                da   (/ ux w)
                db   (/ uy w)
                dc   (/ vx h)
                dd   (/ vy h)
                tf   (:transform shape)
                ta   (if (nil? tf) 1 (dm/get-prop tf :a))
                tb   (if (nil? tf) 0 (dm/get-prop tf :b))
                tc   (if (nil? tf) 0 (dm/get-prop tf :c))
                td   (if (nil? tf) 1 (dm/get-prop tf :d))
                ;; The linear part of the page view's transform
                va   (+ (* wa ta) (* wc tb))
                vb   (+ (* wb ta) (* wd tb))
                vc   (+ (* wa tc) (* wc td))
                vd   (+ (* wb tc) (* wd td))
                unit (max (mth/abs (- da 1)) (mth/abs db) (mth/abs dc) (mth/abs (- dd 1)))]
            (cond
              ;; Page space takes it as the identity
              (< unit (- unit-tolerance transform-tolerance))
              (and (close-to? va 1) (close-to? vb 0) (close-to? vc 0) (close-to? vd 1))

              ;; On the edge of that, or too close to collapse
              (or (<= unit (+ unit-tolerance transform-tolerance))
                  (< (mth/abs (- (* da dd) (* db dc))) min-determinant))
              false

              :else
              (and (close-to? va da) (close-to? vb db) (close-to? vc dc) (close-to? vd dd)))))))))

(defn with-page-transform
  "`shape`, stored in the space whose world matrix is `world`, with the
  `:transform` and `:transform-inverse` of `page-shape`, the same shape
  in page space, brought to that space. Returns `shape` itself when its
  transform is already that one, within tolerance."
  [shape page-shape world]
  (let [page-tf  (:transform page-shape)
        page-inv (:transform-inverse page-shape)
        [tf inv] (if (translation-only? world)
                   [page-tf page-inv]
                   (let [tf (multiply (linear (inverse world)) page-tf)]
                     [tf (or (some-> tf gmt/inverse)
                             (multiply page-inv (linear world)))]))
        current  (or (:transform shape) gmt/base)
        tf'      (or tf gmt/base)]
    (if (and (close-to? (dm/get-prop current :a) (dm/get-prop tf' :a))
             (close-to? (dm/get-prop current :b) (dm/get-prop tf' :b))
             (close-to? (dm/get-prop current :c) (dm/get-prop tf' :c))
             (close-to? (dm/get-prop current :d) (dm/get-prop tf' :d)))
      shape
      (assoc shape
             :transform tf
             :transform-inverse inv))))

(def ^:private box-tolerance
  "Sides closer than this fraction of their length have the same length:
  float32 noise alone skews a world matrix by some hundred-millionths,
  while a board resized along axes that are not its own skews it by a
  few hundredths or more. A world matrix that skews less than this
  keeps lengths."
  1e-6)

(def ^:private short-side
  "Page space grows a side shorter than this to it (see `grc/make-rect`)."
  0.01)

(defn- skews?
  "True when the linear part of `mtx` changes some length by more than
  `box-tolerance`: its columns are not unit long or not at a right
  angle. nil means the identity."
  [mtx]
  (and (some? mtx)
       (let [a (dm/get-prop mtx :a)
             b (dm/get-prop mtx :b)
             c (dm/get-prop mtx :c)
             d (dm/get-prop mtx :d)]
         (or (> (mth/abs (- (+ (* a a) (* b b)) 1)) box-tolerance)
             (> (mth/abs (- (+ (* c c) (* d d)) 1)) box-tolerance)
             (> (mth/abs (+ (* a c) (* b d))) box-tolerance)))))

(defn with-page-box
  "`shape`, stored in the space whose world matrix is `world`, with the
  box page space gives it each time a gesture turns, flips or resizes
  it, as its page view keeps the stored box (see `transform-geometry`).
  Page space sizes the box by the lengths of the first and last sides
  of the shape on the page and centres it on the points, then grows a
  side shorter than 0.01 to 0.01 from the corner (see
  `gsh/calculate-selrect`). A transform in the board sizes it by the
  lengths there. When `world` skews, as the space of a board resized
  along axes that are not its own does, a length in the board is not
  the same length on the page, and the two part, short sides most of
  all: one of them grows in one space alone. A path or a bool takes
  the box alone, as page space leaves its `:x`, `:y`, `:width` and
  `:height`. Returns `shape` itself when `world` does not skew, or when
  its box is that one within a millionth of its size."
  [shape world]
  (let [points (dm/get-prop shape :points)]
    (if-not (and (skews? world) (vector? points) (== 4 (count points)) (valid-geometry? shape))
      shape
      (let [p0        (nth points 0)
            p1        (nth points 1)
            p2        (nth points 2)
            p3        (nth points 3)
            wa        (dm/get-prop world :a)
            wb        (dm/get-prop world :b)
            wc        (dm/get-prop world :c)
            wd        (dm/get-prop world :d)
            sx        (- (dm/get-prop p1 :x) (dm/get-prop p0 :x))
            sy        (- (dm/get-prop p1 :y) (dm/get-prop p0 :y))
            tx        (- (dm/get-prop p3 :x) (dm/get-prop p0 :x))
            ty        (- (dm/get-prop p3 :y) (dm/get-prop p0 :y))
            ;; The sides of the shape on the page
            pw        (mth/hypot (+ (* wa sx) (* wc sy)) (+ (* wb sx) (* wd sy)))
            ph        (mth/hypot (+ (* wa tx) (* wc ty)) (+ (* wb tx) (* wd ty)))
            ;; Centred on the points, the middle of a diagonal, with a
            ;; short side grown from the corner: the page view keeps
            ;; the offset this leaves between the box and the points
            x         (- (/ (+ (dm/get-prop p0 :x) (dm/get-prop p2 :x)) 2) (/ pw 2))
            y         (- (/ (+ (dm/get-prop p0 :y) (dm/get-prop p2 :y)) 2) (/ ph 2))
            w         (mth/max pw short-side)
            h         (mth/max ph short-side)
            selrect   (dm/get-prop shape :selrect)
            tolerance (* box-tolerance (max 1 w h))]
        (if (and (<= (mth/abs (- x (dm/get-prop selrect :x))) tolerance)
                 (<= (mth/abs (- y (dm/get-prop selrect :y))) tolerance)
                 (<= (mth/abs (- w (dm/get-prop selrect :width))) tolerance)
                 (<= (mth/abs (- h (dm/get-prop selrect :height))) tolerance))
          shape
          (let [selrect (grc/pos->Rect x y w h x y (+ x w) (+ y h))]
            (if (path-like? shape)
              (assoc shape :selrect selrect)
              (assoc shape
                     :selrect selrect
                     :x x
                     :y y
                     :width w
                     :height h))))))))

(defn rebase-shape
  "`shape`, stored in the space of a board whose world matrix is `world`,
  moved with `rebase` (see `space-rebase`) to the space the board takes,
  with the labels of its page view kept. `transform-geometry` maps the
  labels with `rebase` alone: when both `rebase` and the world matrix
  of the new space skew, the turn of their product is not the sum of
  their turns (see `matrix-labels`), and the page view would label the
  shape another way. A `rebase` that only moves keeps the labels."
  [shape rebase world]
  (let [moved (transform-geometry shape rebase)]
    (if (or (identical? moved shape) (nil? world) (translation-only? rebase))
      moved
      (with-page-labels moved (transform-labels shape world) (multiply world (inverse rebase))))))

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
