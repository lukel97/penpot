;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS SUBSIDIARY SL

(ns common-tests.geom-shapes-test
  (:require
   [app.common.geom.matrix :as gmt]
   [app.common.geom.point :as gpt]
   [app.common.geom.rect :as grc]
   [app.common.geom.shapes :as gsh]
   [app.common.geom.shapes.intersect :as gsin]
   [app.common.geom.shapes.transforms :as gsht]
   [app.common.math :as mth :refer [close?]]
   [app.common.types.modifiers :as ctm]
   [app.common.types.path :as path]
   [app.common.types.shape :as cts]
   [clojure.test :as t]))

(def default-path
  [{:command :move-to :params {:x 0 :y 0}}
   {:command :line-to :params {:x 20 :y 20}}
   {:command :line-to :params {:x 30 :y 30}}
   {:command :curve-to :params {:x 40 :y 40 :c1x 35 :c1y 35 :c2x 45 :c2y 45}}
   {:command :close-path}])

(defn create-test-shape
  ([type] (create-test-shape type {}))
  ([type params]
   (if (= type :path)
     (cts/setup-shape
      (into {:type :path
             :content (path/content (:content params default-path))}
            params))
     (cts/setup-shape
      (into {:type type
             :width 20
             :height 20}
            params)))))

(t/deftest transform-shapes
  (t/testing "Shape without modifiers should stay the same"
    (t/are [type]
           (let [shape-before (create-test-shape type)
                 shape-after  (gsh/transform-shape shape-before)]
             (= shape-before shape-after))

      :rect :path))

  (t/testing "Transform shape with translation modifiers"
    (doseq [type [:rect :path]]
      (let [modifiers    (ctm/move-modifiers (gpt/point 10 -10))
            shape-before (create-test-shape type {:modifiers modifiers})
            shape-after  (gsh/transform-shape shape-before)]

        (t/is (not= shape-before shape-after))

        (t/is (close? (get-in shape-before [:selrect :x])
                      (- 10 (get-in shape-after  [:selrect :x]))))

        (t/is (close? (get-in shape-before [:selrect :y])
                      (+ 10 (get-in shape-after  [:selrect :y]))))

        (t/is (close? (get-in shape-before [:selrect :width])
                      (get-in shape-after  [:selrect :width])))

        (t/is (close? (get-in shape-before [:selrect :height])
                      (get-in shape-after  [:selrect :height]))))))

  (t/testing "Transform with empty translation"
    (t/are [type]
           (let [modifiers {:displacement (gmt/matrix)}
                 shape-before (create-test-shape type {:modifiers modifiers})
                 shape-after  (gsh/transform-shape shape-before)]
             (t/are [prop]
                    (t/is (close? (get-in shape-before [:selrect prop])
                                  (get-in shape-after [:selrect prop])))
               :x :y :width :height :x1 :y1 :x2 :y2))
      :rect :path))

  (t/testing "Transform shape with resize modifiers"
    (t/are [type]
           (let [modifiers (ctm/resize-modifiers (gpt/point 2 2) (gpt/point 0 0))
                 shape-before (create-test-shape type {:modifiers modifiers})
                 shape-after  (gsh/transform-shape shape-before)]
             (t/is (not= shape-before shape-after))

             (t/is (close? (get-in shape-before [:selrect :x])
                           (get-in shape-after  [:selrect :x])))

             (t/is (close? (get-in shape-before [:selrect :y])
                           (get-in shape-after  [:selrect :y])))

             (t/is (close? (* 2 (get-in shape-before [:selrect :width]))
                           (get-in shape-after  [:selrect :width])))

             (t/is (close? (* 2 (get-in shape-before [:selrect :height]))
                           (get-in shape-after  [:selrect :height]))))
      :rect :path))

  (t/testing "Transform with empty resize"
    (t/are [type]
           (let [modifiers (ctm/resize-modifiers (gpt/point 1 1) (gpt/point 0 0))
                 shape-before (create-test-shape type {:modifiers modifiers})
                 shape-after  (gsh/transform-shape shape-before)]
             (t/are [prop]
                    (t/is (close? (get-in shape-before [:selrect prop])
                                  (get-in shape-after [:selrect prop])))
               :x :y :width :height :x1 :y1 :x2 :y2))
      :rect :path))

  (t/testing "Transform with resize=0"
    (let [modifiers    (ctm/resize-modifiers (gpt/point 0 0) (gpt/point 0 0))
          shape-before (create-test-shape :rect {:modifiers modifiers})
          shape-after  (gsh/transform-shape shape-before)]
      (t/is (close? 0.01 (get-in shape-after  [:selrect :width])))
      (t/is (close? 0.01 (get-in shape-after  [:selrect :height])))))

  (t/testing "Transform shape with rotation modifiers"
    (t/are [type]
           (let [shape-before (create-test-shape type)
                 modifiers (ctm/rotation-modifiers shape-before (gsh/shape->center shape-before) 30)
                 shape-before (assoc shape-before :modifiers modifiers)
                 shape-after  (gsh/transform-shape shape-before)]

             (t/is (close? (get-in shape-before [:selrect :x])
                           (get-in shape-after  [:selrect :x])))

             (t/is (close? (get-in shape-before [:selrect :y])
                           (get-in shape-after  [:selrect :y])))

             (t/is (= (count (:points shape-before)) (count (:points shape-after))))

             (for [idx (range 0 (count (:point shape-before)))]
               (do (t/is (not (close? (get-in shape-before [:points idx :x])
                                      (get-in shape-after [:points idx :x]))))
                   (t/is (not (close? (get-in shape-before [:points idx :y])
                                      (get-in shape-after [:points idx :y])))))))
      :rect :path))

  (t/testing "Transform shape with rotation = 0 should leave equal selrect"
    (t/are [type]
           (let [shape-before (create-test-shape type)
                 modifiers (ctm/rotation-modifiers shape-before (gsh/shape->center shape-before) 0)
                 shape-after  (gsh/transform-shape (assoc shape-before :modifiers modifiers))]
             (t/are [prop]
                    (t/is (close? (get-in shape-before [:selrect prop])
                                  (get-in shape-after [:selrect prop])))
               :x :y :width :height :x1 :y1 :x2 :y2))
      :rect :path))

  (t/testing "Transform shape with invalid selrect fails gracefully"
    (t/are [type selrect]
           (let [modifiers    (ctm/move-modifiers 0 0)
                 shape-before (create-test-shape type {:selrect selrect})
                 shape-after  (gsh/transform-shape shape-before modifiers)]

             (t/is (grc/close-rect? (:selrect shape-before)
                                    (:selrect shape-after))))

      :rect (grc/make-rect 0 0 ##Inf ##Inf)
      :path (grc/make-rect 0 0 ##Inf ##Inf))))

(t/deftest points-to-selrect
  (let [points [(gpt/point 0.5 0.5)
                (gpt/point -1 -2)
                (gpt/point 20 65.2)
                (gpt/point 12 -10)]
        result (grc/points->rect points)
        expect {:x -1.0, :y -10.0, :width 21.0, :height 75.2}]

    (t/is (= (:x expect) (:x result)))
    (t/is (= (:y expect) (:y result)))
    (t/is (= (:width expect) (:width result)))
    (t/is (= (:height expect) (:height result)))))

(def g45 (mth/radians 45))

(t/deftest points-transform-matrix
  (t/testing "Transform matrix"
    (t/are [selrect points expected]
           (let [result (gsht/transform-points-matrix selrect points)]
             (t/is (gmt/close? expected result)))

      ;; No transformation
      (grc/make-rect 0 0 10 10)
      (-> (grc/make-rect 0 0 10 10)
          (grc/rect->points))
      (gmt/matrix)

      ;; Displacement
      (grc/make-rect 0 0 10 10)
      (-> (grc/make-rect 20 20 10 10)
          (grc/rect->points))
      (gmt/matrix 1 0 0 1 20 20)

      ;; Resize
      (grc/make-rect 0 0 10 10)
      (-> (grc/make-rect 0 0 20 40)
          (grc/rect->points))
      (gmt/matrix 2 0 0 4 0 0)

      ;; Displacement+Resize
      (grc/make-rect 0 0 10 10)
      (-> (grc/make-rect 10 10 20 40)
          (grc/rect->points))
      (gmt/matrix 2 0 0 4 10 10)

      ;; Rotation
      (grc/make-rect 0 0 10 10)
      (-> (grc/make-rect 0 0 10 10)
          (grc/rect->points)
          (gsh/transform-points (gmt/rotate-matrix 45)))
      (gmt/matrix (mth/cos g45) (mth/sin g45) (- (mth/sin g45)) (mth/cos g45) 0 0)

      ;; Rotation + Resize
      (grc/make-rect 0 0 10 10)
      (-> (grc/make-rect 0 0 20 40)
          (grc/rect->points)
          (gsh/transform-points (gmt/rotate-matrix 45)))
      (gmt/matrix (* (mth/cos g45) 2) (* (mth/sin g45) 2) (* (- (mth/sin g45)) 4) (* (mth/cos g45) 4) 0 0))))


(t/deftest shape-has-point-pred
  (let [{:keys [points] :as shape} (create-test-shape :rect {})
        point1 (first points)
        point2 (update point1 :x - 100)]
    (t/is (true? (gsin/fast-has-point? shape point1)))
    (t/is (true? (gsin/slow-has-point? shape point1)))
    (t/is (false? (gsin/fast-has-point? shape point2)))
    (t/is (false? (gsin/fast-has-point? shape point2)))))

;; ---- adjust-shape-flips (via apply-transform / transform-shape) ----

(t/deftest flip-x-only-toggles-flip-x-and-negates-rotation
  (t/testing "Flipping only X axis toggles flip-x and negates rotation"
    ;; Build a rect with a known rotation, then apply a scale(-1, 1)
    ;; from the left edge to simulate an X-axis flip.
    (let [shape  (create-test-shape :rect {:rotation 30})
          ;; Flip horizontally about x=0 (left edge of shape)
          origin (gpt/point (get-in shape [:selrect :x]) (get-in shape [:selrect :y]))
          mods   (ctm/resize-modifiers (gpt/point -1 1) origin)
          result (gsh/transform-shape shape mods)]
      ;; flip-x should have been toggled (from nil/false to true)
      (t/is (true? (:flip-x result)))
      ;; flip-y should NOT be set
      (t/is (not (true? (:flip-y result))))
      ;; rotation is negated then normalised into [0,360): -30 mod 360 = 330
      (t/is (mth/close? 330 (:rotation result))))))

(t/deftest flip-y-only-toggles-flip-y-and-negates-rotation
  (t/testing "Flipping only Y axis toggles flip-y and negates rotation"
    (let [shape  (create-test-shape :rect {:rotation 45})
          origin (gpt/point (get-in shape [:selrect :x]) (get-in shape [:selrect :y]))
          mods   (ctm/resize-modifiers (gpt/point 1 -1) origin)
          result (gsh/transform-shape shape mods)]
      (t/is (not (true? (:flip-x result))))
      (t/is (true? (:flip-y result)))
      ;; -45 mod 360 = 315
      (t/is (mth/close? 315 (:rotation result))))))

(t/deftest flip-both-axes-toggles-both-flags-but-preserves-rotation
  (t/testing "Flipping both axes toggles flip-x and flip-y, but does NOT negate rotation"
    ;; Two simultaneous axis flips = 180° rotation, so stored rotation is unchanged.
    (let [shape  (create-test-shape :rect {:rotation 30})
          origin (gpt/point (get-in shape [:selrect :x]) (get-in shape [:selrect :y]))
          mods   (ctm/resize-modifiers (gpt/point -1 -1) origin)
          result (gsh/transform-shape shape mods)]
      (t/is (true? (:flip-x result)))
      (t/is (true? (:flip-y result)))
      ;; rotation must not be negated when both axes are flipped
      (t/is (mth/close? 30 (:rotation result))))))

(defn- turned-rect
  "A rect turned 60 degrees about its centre, as a page-space turn
  leaves it."
  []
  (let [rect (create-test-shape :rect {:x 10 :y 20 :width 40 :height 20})]
    (gsh/transform-shape rect (ctm/rotation-modifiers rect (gsh/shape->center rect) 60))))

(defn- labels
  [shape]
  (select-keys shape [:rotation :flip-x :flip-y]))

(defn- check-transform-labels
  "Checks that `gsh/apply-transform-labels` gives `shape` the labels
  `gsh/apply-transform` gives it for `mtx`, and keeps its points."
  [shape mtx]
  (let [labeled (gsh/apply-transform-labels shape mtx)]
    (t/is (= (labels (gsh/apply-transform shape mtx)) (labels labeled)))
    (t/is (= (:points shape) (:points labeled)))))

(t/deftest transform-labels-of-a-flip-on-y-are-those-of-apply-transform
  ;; The flip turns the x side of the shape over: page space toggles
  ;; flip-x and negates the rotation
  (let [shape (turned-rect)
        mtx   (gmt/scale-matrix (gpt/point 1 -1) (gsh/shape->center shape))]
    (t/is (true? (:flip-x (gsh/apply-transform-labels shape mtx))))
    (check-transform-labels shape mtx)))

(t/deftest transform-labels-of-a-mirror-across-a-turned-axis-are-those-of-apply-transform
  (let [shape  (turned-rect)
        center (gsh/shape->center shape)
        mtx    (-> (gmt/rotate-matrix 30 center)
                   (gmt/multiply (gmt/scale-matrix (gpt/point 1 -1) center))
                   (gmt/multiply (gmt/rotate-matrix -30 center)))]
    (check-transform-labels shape mtx)))

(t/deftest transform-labels-of-a-turn-past-a-quarter-turn-are-those-of-apply-transform
  ;; Both sides turn over: both flips toggle and the rotation stays
  (let [shape   (turned-rect)
        mtx     (gmt/rotate-matrix 120 (gsh/shape->center shape))
        labeled (gsh/apply-transform-labels shape mtx)]
    (t/is (true? (:flip-x labeled)))
    (t/is (true? (:flip-y labeled)))
    (check-transform-labels shape mtx)))

(t/deftest transform-labels-of-a-move-are-those-of-apply-transform
  (let [shape (turned-rect)]
    (t/is (identical? shape (gsh/apply-transform-labels shape (gmt/translate-matrix (gpt/point 5 -3)))))
    (check-transform-labels shape (gmt/translate-matrix (gpt/point 5 -3)))))

(defn- flipped-path
  "A path flipped on x and edited: page space builds its points from its
  transform and its flips, so they come in another order than the
  transform has them."
  []
  (let [shape (create-test-shape :path {:content [{:command :move-to :params {:x 10 :y 20}}
                                                  {:command :line-to :params {:x 50 :y 30}}
                                                  {:command :line-to :params {:x 20 :y 45}}
                                                  {:command :close-path :params {}}]})]
    (-> (gsh/apply-transform shape (gmt/scale-matrix (gpt/point -1 1) (gsh/shape->center shape)))
        (path/update-geometry))))

(defn- check-transform-matrices
  "Checks that `gsh/apply-transform-matrices` gives `shape` the
  transform `gsh/apply-transform` gives it for `mtx`, and keeps the rest
  of it."
  [shape mtx]
  (let [result   (gsh/apply-transform-matrices shape mtx)
        expected (gsh/apply-transform shape mtx)]
    (t/is (= (:transform expected) (:transform result)))
    (t/is (= (:transform-inverse expected) (:transform-inverse result)))
    (t/is (= (dissoc shape :transform :transform-inverse)
             (dissoc result :transform :transform-inverse)))))

(t/deftest transform-matrices-of-a-turn-are-those-of-apply-transform
  (let [shape (turned-rect)]
    (check-transform-matrices shape (gmt/rotate-matrix 120 (gsh/shape->center shape)))))

(t/deftest transform-matrices-of-a-turn-come-from-the-points-of-the-shape
  ;; The transform of the flipped path flips, its points do not: page
  ;; space derives the new transform from the points alone
  (let [shape  (flipped-path)
        mtx    (gmt/rotate-matrix 30 (gsh/shape->center shape))
        result (gsh/apply-transform-matrices shape mtx)]
    (t/is (true? (:flip-x shape)))
    (t/is (gmt/close? (gmt/matrix -1 0 0 1 0 0) (:transform shape)))
    (t/is (gmt/close? (gmt/rotate-matrix 30) (:transform result)) (pr-str (:transform result)))
    (check-transform-matrices shape mtx)))

(t/deftest transform-matrices-of-a-move-keep-the-shape
  (let [shape (flipped-path)]
    (t/is (identical? shape (gsh/apply-transform-matrices shape (gmt/translate-matrix (gpt/point 5 -3)))))
    (t/is (identical? shape (gsh/apply-transform-matrices shape nil)))))

(t/deftest transform-matrices-of-a-squash-flat-keep-the-transform
  ;; The points of a flat shape give no transform, so the shape keeps
  ;; the one it had
  (let [shape (turned-rect)
        mtx   (gmt/scale-matrix (gpt/point 1 0) (gsh/shape->center shape))]
    (t/is (= (:transform shape) (:transform (gsh/apply-transform-matrices shape mtx))))
    (check-transform-matrices shape mtx)))

(t/deftest squashed-shape-far-from-origin-keeps-a-valid-transform
  ;; Regression for https://github.com/penpot/penpot/issues/13324.
  ;; Squashing a path almost flat far from the origin lost precision in
  ;; the transform, its inverse went beyond the safe range, and the backend
  ;; rejected the shape.
  (let [x      -34647600
        y      -46672500
        shape  (create-test-shape :path {:content [{:command :move-to :params {:x x :y y}}
                                                   {:command :line-to :params {:x (+ x 10) :y (+ y 10)}}]})
        squash (gmt/scale-matrix (gpt/point 1 0.000001) (gpt/point x y))
        result (gsh/apply-transform shape squash)
        mtx    (gmt/multiply (:transform result) (:transform-inverse result))]
    (t/is (gmt/valid-matrix? (:transform result)))
    (t/is (gmt/valid-matrix? (:transform-inverse result)))
    (t/is (gmt/close? (gmt/matrix) mtx))

    (t/testing "the rest of the geometry still follows the squash"
      (t/is (close? 0.01 (get-in result [:selrect :height])))
      (t/is (every? true? (map gpt/close?
                               (gsh/transform-points (:points shape) squash)
                               (:points result)))))))

