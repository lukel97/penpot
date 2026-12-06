;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS SUBSIDIARY SL

(ns common-tests.geom-board-space-test
  (:require
   [app.common.geom.board-space :as gbs]
   [app.common.geom.matrix :as gmt]
   [app.common.geom.point :as gpt]
   [app.common.geom.rect :as grc]
   [app.common.math :as mth]
   [app.common.types.path :as path]
   [app.common.types.shape :as cts]
   [app.common.uuid :as uuid]
   [clojure.test :as t]))

(def ^:private tolerance 1e-9)

(defn- close?
  [a b]
  (mth/close? a b tolerance))

(defn- point-close?
  [p x y]
  (and (close? (:x p) x) (close? (:y p) y)))

(defn- rotation-matrix
  [angle]
  (gmt/rotate-matrix angle))

(defn- make-board
  "A board with the given selrect, rotated about its center by `angle`."
  [id frame-id x y w h angle]
  (let [tf (rotation-matrix angle)]
    (cts/setup-shape {:id id
                      :type :frame
                      :name "Board"
                      :frame-id frame-id
                      :parent-id frame-id
                      :x x :y y :width w :height h
                      :rotation angle
                      :transform tf
                      :transform-inverse (gmt/inverse tf)})))

(defn- make-rect
  [id frame-id x y w h]
  (cts/setup-shape {:id id
                    :type :rect
                    :name "Rect"
                    :frame-id frame-id
                    :parent-id frame-id
                    :x x :y y :width w :height h}))

(t/deftest space-matrix-of-an-unrotated-board-is-its-position
  (let [board (make-board (uuid/next) uuid/zero 100.5 200.25 300 50 0)
        mtx   (gbs/space-matrix board)]
    (t/is (= (gmt/matrix 1 0 0 1 100.5 200.25) mtx))))

(t/deftest space-matrix-of-a-board-at-the-origin-is-the-identity
  (let [board (make-board (uuid/next) uuid/zero 0 0 300 50 0)]
    (t/is (nil? (gbs/space-matrix board)))))

(t/deftest space-matrix-of-a-rotated-board-lands-its-unrotated-corner
  ;; Board (100, 100, 200, 100) rotated 90°: centre (200, 150), so its
  ;; unrotated top-left corner lands at (250, 50).
  (let [board (make-board (uuid/next) uuid/zero 100 100 200 100 90)
        mtx   (gbs/space-matrix board)]
    (t/is (point-close? (gbs/transform-point (gpt/point 0 0) mtx) 250 50))
    (t/is (point-close? (first (:points board)) 250 50))))

(t/deftest child-of-a-rotated-board-has-rotated-page-geometry
  (let [board-id (uuid/next)
        board    (make-board board-id uuid/zero 100 100 200 100 90)
        child    (make-rect (uuid/next) board-id 10 10 20 20)
        objects  {board-id board}
        page     (gbs/shape->page objects child)]
    (t/is (= [[240 60] [240 80] [220 80] [220 60]]
             (mapv (fn [p] [(mth/round (:x p)) (mth/round (:y p))]) (:points page))))
    (t/is (point-close? (gpt/point (+ (-> page :selrect :x) 10) (+ (-> page :selrect :y) 10)) 230 70))
    (t/is (close? 90 (:rotation page)))
    (t/is (= 20 (-> page :selrect :width)))))

(t/deftest rotating-a-board-moves-its-children-without-writing-them
  ;; Rotating the board of the previous test to 180° writes the board only:
  ;; local (10, 10) then lands at (290, 190).
  (let [board-id (uuid/next)
        board    (make-board board-id uuid/zero 100 100 200 100 180)
        child    (make-rect (uuid/next) board-id 10 10 20 20)
        page     (gbs/shape->page {board-id board} child)]
    (t/is (point-close? (first (:points page)) 290 190))))

(t/deftest flipped-board-flips-its-children
  ;; Unrotated board (100, 100, 200, 100) flipped on x: T = diag(-1, 1) and
  ;; o = (300, 100). The child lands at x in [270, 290], y in [110, 130].
  (let [board-id (uuid/next)
        flip     (gmt/matrix -1 0 0 1 0 0)
        board    (cts/setup-shape {:id board-id :type :frame :name "Board"
                                   :frame-id uuid/zero :parent-id uuid/zero
                                   :x 100 :y 100 :width 200 :height 100
                                   :flip-x true :transform flip :transform-inverse flip})
        child    (make-rect (uuid/next) board-id 10 10 20 20)
        page     (gbs/shape->page {board-id board} child)]
    (t/is (point-close? (gbs/transform-point (gpt/point 0 0) (gbs/space-matrix board)) 300 100))
    (t/is (close? 270 (-> page :selrect :x)))
    (t/is (close? 110 (-> page :selrect :y)))
    (t/is (true? (:flip-x page)))))

(t/deftest labels-follow-the-space-of-the-board
  ;; Board rotated 30° with flip-x, child rotated 50° in page space: in the
  ;; board's space the child is rotated -20° (340°) with flip-x.
  (let [board-tf (gmt/multiply (rotation-matrix 30) (gmt/matrix -1 0 0 1 0 0))
        board    (cts/setup-shape {:id (uuid/next) :type :frame :name "Board"
                                   :frame-id uuid/zero :parent-id uuid/zero
                                   :x 0 :y 0 :width 100 :height 100
                                   :rotation 30 :flip-x true
                                   :transform board-tf :transform-inverse (gmt/inverse board-tf)})
        child-tf (rotation-matrix 50)
        child    (cts/setup-shape {:id (uuid/next) :type :rect :name "Rect"
                                   :frame-id (:id board) :parent-id (:id board)
                                   :x 10 :y 10 :width 20 :height 20 :rotation 50
                                   :transform child-tf :transform-inverse (gmt/inverse child-tf)})
        local    (gbs/transform-geometry child (gbs/inverse (gbs/space-matrix board)))]
    (t/is (close? 340 (:rotation local)))
    (t/is (true? (:flip-x local)))
    (t/is (gmt/close? (gmt/multiply (gmt/inverse board-tf) child-tf) (:transform local)))))

(t/deftest page-geometry-composes-nested-boards
  (let [outer-id (uuid/next)
        inner-id (uuid/next)
        outer    (make-board outer-id uuid/zero 1000 500 400 300 0)
        inner    (make-board inner-id outer-id 50 20 100 100 0)
        child    (make-rect (uuid/next) inner-id 5 6 10 10)
        objects  {outer-id outer inner-id inner}
        page     (gbs/shape->page objects child)]
    (t/is (= (gmt/matrix 1 0 0 1 1050 520) (gbs/get-frame-world-matrix objects inner-id)))
    (t/is (close? 1055 (-> page :selrect :x)))
    (t/is (close? 526 (-> page :selrect :y)))
    (t/is (close? 1055 (:x page)))))

(t/deftest shapes-on-the-page-root-are-in-page-space
  (let [rect (make-rect (uuid/next) uuid/zero 5 6 10 10)]
    (t/is (identical? rect (gbs/shape->page {} rect)))))

(t/deftest a-board-in-its-own-frame-is-on-the-page
  ;; Broken data: the board names itself as its frame.
  (let [board-id (uuid/next)
        board    (make-board board-id board-id 100 100 200 100 30)]
    (t/is (nil? (gbs/get-shape-world-matrix {board-id board} board)))
    (t/is (identical? board (gbs/shape->page {board-id board} board)))))

(t/deftest frame-id-that-is-not-a-board-gives-page-space
  (let [group-id (uuid/next)
        group    (cts/setup-shape {:id group-id :type :group :name "Group"
                                   :x 100 :y 100 :width 10 :height 10})
        rect     (make-rect (uuid/next) group-id 5 6 10 10)]
    (t/is (identical? rect (gbs/shape->page {group-id group} rect)))))

(t/deftest page-to-board-and-back-is-a-round-trip
  (let [board-id (uuid/next)
        board    (make-board board-id uuid/zero 45000 -3000 800 600 33)
        rect     (make-rect (uuid/next) board-id 45120 -2900 40 30)
        objects  {board-id board}
        local    (gbs/shape->board objects board-id rect)
        back     (gbs/shape->page objects local)]
    (t/is (gmt/close? (:transform rect) (:transform back)))
    (t/is (mth/close? (-> rect :selrect :x) (-> back :selrect :x) 1e-6))
    (t/is (mth/close? (-> rect :selrect :y) (-> back :selrect :y) 1e-6))
    (t/is (mth/close? (:rotation rect) (:rotation back) 1e-9))
    (t/is (every? true? (map (fn [p q] (and (mth/close? (:x p) (:x q) 1e-6)
                                            (mth/close? (:y p) (:y q) 1e-6)))
                             (:points rect) (:points back))))))

(t/deftest path-content-follows-the-board
  (let [board-id (uuid/next)
        board    (make-board board-id uuid/zero 100 100 200 100 0)
        content  (path/content [{:command :move-to :params {:x 0 :y 0}}
                                {:command :line-to :params {:x 20 :y 10}}])
        shape    (cts/setup-shape {:id (uuid/next) :type :path :name "Path"
                                   :frame-id board-id :parent-id board-id
                                   :content content})
        page     (gbs/shape->page {board-id board} shape)
        segments (vec (:content page))]
    (t/is (point-close? (-> segments (nth 1) :params) 120 110))))

(t/deftest text-position-data-shifts-with-the-center
  (let [board-id (uuid/next)
        board    (make-board board-id uuid/zero 100 100 200 100 90)
        text     (assoc (make-rect (uuid/next) board-id 10 10 20 20)
                        :type :text
                        :position-data [{:x 12 :y 30 :width 5 :height 10 :text "a"}])
        page     (gbs/shape->page {board-id board} text)]
    ;; The local centre (20, 20) lands at (230, 70): a shift of (210, 50).
    (t/is (point-close? (first (:position-data page)) 222 80))))

(t/deftest space-members-stop-at-nested-boards
  (let [group-id  (uuid/next)
        inner-id  (uuid/next)
        nested-id (uuid/next)
        rect-id   (uuid/next)
        objects   {group-id  {:id group-id :type :group :shapes [rect-id inner-id]}
                   rect-id   {:id rect-id :type :rect}
                   inner-id  {:id inner-id :type :frame :shapes [nested-id]}
                   nested-id {:id nested-id :type :rect}}]
    (t/is (= #{group-id rect-id inner-id} (set (gbs/space-members objects group-id))))
    (t/is (= [inner-id] (gbs/space-members objects inner-id)))))

(defn- skewed-board
  "A board rotated by 20° with its x axis skewed by 15°, flipped on x
  when `flip?`."
  [id flip?]
  (let [skew (gmt/matrix 1 0 (mth/tan (mth/radians 15)) 1 0 0)
        tf   (cond-> (gmt/multiply (rotation-matrix 20) skew)
               flip? (gmt/multiply (gmt/matrix -1 0 0 1 0 0)))]
    (cts/setup-shape {:id id :type :frame :name "Board"
                      :frame-id uuid/zero :parent-id uuid/zero
                      :x 100 :y 100 :width 200 :height 100
                      :rotation 20 :flip-x flip?
                      :transform tf :transform-inverse (gmt/inverse tf)})))

(t/deftest a-shape-in-a-skewed-board-keeps-its-labels-through-board-space
  (doseq [flip? [false true]]
    (let [board-id (uuid/next)
          objects  {board-id (skewed-board board-id flip?)}
          child-tf (rotation-matrix 50)
          child    (cts/setup-shape {:id (uuid/next) :type :rect :name "Rect"
                                     :frame-id board-id :parent-id board-id
                                     :x 150 :y 120 :width 20 :height 20 :rotation 50
                                     :transform child-tf
                                     :transform-inverse (gmt/inverse child-tf)})
          back     (gbs/shape->page objects (gbs/shape->board objects board-id child))]
      (t/is (mth/close? 50 (:rotation back) 1e-9))
      (t/is (= (true? (:flip-x child)) (true? (:flip-x back)))))))

(t/deftest a-path-with-no-position-keeps-none-in-a-rotated-board
  (let [board-id (uuid/next)
        board    (make-board board-id uuid/zero 100 100 200 100 30)
        content  (path/content [{:command :move-to :params {:x 0 :y 0}}
                                {:command :line-to :params {:x 20 :y 10}}])
        shape    (-> (cts/setup-shape {:id (uuid/next) :type :path :name "Path"
                                       :frame-id board-id :parent-id board-id
                                       :content content})
                     (assoc :x nil :y nil))
        page     (gbs/shape->page {board-id board} shape)]
    (t/is (contains? page :x))
    (t/is (nil? (:x page)))
    (t/is (nil? (:y page)))))

(t/deftest the-box-of-a-moved-shape-matches-its-moved-geometry
  (let [rect  (make-rect (uuid/next) (uuid/next) 10 20 30 40)
        mtx   (gmt/translate-matrix 100.25 -7.5)
        box   (gbs/transform-box rect mtx)
        moved (gbs/transform-geometry rect mtx)]
    (t/is (= (:selrect moved) (:selrect box)))
    (t/is (= (:points moved) (:points box)))
    ;; The rest is left as stored
    (t/is (= (:x rect) (:x box)))))

(t/deftest the-box-of-a-turned-shape-is-its-whole-geometry
  (let [rect (make-rect (uuid/next) (uuid/next) 10 20 30 40)
        mtx  (gmt/rotate-matrix 30)]
    (t/is (= (gbs/transform-geometry rect mtx) (gbs/transform-box rect mtx)))))

(t/deftest a-rect-maps-to-the-box-of-its-corners
  (let [rect   (grc/make-rect 0 0 10 10)
        moved  (gbs/transform-rect rect (gmt/translate-matrix 5 6))
        turned (gbs/transform-rect rect (gmt/rotate-matrix 90))]
    (t/is (= [5.0 6.0 10.0 10.0] (mapv #(double (get moved %)) [:x :y :width :height])))
    (t/is (close? -10 (:x turned)))
    (t/is (close? 0 (:y turned)))
    (t/is (close? 10 (:width turned)))
    (t/is (close? 10 (:height turned)))))
