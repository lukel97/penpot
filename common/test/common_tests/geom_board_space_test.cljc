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
   [app.common.geom.shapes :as gsh]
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

(t/deftest a-plain-group-keeps-its-flips-in-a-flipped-board
  ;; Page space clears the flips of a group it regenerates, so a group's
  ;; flips follow no board; a mask group takes its mask's, which do
  (let [board-id (uuid/next)
        flip     (gmt/matrix -1 0 0 1 0 0)
        board    (cts/setup-shape {:id board-id :type :frame :name "Board"
                                   :frame-id uuid/zero :parent-id uuid/zero
                                   :x 100 :y 100 :width 200 :height 100
                                   :flip-x true :transform flip :transform-inverse flip})
        group    (cts/setup-shape {:id (uuid/next) :type :group :name "Group"
                                   :frame-id board-id :parent-id board-id
                                   :x 10 :y 10 :width 20 :height 20 :rotation 30})
        masked   (assoc group :masked-group true)
        objects  {board-id board}
        page     (gbs/shape->page objects group)
        back     (gbs/transform-geometry page (gbs/inverse (gbs/space-matrix board)))]
    (t/is (not (:flip-x page)))
    (t/is (close? 330 (:rotation page)))
    (t/is (gmt/close? (gmt/multiply flip (:transform group)) (:transform page)))
    (t/is (not (:flip-x back)))
    (t/is (close? 30 (:rotation back)))
    (t/is (true? (:flip-x (gbs/shape->page objects masked))))))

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

(t/deftest a-shape-takes-the-labels-of-its-page-form
  ;; Page rotation 20 is rotation -20 (340) with flip-x in a board
  ;; flipped on x, whatever labels a gesture worked out in the board
  (let [flip       (gmt/matrix -1 0 0 1 0 0)
        board      (cts/setup-shape {:id (uuid/next) :type :frame :name "Board"
                                     :frame-id uuid/zero :parent-id uuid/zero
                                     :x 100 :y 100 :width 200 :height 100
                                     :flip-x true :transform flip :transform-inverse flip})
        world      (gbs/space-matrix board)
        page-shape (make-rect (uuid/next) (:id board) 10 10 20 20)
        page-shape (assoc page-shape :rotation 20)
        labeled    (gbs/with-page-labels page-shape page-shape world)]
    (t/is (close? 340 (:rotation labeled)))
    (t/is (true? (:flip-x labeled)))
    (t/is (not (:flip-y labeled)))
    (t/testing "a label that turns the shape the same way is kept"
      (t/is (= -20 (-> (assoc labeled :rotation -20)
                       (gbs/with-page-labels page-shape world)
                       :rotation))))
    (t/testing "on the page the shape takes the labels as they are"
      (t/is (close? 340 (:rotation (gbs/with-page-labels page-shape labeled nil)))))))

(defn- group-in-turned-board
  "A plain group turned 10 degrees in a board turned 30 degrees, and the
  world matrix of the board after a flip on the page, on y with `:y`
  and on x with `:x`."
  [axis]
  (let [board (make-board (uuid/next) uuid/zero 100 100 200 100 30)
        flip  (if (= :y axis) (gmt/matrix 1 0 0 -1 0 0) (gmt/matrix -1 0 0 1 0 0))
        group (cts/setup-shape {:id (uuid/next) :type :group :name "Group"
                                :frame-id (:id board) :parent-id (:id board)
                                :x 10 :y 10 :width 20 :height 20 :rotation 10})]
    [group (gmt/multiply flip (gbs/space-matrix board))]))

(t/deftest a-plain-group-takes-the-labels-page-space-gives-it-after-a-flip-on-y
  ;; On the page the group turns 40 degrees. Page space negates that
  ;; and clears the flip: 320. The flipped board splits as a flip on x
  ;; and a turn of 150 degrees, so the page view of the stored group
  ;; turns it 140 degrees, half a turn away
  (let [[group world] (group-in-turned-board :y)
        page-group    (assoc group :rotation 320)
        labeled       (gbs/with-follower-page-labels group page-group world)
        page          (gbs/transform-geometry labeled world)]
    (t/is (close? 140 (:rotation (gbs/transform-geometry group world))))
    (t/is (close? 320 (:rotation page)))
    (t/is (not (:flip-x page)))
    (t/is (not (:flip-y page)))))

(t/deftest a-plain-group-keeps-its-labels-after-a-flip-on-x
  ;; The page view of the stored group already turns it as page space
  ;; does, even with the float32 noise of render-wasm's transforms
  (let [[group world] (group-in-turned-board :x)]
    (t/is (close? 320 (:rotation (gbs/transform-geometry group world))))
    (t/is (identical? group (gbs/with-follower-page-labels group (assoc group :rotation 320) world)))
    (t/is (identical? group (gbs/with-follower-page-labels group (assoc group :rotation 320.00001) world)))))

(t/deftest an-empty-plain-group-takes-the-flips-page-space-leaves-it
  ;; Page space regenerates no group without contents, so the flip it
  ;; gives the group stays
  (let [[group world] (group-in-turned-board :x)
        page-group    (assoc group :rotation 320 :flip-x true)
        page          (gbs/transform-geometry (gbs/with-follower-page-labels group page-group world) world)]
    (t/is (close? 320 (:rotation page)))
    (t/is (true? (:flip-x page)))))

(defn- make-turned-rect
  "A rect with the given selrect, turned about its center by `angle`."
  [id frame-id x y w h angle]
  (let [tf (rotation-matrix angle)]
    (cts/setup-shape {:id id :type :rect :name "Rect"
                      :frame-id frame-id :parent-id frame-id
                      :x x :y y :width w :height h
                      :rotation angle
                      :transform tf
                      :transform-inverse (gmt/inverse tf)})))

(defn- follow-board
  "A rect turned `angle` degrees in a board turned `board-angle`, as the
  board stores it, the world matrix of the board after `gesture`, a
  page-space matrix, and the rect as page space labels it after the
  gesture: from its page points and labels before it."
  [board-angle angle gesture]
  (let [board (make-board (uuid/next) uuid/zero 100 100 200 100 board-angle)
        rect  (make-turned-rect (uuid/next) (:id board) 10 10 40 20 angle)
        world (gbs/space-matrix board)]
    [rect
     (gmt/multiply gesture world)
     (-> (gbs/page-label-shape rect world)
         (gsh/apply-transform-labels gesture))]))

(def ^:private flip-on-y
  (gmt/matrix 1 0 0 -1 0 0))

(t/deftest a-shape-takes-the-labels-page-space-gives-it-after-a-flip-on-y
  ;; On the page the rect turns 60 degrees: the flip turns its x side
  ;; over, so page space toggles flip-x and negates the rotation, 300.
  ;; The flipped board splits as a flip on x and a turn of 150 degrees,
  ;; so the page view of the stored rect turns it 120 degrees with
  ;; flip-x, half a turn away
  (let [[rect world page-rect] (follow-board 30 30 flip-on-y)
        labeled                (gbs/with-follower-page-labels rect page-rect world)
        page                   (gbs/transform-geometry labeled world)]
    (t/is (close? 300 (:rotation page-rect)))
    (t/is (true? (:flip-x page-rect)))
    (t/is (close? 120 (:rotation (gbs/transform-geometry rect world))))
    (t/is (close? 300 (:rotation page)))
    (t/is (true? (:flip-x page)))
    (t/is (not (:flip-y page)))))

(t/deftest a-shape-turned-less-than-45-degrees-takes-the-flip-on-y-of-page-space
  ;; On the page the rect turns 30 degrees: the flip turns its y side
  ;; over, so page space toggles flip-y and negates the rotation, 330.
  ;; The page view flips x and turns it 150 degrees: the same way, with
  ;; other labels
  (let [[rect world page-rect] (follow-board 30 0 flip-on-y)
        before                 (gbs/transform-geometry rect world)
        page                   (gbs/transform-geometry (gbs/with-follower-page-labels rect page-rect world) world)]
    (t/is (true? (:flip-y page-rect)))
    (t/is (true? (:flip-x before)))
    (t/is (close? 150 (:rotation before)))
    (t/is (close? 330 (:rotation page)))
    (t/is (true? (:flip-y page)))
    (t/is (not (:flip-x page)))))

(t/deftest a-shape-takes-the-labels-of-page-space-when-its-page-view-turns-it-the-same-way
  ;; In an unturned board page space gives the rect a flip on y, and the
  ;; page view a flip on x and half a turn. They turn it the same way,
  ;; but page space builds the points of a path from the flips
  (let [[rect world page-rect] (follow-board 0 0 flip-on-y)
        before                 (gbs/transform-geometry rect world)
        page                   (gbs/transform-geometry (gbs/with-follower-page-labels rect page-rect world) world)]
    (t/is (true? (:flip-x before)))
    (t/is (close? 180 (:rotation before)))
    (t/is (close? 0 (:rotation page)))
    (t/is (true? (:flip-y page)))
    (t/is (not (:flip-x page)))))

(def ^:private flip-on-x
  (gmt/matrix -1 0 0 1 0 0))

(t/deftest a-shape-keeps-the-labels-page-space-gives-it-within-the-float-noise-of-render-wasm
  ;; On the page the rect turns 30 degrees: a flip on x turns its x side
  ;; over, as the page view of the flipped board does
  (let [[rect world page-rect] (follow-board 30 0 flip-on-x)]
    (t/is (true? (:flip-x page-rect)))
    (t/is (identical? rect (gbs/with-follower-page-labels rect page-rect world)))
    (t/is (identical? rect (gbs/with-follower-page-labels rect (update page-rect :rotation + 1e-5) world)))))

(t/deftest a-turn-past-a-quarter-turn-gives-a-shape-the-flips-of-page-space
  ;; Page space turns both sides of the rect over: it toggles both flips
  ;; and keeps the rotation, to which the turn adds 120 degrees
  (let [[rect world page-rect] (follow-board 30 30 (rotation-matrix 120))
        page-rect              (update page-rect :rotation + 120)
        labeled                (gbs/with-follower-page-labels rect page-rect world)
        page                   (gbs/transform-geometry labeled world)]
    (t/is (true? (:flip-x page-rect)))
    (t/is (true? (:flip-y page-rect)))
    (t/is (not (:flip-x (gbs/transform-geometry rect world))))
    (t/is (close? 180 (:rotation page)))
    (t/is (true? (:flip-x page)))
    (t/is (true? (:flip-y page)))))

(t/deftest a-turn-under-a-quarter-turn-keeps-the-labels-of-a-shape
  (let [[rect world page-rect] (follow-board 30 30 (rotation-matrix 60))]
    (t/is (identical? rect (gbs/with-follower-page-labels rect (update page-rect :rotation + 60) world)))))

(t/deftest page-label-shape-has-the-points-and-labels-of-the-page-view
  (let [board-tf (gmt/multiply (rotation-matrix 30) (gmt/matrix -1 0 0 1 0 0))
        board    (cts/setup-shape {:id (uuid/next) :type :frame :name "Board"
                                   :frame-id uuid/zero :parent-id uuid/zero
                                   :x 100 :y 100 :width 200 :height 100
                                   :rotation 30 :flip-x true
                                   :transform board-tf :transform-inverse (gmt/inverse board-tf)})
        rect     (make-turned-rect (uuid/next) (:id board) 10 10 40 20 50)
        world    (gbs/space-matrix board)
        page     (gbs/shape->page {(:id board) board} rect)
        labeled  (gbs/page-label-shape rect world)]
    (t/is (= (:points page) (:points labeled)))
    (t/is (= (select-keys page [:rotation :flip-x :flip-y])
             (select-keys labeled [:rotation :flip-x :flip-y])))
    (t/is (= (:selrect rect) (:selrect labeled)))))

(t/deftest page-label-shape-moves-the-points-of-a-shape-in-an-unturned-board
  (let [board   (make-board (uuid/next) uuid/zero 100 100 200 100 0)
        rect    (make-turned-rect (uuid/next) (:id board) 10 10 40 20 50)
        page    (gbs/shape->page {(:id board) board} rect)
        labeled (gbs/page-label-shape rect (gbs/space-matrix board))]
    (t/is (= (:points page) (:points labeled)))
    (t/is (= (:rotation rect) (:rotation labeled)))))

(defn- flipped-path-in-board
  "A path flipped on x and edited in a board turned `board-angle`
  degrees, as the board stores it, and the world matrix of the board:
  page space builds the points of the path from its transform and its
  flips (`path/update-geometry`), so they come in another order than
  the transform has them."
  [board-angle]
  (let [board (make-board (uuid/next) uuid/zero 100 100 200 100 board-angle)
        shape (cts/setup-shape {:id (uuid/next) :type :path :name "Path"
                                :frame-id (:id board) :parent-id (:id board)
                                :content (path/content [{:command :move-to :params {:x 10 :y 20}}
                                                        {:command :line-to :params {:x 50 :y 30}}
                                                        {:command :line-to :params {:x 20 :y 45}}
                                                        {:command :close-path :params {}}])})
        shape (-> (gsh/apply-transform shape (gmt/scale-matrix (gpt/point -1 1) (gsh/shape->center shape)))
                  (path/update-geometry))]
    [shape (gbs/space-matrix board)]))

(t/deftest page-transform-shape-has-the-points-and-transform-of-the-page-view
  (let [[shape world] (flipped-path-in-board 30)
        page          (gbs/transform-geometry shape world)
        result        (gbs/page-transform-shape shape world)]
    (t/is (= (:points page) (:points result)))
    (t/is (gmt/close? (:transform page) (:transform result)))
    (t/is (gmt/close? (:transform-inverse page) (:transform-inverse result)))
    (t/is (= (:selrect shape) (:selrect result)))
    (t/is (= (:content shape) (:content result)))))

(t/deftest the-transform-of-a-shape-whose-points-follow-it-is-the-one-page-space-derives
  (let [board (make-board (uuid/next) uuid/zero 100 100 200 100 30)
        rect  (make-turned-rect (uuid/next) (:id board) 10 10 40 20 50)
        world (gbs/space-matrix board)]
    (t/is (gbs/page-transform-derived? rect world))
    (t/is (gbs/page-transform-derived? rect (gmt/multiply (rotation-matrix 120) world)))
    (t/is (gbs/page-transform-derived? rect (gmt/multiply flip-on-y world)))))

(t/deftest a-shape-takes-the-transform-page-space-derives-from-its-points
  ;; The stored path flips, its points do not: page space derives the
  ;; transform of a turn of 120 degrees from the points on the page, a
  ;; turn of 150 degrees with no flip, and the path takes it in its
  ;; board, where it is no turn at all
  (let [[shape world] (flipped-path-in-board 30)
        turn          (rotation-matrix 120)
        world'        (gmt/multiply turn world)
        page          (-> (gbs/page-transform-shape shape world)
                          (gsh/apply-transform-matrices turn))
        result        (gbs/with-page-transform shape page world')]
    (t/is (gmt/close? (rotation-matrix 150) (:transform page)) (pr-str (:transform page)))
    (t/is (not (gbs/page-transform-derived? shape world)))
    (t/is (not (gbs/page-transform-derived? shape world')))
    (t/is (gmt/close? (gmt/matrix) (:transform result)) (pr-str (:transform result)))
    (t/is (gmt/close? (gmt/matrix) (:transform-inverse result)))
    (t/is (gbs/page-transform-derived? result world'))
    (t/is (gmt/close? (:transform page) (:transform (gbs/transform-geometry result world'))))))

(t/deftest a-shape-keeps-the-transform-page-space-derives-for-it
  (let [board (make-board (uuid/next) uuid/zero 100 100 200 100 30)
        rect  (make-turned-rect (uuid/next) (:id board) 10 10 40 20 50)
        world (gbs/space-matrix board)
        turn  (rotation-matrix 120)
        page  (-> (gbs/page-transform-shape rect world)
                  (gsh/apply-transform-matrices turn))]
    (t/is (identical? rect (gbs/with-page-transform rect page (gmt/multiply turn world))))))

(t/deftest a-turn-page-space-takes-as-no-turn-is-not-the-transform-it-derives
  ;; Page space takes a turn of a hundredth of a degree as none at all
  ;; when it derives the transform again, here for a resize
  (let [rect   (make-turned-rect (uuid/next) uuid/zero 10 10 40 20 0.01)
        resize (gmt/scale-matrix (gpt/point 2 2) (gsh/shape->center rect))
        page   (gsh/apply-transform-matrices rect resize)]
    (t/is (= gmt/base (:transform page)))
    (t/is (not (gbs/page-transform-derived? rect nil)))
    (t/is (= gmt/base (:transform (gbs/with-page-transform rect page nil))))))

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

(t/deftest an-svg-viewbox-stays-in-the-user-space-of-its-svg
  ;; An svg-raw shape maps its SVG onto its box through the viewbox,
  ;; which a page-space move or turn leaves as it is
  (let [board-id (uuid/next)
        board    (make-board board-id uuid/zero 100 100 200 100 30)
        viewbox  (grc/make-rect 0 0 24 24)
        icon     (assoc (make-rect (uuid/next) board-id 10 10 24 24)
                        :type :svg-raw
                        :svg-viewbox viewbox)
        page     (gbs/shape->page {board-id board} icon)
        back     (gbs/shape->board {board-id board} board-id page)]
    (t/is (= viewbox (:svg-viewbox page)))
    (t/is (= viewbox (:svg-viewbox back)))))

(t/deftest a-group-svg-viewbox-stays-where-page-space-leaves-it
  ;; Page space moves a group's viewbox only when the group's contents
  ;; move inside it (`update-group-selrect`), never with a transform of
  ;; the group or its board
  (let [board-id (uuid/next)
        board    (make-board board-id uuid/zero 100 100 200 100 30)
        viewbox  (grc/make-rect 10 10 24 24)
        group    (assoc (make-rect (uuid/next) board-id 10 10 24 24)
                        :type :group
                        :shapes []
                        :svg-viewbox viewbox)
        page     (gbs/shape->page {board-id board} group)
        back     (gbs/shape->board {board-id board} board-id page)]
    (t/is (= viewbox (:svg-viewbox page)))
    (t/is (= viewbox (:svg-viewbox back)))))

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

(t/deftest the-box-of-a-turned-shape-matches-its-turned-geometry
  (doseq [mtx [(gmt/rotate-matrix 30)
               (gmt/matrix -1 0 0 1 250.5 -3)
               (gmt/multiply (gmt/translate-matrix 40 7) (gmt/matrix 1 0 0 -1 0 0))]]
    (let [rect  (make-rect (uuid/next) (uuid/next) 10 20 30 40)
          box   (gbs/transform-box rect mtx)
          moved (gbs/transform-geometry rect mtx)]
      (t/is (= (select-keys moved [:x :y :selrect :points])
               (select-keys box [:x :y :selrect :points])))
      ;; The rest is left as stored
      (t/is (= (select-keys rect [:transform :rotation :flip-x :flip-y])
               (select-keys box [:transform :rotation :flip-x :flip-y]))))))

(t/deftest the-box-of-a-turned-path-keeps-its-content
  (let [content (path/content [{:command :move-to :params {:x 0 :y 0}}
                               {:command :line-to :params {:x 20 :y 10}}])
        shape   (cts/setup-shape {:id (uuid/next) :type :path :name "Path"
                                  :frame-id uuid/zero :parent-id uuid/zero
                                  :content content})
        mtx     (gmt/rotate-matrix 90)
        box     (gbs/transform-box shape mtx)]
    (t/is (= (:points (gbs/transform-geometry shape mtx)) (:points box)))
    (t/is (= content (:content box)))))

(defn- make-collapsed-board
  "A board of 0.01 by 0.01 at `x`, `y` in `frame-id` whose points have
  no width and are 0.009 high, as board \"frame 19543\" of file
  eval-dev-1000 has them."
  [id frame-id x y]
  (let [y' (+ y 0.008973269636)]
    (-> (cts/setup-shape {:id id :type :frame :name "Board"
                          :frame-id frame-id :parent-id frame-id
                          :x x :y y :width 0.010000000000218279 :height 0.010000000000218279})
        (assoc :points [(gpt/point x y) (gpt/point x y) (gpt/point x y') (gpt/point x y')]))))

(defn- rect-close?
  [a b]
  (and (close? (:x a) (:x b)) (close? (:y a) (:y b))
       (close? (:width a) (:width b)) (close? (:height a) (:height b))))

(t/deftest a-turn-gives-a-board-with-no-width-the-box-page-space-gives-it
  ;; Page space puts the box of 0.01 by 0.01 off the centre of the
  ;; points along the page axes, whatever turns the board
  (let [board (make-collapsed-board (uuid/next) uuid/zero 1013 5527.250071277276)
        turn  (gmt/rotate-matrix 37 (gpt/point 4847.5 5956))
        page  (gsh/apply-transform board turn)
        view  (gbs/transform-geometry board turn)]
    (t/is (rect-close? (:selrect page) (:selrect view))
          (pr-str (:selrect page) (:selrect view)))
    (t/is (close? (:x page) (:x view)))
    (t/is (close? (:y page) (:y view)))))

(t/deftest the-box-of-a-board-with-no-width-goes-to-a-turned-board-and-back
  (let [board (make-collapsed-board (uuid/next) uuid/zero 1013 5527.250071277276)
        turn  (gmt/rotate-matrix 37 (gpt/point 4847.5 5956))
        back  (-> board
                  (gbs/transform-geometry (gmt/inverse turn))
                  (gbs/transform-geometry turn))]
    (t/is (rect-close? (:selrect board) (:selrect back))
          (pr-str (:selrect board) (:selrect back)))))

(t/deftest the-box-of-a-turned-board-with-no-width-matches-its-turned-geometry
  ;; Snapping reads the box where the turned board ends: off the centre
  ;; of its points, as page space keeps it
  (let [board (make-collapsed-board (uuid/next) uuid/zero 1013 5527.250071277276)
        turn  (gmt/rotate-matrix 37 (gpt/point 4847.5 5956))
        box   (gbs/transform-box board turn)
        moved (gbs/transform-geometry board turn)]
    (t/is (= (select-keys moved [:x :y :selrect :points])
             (select-keys box [:x :y :selrect :points])))))

(defn- page-view-close?
  "True when shapes `a` and `b` have the same page geometry."
  [a b]
  (and (rect-close? (:selrect a) (:selrect b))
       (every? true? (map (fn [p q] (point-close? p (:x q) (:y q))) (:points a) (:points b)))
       (gmt/close? (:transform a) (:transform b))
       (close? (:rotation a) (:rotation b))))

(t/deftest a-space-rebase-keeps-the-shapes-of-a-board-where-they-are-on-the-page
  ;; Page space keeps the transform of a board whose points have no
  ;; width when it turns the board's parent: a turn of 37 degrees in
  ;; the space of the parent turns the board back by 37 there
  (let [outer-id     (uuid/next)
        board-id     (uuid/next)
        outer        (make-board outer-id uuid/zero 489 5320 8717 1272 37)
        board        (make-collapsed-board board-id outer-id 524 207.250071277276)
        turned       (let [tf (rotation-matrix -37)]
                       (assoc board :transform tf :transform-inverse (gmt/inverse tf)))
        child        (make-rect (uuid/next) board-id 0.0001845679678 -0.000927259804 36 36)
        rebase       (gbs/space-rebase board turned)
        objects      {outer-id outer board-id board}
        objects'     {outer-id outer board-id turned}
        before       (gbs/shape->page objects child)
        after        (gbs/shape->page objects' (gbs/transform-geometry child rebase))]
    (t/is (some? rebase))
    (t/is (close? 37 (:rotation before)))
    (t/is (page-view-close? before after) (pr-str before after))
    (t/is (gmt/close? (gmt/matrix) (:transform (gbs/shape->page objects' turned))))))

(t/deftest a-board-that-keeps-its-space-needs-no-space-rebase
  (let [board (make-board (uuid/next) uuid/zero 100 100 200 100 30)]
    (t/is (nil? (gbs/space-rebase board (assoc board :rotation 45))))
    (t/is (nil? (gbs/space-rebase (make-collapsed-board (uuid/next) uuid/zero 10 20)
                                  (make-collapsed-board (uuid/next) uuid/zero 10 20))))))

(defn- make-outer-with-a-space-rebase
  "A board with no width on the page and the same board turned back by
  37 degrees, as page space keeps it when a gesture turns it: its
  space changes."
  [id]
  (let [outer (make-collapsed-board id uuid/zero 1013 5527.250071277276)
        tf    (rotation-matrix -37)]
    [outer (assoc outer :transform tf :transform-inverse (gmt/inverse tf))]))

(t/deftest a-board-with-no-width-in-another-takes-a-space-rebase-of-its-own
  ;; The box of a board with no width keeps its offset from its points
  ;; along the axes of its space when the rebase of its parent turns
  ;; it, so the shapes in it move by other than that rebase
  (let [outer-id        (uuid/next)
        board-id        (uuid/next)
        [outer outer']  (make-outer-with-a-space-rebase outer-id)
        parent          (gbs/space-rebase outer outer')
        board           (make-collapsed-board board-id outer-id 0.0001845679678 -0.000927259804)
        child           (make-rect (uuid/next) board-id 0.0002 0.0003 36 36)
        before          (gbs/shape->page {outer-id outer board-id board} child)]
    (t/is (some? parent))
    (doseq [board' [board
                    (let [tf (rotation-matrix 25)]
                      (assoc board :transform tf :transform-inverse (gmt/inverse tf)))]]
      (let [rebase   (gbs/space-rebase board board' parent)
            objects' {outer-id outer' board-id (gbs/transform-geometry board' parent)}
            after    (gbs/shape->page objects' (gbs/transform-geometry child rebase))]
        (t/is (some? rebase))
        (t/is (page-view-close? before after) (pr-str before after))))))

(t/deftest a-board-with-width-needs-no-space-rebase-of-its-own-when-its-parent-takes-one
  (let [outer-id       (uuid/next)
        [outer outer'] (make-outer-with-a-space-rebase outer-id)
        parent         (gbs/space-rebase outer outer')
        board          (make-board (uuid/next) outer-id 10 20 200 100 30)]
    (t/is (nil? (gbs/space-rebase board board parent)))
    (t/is (= (gbs/space-rebase board (assoc board :rotation 45))
             (gbs/space-rebase board (assoc board :rotation 45) nil)))))

(defn- make-rect-turned-on-the-page
  "A rect of 36.5 by 15.75 turned 45 degrees about its centre, with the
  values page space gives it: its box sits off the centre of its points
  by the rounding of the turn alone."
  []
  (-> (cts/setup-shape {:id (uuid/next) :type :rect :name "Rect"
                        :frame-id uuid/zero :parent-id uuid/zero
                        :x 1013.25 :y 5527.5 :width 36.50000000000005 :height 15.749999999999764})
      (assoc :points [(gpt/point 1024.1637671451895 5516.901835341501)
                      (gpt/point 1049.9731646584987 5542.71123285481)
                      (gpt/point 1038.83623285481 5553.848164658499)
                      (gpt/point 1013.0268353415013 5528.038767145189)]
             :transform (gmt/matrix 0.7071067811865532 0.7071067811865532
                                    -0.7071067811865532 0.7071067811864964 0 0)
             :transform-inverse (gmt/matrix 0.7071067811865134 -0.7071067811865702
                                            0.7071067811865702 0.7071067811865702 0 0))))

(defn- box-on-the-map-of-its-centre?
  "True when the box of `view`, `shape` mapped with `mtx`, sits exactly
  on the map of the centre of the box of `shape`."
  [shape mtx view]
  (let [{:keys [x y width height]} (:selrect shape)
        centre (gbs/transform-point (gpt/point (+ x (/ width 2)) (+ y (/ height 2))) mtx)]
    (and (= (- (:x centre) (/ width 2)) (:x (:selrect view)) (:x view))
         (= (- (:y centre) (/ height 2)) (:y (:selrect view)) (:y view)))))

(t/deftest a-turn-maps-the-box-of-a-shape-with-width-from-its-centre
  ;; Only a box that sits off the centre of the points for real, as the
  ;; one of a board with no width does, keeps its offset from them: the
  ;; page view of any other shape is the one it was before
  (let [rect (make-rect-turned-on-the-page)
        turn (gmt/matrix 0.8 -0.6 0.6 0.8 -4130 -3800)]
    (t/is (box-on-the-map-of-its-centre? rect turn (gbs/transform-geometry rect turn)))))

(t/deftest a-flip-maps-the-box-of-a-shape-with-width-from-its-centre
  (let [rect (make-rect-turned-on-the-page)
        flip (gmt/matrix -1 0 0 1 1050 0)]
    (t/is (box-on-the-map-of-its-centre? rect flip (gbs/transform-geometry rect flip)))))

(t/deftest a-rect-maps-to-the-box-of-its-corners
  (let [rect   (grc/make-rect 0 0 10 10)
        moved  (gbs/transform-rect rect (gmt/translate-matrix 5 6))
        turned (gbs/transform-rect rect (gmt/rotate-matrix 90))]
    (t/is (= [5.0 6.0 10.0 10.0] (mapv #(double (get moved %)) [:x :y :width :height])))
    (t/is (close? -10 (:x turned)))
    (t/is (close? 0 (:y turned)))
    (t/is (close? 10 (:width turned)))
    (t/is (close? 10 (:height turned)))))

(def ^:private skewing-world
  "The world matrix of the space of a turned board resized along the
  page axes: its axes are not at a right angle and have other lengths."
  (gmt/matrix 1.2 0.5 -0.3 0.9 100 50))

(defn- turned-in-board
  "`shape`, stored in the space whose world matrix is `world`, turned
  `angle` degrees, 25 unless given, on the page about its centre there,
  as page space turns the page view and board space turns the stored
  shape. Returns [page stored]."
  ([shape world]
   (turned-in-board shape world 25))
  ([shape world angle]
   (let [view   (gbs/transform-geometry shape world)
         turn   (gmt/rotate-matrix angle (gsh/shape->center view))
         inside (gbs/multiply (gbs/inverse world) (gbs/multiply turn world))]
     [(gsh/apply-transform view turn) (gsh/apply-transform shape inside)])))

(t/deftest a-shape-in-a-skewed-space-takes-the-box-page-space-gives-it
  ;; Page space gives the turned shape the box of its sides on the
  ;; page, which are longer than in the board
  (let [rect          (make-rect (uuid/next) (uuid/next) 10 20 30 40)
        [page stored] (turned-in-board rect skewing-world)
        view          (gbs/transform-geometry (gbs/with-page-box stored skewing-world) skewing-world)]
    (t/is (not (rect-close? (:selrect page) (:selrect (gbs/transform-geometry stored skewing-world)))))
    (t/is (rect-close? (:selrect page) (:selrect view)) (pr-str (:selrect page) (:selrect view)))
    (t/is (close? (:width page) (:width view)))
    (t/is (close? (:height page) (:height view)))))

(t/deftest a-shape-in-a-space-that-does-not-skew-keeps-its-box
  (let [world      (gmt/multiply (gmt/translate-matrix 100 50) (gmt/rotate-matrix 30))
        [_ stored] (turned-in-board (make-rect (uuid/next) (uuid/next) 10 20 30 40) world)]
    (t/is (identical? stored (gbs/with-page-box stored world)))))

(t/deftest a-short-side-keeps-its-length-in-a-skewed-space
  ;; Page space grows the side, shorter than 0.01 on the page, to 0.01
  (let [rect   (-> (make-rect (uuid/next) (uuid/next) 10 20 30 0.01)
                   (assoc :points [(gpt/point 10 20) (gpt/point 40 20) (gpt/point 40 20) (gpt/point 10 20)]))
        result (gbs/with-page-box rect skewing-world)]
    (t/is (close? 39 (:width result)))
    (t/is (close? 0.01 (:height result)))
    (t/is (close? 39 (:width (:selrect result))))))

(defn- side-lengths
  "The lengths of the first and last sides of `shape`, in the space its
  points are in."
  [shape]
  (let [[p0 p1 _ p3] (:points shape)]
    [(gpt/distance p0 p1) (gpt/distance p0 p3)]))

(t/deftest a-short-side-takes-the-box-page-space-gives-it-in-a-skewed-space
  ;; In the skewed space a turn leaves the short side of each rect
  ;; shorter than 0.01 in one space and not in the other, or shorter in
  ;; both by other lengths. Page space grows the box of a side shorter
  ;; than 0.01 from its corner, so the box sits off the points
  (doseq [[height angle page-short? stored-short?] [[0.0103 25 true false]
                                                    [0.0112 60 false true]
                                                    [0.005 60 true true]]]
    (let [rect          (make-rect (uuid/next) (uuid/next) 10 20 30 height)
          [page stored] (turned-in-board rect skewing-world angle)
          view          (gbs/transform-geometry (gbs/with-page-box stored skewing-world) skewing-world)]
      (t/testing (str height " turned " angle " degrees")
        (t/is (= page-short? (< (second (side-lengths page)) 0.01)))
        (t/is (= stored-short? (< (second (side-lengths stored)) 0.01)))
        (t/is (rect-close? (:selrect page) (:selrect view)) (pr-str (:selrect page) (:selrect view)))
        (t/is (every? #(close? (get page %) (get view %)) [:x :y :width :height])
              (pr-str (select-keys page [:x :y :width :height]) (select-keys view [:x :y :width :height])))))))

(t/deftest a-box-off-its-points-by-noise-is-kept-in-a-space-that-does-not-skew
  ;; The points of a bool built again carry float32 noise that its box
  ;; does not: a millionth of its height here
  (let [world      (gmt/multiply (gmt/translate-matrix 100 50) (gmt/rotate-matrix 30))
        [_ stored] (turned-in-board (make-rect (uuid/next) (uuid/next) 10 20 30 25) world)
        noisy      (update stored :selrect #(grc/make-rect (:x %) (:y %) (:width %) (+ (:height %) 3e-5)))]
    (t/is (identical? noisy (gbs/with-page-box noisy world)))))

(t/deftest a-path-in-a-skewed-space-takes-the-box-alone
  ;; Page space leaves the `:x`, `:y`, `:width` and `:height` of a path
  (let [path   (cts/setup-shape {:id (uuid/next) :type :path :name "Path"
                                 :frame-id uuid/zero :parent-id uuid/zero
                                 :content (path/content [{:command :move-to :params {:x 10 :y 20}}
                                                         {:command :line-to :params {:x 40 :y 20}}
                                                         {:command :line-to :params {:x 25 :y 60}}
                                                         {:command :close-path :params {}}])})
        result (gbs/with-page-box path skewing-world)]
    (t/is (= (select-keys path [:x :y :width :height]) (select-keys result [:x :y :width :height])))
    (t/is (close? 39 (:width (:selrect result))))))

(t/deftest a-rebase-keeps-the-labels-of-the-page-view-in-a-skewed-space
  ;; The turn of the product of two matrices that skew is not the sum of
  ;; their turns
  (let [rebase (gmt/matrix 0.8 -0.2 0.4 1.1 10 -5)
        world' (gbs/multiply skewing-world (gbs/inverse rebase))
        rect   (let [tf (rotation-matrix 50)]
                 (assoc (make-rect (uuid/next) (uuid/next) 10 20 30 40)
                        :rotation 50 :transform tf :transform-inverse (gmt/inverse tf)))
        before (gbs/transform-geometry rect skewing-world)
        after  (gbs/transform-geometry (gbs/rebase-shape rect rebase skewing-world) world')
        plain  (gbs/transform-geometry (gbs/transform-geometry rect rebase) world')]
    (t/is (not (close? (:rotation before) (:rotation plain))))
    (t/is (close? (:rotation before) (:rotation after)) (pr-str (:rotation before) (:rotation after)))
    (t/is (= (true? (:flip-x before)) (true? (:flip-x after))))
    (t/is (every? true? (map (fn [p q] (point-close? p (:x q) (:y q))) (:points before) (:points after))))))
