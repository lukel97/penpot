;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS SUBSIDIARY SL

(ns frontend-tests.ui.frame-grid-test
  "The viewport draws the grids of the frames that show one. Those frames
  are found in the stored objects, without page geometry, and a frame in
  a board draws in the board's space, so a move of the board keeps it."
  (:require
   ["react-dom/server" :as rds]
   [app.common.data :as d]
   [app.common.files.board-space :as cfbs]
   [app.common.files.page-view :as cfpv]
   [app.common.geom.board-space :as gbs]
   [app.common.geom.matrix :as gmt]
   [app.common.geom.point :as gpt]
   [app.common.geom.rect :as grc]
   [app.common.math :as mth]
   [app.common.test-helpers.compositions :as ctho]
   [app.common.test-helpers.files :as cthf]
   [app.common.test-helpers.ids-map :as cthi]
   [app.common.uuid :as uuid]
   [app.main.ui.workspace.viewport.frame-grid :as frame-grid]
   [cljs.test :as t :include-macros true]
   [rumext.v2 :as mf]))

(def ^:private get-grid-frame-ids
  @#'frame-grid/get-grid-frame-ids)

(defn- frame
  [id & {:as attrs}]
  (merge {:id id :type :frame :parent-id uuid/zero :frame-id uuid/zero} attrs))

(t/deftest grid-frames-are-the-frames-that-show-a-grid
  (let [shown   (uuid/next)
        hidden  (uuid/next)
        no-grid (uuid/next)
        objects {uuid/zero {:id uuid/zero :type :frame :shapes [shown hidden no-grid]}
                 shown     (frame shown :grids [{:type :square :display true}])
                 hidden    (frame hidden :grids [{:type :square :display false}])
                 no-grid   (frame no-grid)}]
    (t/is (= [shown] (get-grid-frame-ids objects)))))

(t/deftest a-grid-frame-is-clipped-by-its-parents-in-page-space
  ;; A board at (100, 50) of 200x100 holds a frame that overflows its
  ;; right edge: page (280, 70) of 50x50.
  (cthi/reset-idmap!)
  (let [file    (-> (cthf/sample-file :file1)
                    (ctho/add-frame :board :x 100 :y 50 :width 200 :height 100)
                    (ctho/add-frame :grid :x 280 :y 70 :width 50 :height 50
                                    :parent-label :board)
                    (update :data cfbs/data->board-space))
        stored  (:objects (cthf/current-page file))
        objects (cfpv/page-objects stored)
        result  (frame-grid/get-grid-frame stored objects (cthi/id :grid))
        clip    (:clip result)]
    (t/is (mth/close? 180 (get-in stored [(cthi/id :grid) :x])))
    (t/is (mth/close? 280 (get-in result [:frame :x])))
    (t/is (= [(cthi/id :board) uuid/zero] (:parents result)))
    (t/is (mth/close? 280 (:x clip)))
    (t/is (mth/close? 70 (:y clip)))
    (t/is (mth/close? 20 (:width clip)))
    (t/is (mth/close? 50 (:height clip)))))

(def ^:private square-grid
  [{:type :square :display true :params {:size 10 :color {:color "#000000" :opacity 0.1}}}])

(defn- nested-grid-file
  "A board at (100, 50) of 200x100 holds a board at page (120, 60) of
  100x80, which holds a frame with a grid at page (130, 70) of 150x50
  that overflows it on the right. `board-attrs` go to the outer board."
  [& {:as board-attrs}]
  (-> (cthf/sample-file :file1)
      (ctho/add-frame :board (merge {:x 100 :y 50 :width 200 :height 100} board-attrs))
      (ctho/add-frame :nested :x 120 :y 60 :width 100 :height 80
                      :parent-label :board)
      (ctho/add-frame :grid :x 130 :y 70 :width 150 :height 50
                      :parent-label :nested :grids square-grid)))

(defn- board-space-objects
  [file]
  (-> file
      (update :data cfbs/data->board-space)
      (cthf/current-page)
      (:objects)))

(defn- move
  [objects id dx dy]
  (update objects id gbs/transform-geometry (gmt/translate-matrix (gpt/point dx dy))))

(defn- get-grid-groups
  [stored cache]
  (frame-grid/get-grid-groups stored (cfpv/page-objects stored)
                              (frame-grid/get-grid-frame-tree stored) cache))

(defn- first-grid-frame
  [result]
  (-> result :groups first :frames first))

(t/deftest a-grid-frame-its-parents-hide-wholly-has-no-clip-area
  ;; A board at (100, 50) of 200x100 holds a frame wholly below it, at
  ;; page (120, 400) of 50x50, one wholly to its right that it overlaps
  ;; in y, at (350, 60), and one inside it, at (120, 60). Of the first
  ;; two grc/clip-rect gives the gap to the board, and the grid's edge
  ;; shows when the gap's edge rounds into the grid.
  (cthi/reset-idmap!)
  (let [stored  (-> (cthf/sample-file :file1)
                    (ctho/add-frame :board :x 100 :y 50 :width 200 :height 100)
                    (ctho/add-frame :below :x 120 :y 400 :width 50 :height 50
                                    :parent-label :board :grids square-grid)
                    (ctho/add-frame :beside :x 350 :y 60 :width 50 :height 50
                                    :parent-label :board :grids square-grid)
                    (ctho/add-frame :inside :x 120 :y 60 :width 50 :height 50
                                    :parent-label :board :grids square-grid)
                    (board-space-objects))
        objects (cfpv/page-objects stored)
        page    (fn [label]
                  (:clip (frame-grid/get-grid-frame stored objects (cthi/id label))))
        local   (->> (get-grid-groups stored nil) :groups first :frames
                     (d/index-by #(get-in % [:frame :id])))]
    (t/is (nil? (page :below)))
    (t/is (nil? (page :beside)))
    (t/is (mth/close? 50 (:width (page :inside))))
    (t/testing "in the space of the board too"
      (t/is (= 3 (count local)))
      (t/is (nil? (get-in local [(cthi/id :below) :clip])))
      (t/is (nil? (get-in local [(cthi/id :beside) :clip])))
      (t/is (mth/close? 50 (get-in local [(cthi/id :inside) :clip :width]))))))

(t/deftest a-grid-frame-that-only-touches-a-clipping-board-has-no-clip-area
  ;; A board at page (0.1, 0) of 400x400 holds a clipping board at
  ;; (100.3, 10) of 120.1x100, which holds a frame flush with its right
  ;; edge and one flush with its bottom edge. In the space of the outer
  ;; board the right edges come 3e-14 apart and overlap, and of rects
  ;; that touch or overlap that little grc/clip-rect gives a clip 0.01
  ;; wide, outside the clipping board.
  (cthi/reset-idmap!)
  (let [stored  (-> (cthf/sample-file :file1)
                    (ctho/add-frame :board :x 0.1 :y 0 :width 400 :height 400)
                    (ctho/add-frame :clipper :x 100.3 :y 10 :width 120.1 :height 100
                                    :parent-label :board)
                    (ctho/add-frame :right :x (+ 100.3 120.1) :y 20 :width 50 :height 50
                                    :parent-label :clipper :grids square-grid)
                    (ctho/add-frame :bottom :x 120 :y 110 :width 50 :height 50
                                    :parent-label :clipper :grids square-grid)
                    (board-space-objects))
        objects (cfpv/page-objects stored)
        page    (fn [label]
                  (:clip (frame-grid/get-grid-frame stored objects (cthi/id label))))
        group   (-> (get-grid-groups stored nil) :groups first)
        local   (d/index-by #(get-in % [:frame :id]) (:frames group))]
    (t/is (nil? (page :right)))
    (t/is (nil? (page :bottom)))
    (t/testing "in the space of the board too"
      (t/is (= (cthi/id :board) (:id group)))
      (t/is (= 2 (count local)))
      (t/is (nil? (get-in local [(cthi/id :right) :clip])))
      (t/is (nil? (get-in local [(cthi/id :bottom) :clip]))))))

(defn- grid-markup
  [clip]
  (rds/renderToStaticMarkup
   (mf/element frame-grid/grid-display-frame*
               #js {:frame {:id (uuid/next) :x 0 :y 0 :width 50 :height 50
                            :grids square-grid}
                    :zoom 1
                    :hidden false
                    :clip clip})))

(t/deftest a-grid-frame-without-a-clip-area-draws-an-empty-clip-path
  ;; An empty clip path hides what it clips
  (t/is (some? (re-find #"<clipPath id=\"[^\"]*-grid-clip\"></clipPath>"
                        (grid-markup nil))))
  (t/is (some? (re-find #"<clipPath id=\"[^\"]*-grid-clip\"><rect "
                        (grid-markup (grc/make-rect 0 0 20 20))))))

(t/deftest grid-hiding-is-a-boolean
  ;; grid-display-frame* compares :hidden with its last value, and nil
  ;; and false differ
  (let [frame  {:id (uuid/next)}
        parent (uuid/next)
        other  #{(uuid/next)}]
    (t/is (false? (#'frame-grid/hidden? nil frame [parent])))
    (t/is (false? (#'frame-grid/hidden? other frame [parent])))
    (t/is (true? (#'frame-grid/hidden? #{parent} frame [parent])))
    (t/is (false? (#'frame-grid/group-hidden? other {:id (uuid/next) :above [parent]})))
    (t/is (true? (#'frame-grid/group-hidden? #{parent} {:id (uuid/next) :above [parent]})))))

(t/deftest the-grid-frame-tree-tells-the-board-a-frame-is-in
  (cthi/reset-idmap!)
  (let [objects (:objects (cthf/current-page (nested-grid-file)))]
    (t/is (= [{:id     (cthi/id :grid)
               :top-id (cthi/id :board)
               :below  [(cthi/id :nested)]
               :above  []}]
             (frame-grid/get-grid-frame-tree objects)))))

(t/deftest the-grids-of-a-board-hide-when-a-group-above-it-moves
  (cthi/reset-idmap!)
  (let [stored  (-> (cthf/sample-file :file1)
                    (ctho/add-group :group :x 100 :y 50 :width 200 :height 100)
                    (ctho/add-frame :board :x 100 :y 50 :width 200 :height 100
                                    :parent-label :group)
                    (ctho/add-frame :grid :x 130 :y 70 :width 50 :height 50
                                    :parent-label :board :grids square-grid)
                    (board-space-objects))
        group   (-> (get-grid-groups stored nil) :groups first)
        hidden? (fn [transforming]
                  (boolean (#'frame-grid/group-hidden? transforming group)))]
    (t/is (= (cthi/id :board) (:id group)))
    (t/is (= [(cthi/id :group)] (:above group)))
    (t/is (hidden? #{(cthi/id :group)}))
    (t/is (hidden? #{(cthi/id :board)}))
    (t/is (not (hidden? #{(cthi/id :grid)})))
    (t/is (not (hidden? nil)))))

(t/deftest grid-frames-in-a-board-render-in-its-space
  (cthi/reset-idmap!)
  (let [stored  (board-space-objects (nested-grid-file))
        objects (cfpv/page-objects stored)
        id      (cthi/id :grid)
        page    (frame-grid/get-grid-frame stored objects id)
        result  (get-grid-groups stored nil)
        group   (-> result :groups first)
        local   (first-grid-frame result)]
    (t/is (= 1 (count (:groups result))))
    (t/is (= (cthi/id :board) (:id group)))
    (t/is (mth/close? 100 (:x group)))
    (t/is (mth/close? 50 (:y group)))
    (t/is (= [(cthi/id :nested)] (:parents local)))
    (t/testing "moved with the group, the frame and its clip are the page ones"
      (t/is (mth/close? (get-in page [:frame :x]) (+ 100 (get-in local [:frame :x]))))
      (t/is (mth/close? (get-in page [:frame :y]) (+ 50 (get-in local [:frame :y]))))
      (t/is (mth/close? (get-in page [:clip :x]) (+ 100 (get-in local [:clip :x]))))
      (t/is (mth/close? (get-in page [:clip :y]) (+ 50 (get-in local [:clip :y]))))
      (t/is (mth/close? 90 (get-in local [:clip :width])))
      (t/is (mth/close? 50 (get-in local [:clip :height]))))
    (t/testing "a move of the board moves the group and keeps the frame"
      (let [result (get-grid-groups (move stored (cthi/id :board) 30 -5) (:cache result))
            group  (-> result :groups first)]
        (t/is (identical? local (first-grid-frame result)))
        (t/is (mth/close? 130 (:x group)))
        (t/is (mth/close? 45 (:y group)))))
    (t/testing "a move of a board under it gives the frame again"
      (let [result (get-grid-groups (move stored (cthi/id :nested) 10 0) (:cache result))
            frame  (first-grid-frame result)]
        (t/is (not (identical? local frame)))
        (t/is (mth/close? (+ 10 (get-in local [:frame :x])) (get-in frame [:frame :x])))))))

(t/deftest a-move-of-a-board-keeps-the-frames-of-its-group
  (cthi/reset-idmap!)
  (let [stored  (board-space-objects (nested-grid-file))
        tree    (frame-grid/get-grid-frame-tree stored)
        groups  (fn [stored cache]
                  (frame-grid/get-grid-groups stored (cfpv/page-objects stored) tree cache))
        result  (groups stored nil)
        frames  (-> result :groups first :frames)]
    (t/testing "a move of the board gives the same frames, moved"
      (let [moved (groups (move stored (cthi/id :board) 30 -5) (:cache result))
            group (-> moved :groups first)]
        (t/is (identical? frames (:frames group)))
        (t/is (mth/close? 130 (:x group)))
        (t/testing "and so does the next one"
          (let [again (groups (move stored (cthi/id :board) 60 0) (:cache moved))]
            (t/is (identical? frames (-> again :groups first :frames)))))))
    (t/testing "a move of a board under it gives the frames again"
      (let [moved (groups (move stored (cthi/id :nested) 10 0) (:cache result))]
        (t/is (not (identical? frames (-> moved :groups first :frames))))
        (t/is (mth/close? (+ 10 (get-in (first frames) [:frame :x]))
                          (get-in (first-grid-frame moved) [:frame :x])))))
    (t/testing "a resize of the board gives the frames again"
      (let [resized (groups (update stored (cthi/id :board) assoc-in [:selrect :width] 250)
                            (:cache result))]
        (t/is (not (identical? frames (-> resized :groups first :frames))))))
    (t/testing "a new tree gives the frames again"
      (let [other (frame-grid/get-grid-groups stored (cfpv/page-objects stored)
                                              (frame-grid/get-grid-frame-tree stored)
                                              (:cache result))]
        (t/is (not (identical? frames (-> other :groups first :frames))))
        (t/is (identical? (first frames) (first-grid-frame other)))))))

(t/deftest a-move-hides-the-grids-of-a-group-only-through-its-frames
  (cthi/reset-idmap!)
  (let [stored (board-space-objects (nested-grid-file))
        group  (-> (get-grid-groups stored nil) :groups first)
        moving #(#'frame-grid/group-transforming % group)]
    (t/is (= #{(cthi/id :grid) (cthi/id :nested)} (:hides group)))
    (t/is (= #{(cthi/id :nested)} (moving #{(cthi/id :nested)})))
    (t/is (= #{(cthi/id :grid)} (moving #{(cthi/id :grid)})))
    (t/is (nil? (moving #{(cthi/id :board)})))
    (t/is (nil? (moving #{(uuid/next)})))
    (t/is (nil? (moving nil)))))

(t/deftest the-grid-frames-of-a-board-share-a-group-in-any-order
  (cthi/reset-idmap!)
  (let [stored  (-> (nested-grid-file)
                    (ctho/add-frame :second :x 140 :y 60 :width 20 :height 20
                                    :parent-label :board :grids square-grid)
                    (ctho/add-frame :other :x 400 :y 50 :width 50 :height 50)
                    (ctho/add-frame :in-other :x 410 :y 60 :width 20 :height 20
                                    :parent-label :other :grids square-grid)
                    (board-space-objects))
        by-id   (d/index-by :id (frame-grid/get-grid-frame-tree stored))
        tree    (mapv (comp by-id cthi/id) [:grid :in-other :second])
        groups  (:groups (frame-grid/get-grid-groups stored (cfpv/page-objects stored) tree nil))]
    (t/is (= [(cthi/id :board) (cthi/id :other)] (mapv :id groups)))
    (t/is (= [(cthi/id :grid) (cthi/id :second)]
             (mapv #(get-in % [:frame :id]) (:frames (first groups)))))))

(t/deftest grid-frames-of-a-page-space-file-render-in-page-space
  (cthi/reset-idmap!)
  (let [objects (:objects (cthf/current-page (nested-grid-file)))
        id      (cthi/id :grid)
        result  (frame-grid/get-grid-groups objects objects
                                            (frame-grid/get-grid-frame-tree objects) nil)]
    (t/is (= [nil] (mapv :id (:groups result))))
    (t/is (= (frame-grid/get-grid-frame objects objects id) (first-grid-frame result)))))

(t/deftest grid-frames-in-a-rotated-board-render-in-page-space
  (cthi/reset-idmap!)
  (let [stored  (board-space-objects
                 (nested-grid-file :rotation 30
                                   :transform (gmt/rotate-matrix 30)
                                   :transform-inverse (gmt/rotate-matrix -30)))
        objects (cfpv/page-objects stored)
        id      (cthi/id :grid)
        result  (get-grid-groups stored nil)]
    (t/is (= [nil] (mapv :id (:groups result))))
    (t/is (= (frame-grid/get-grid-frame stored objects id) (first-grid-frame result)))))
