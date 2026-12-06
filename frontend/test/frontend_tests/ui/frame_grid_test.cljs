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
   [app.common.data :as d]
   [app.common.files.board-space :as cfbs]
   [app.common.files.page-view :as cfpv]
   [app.common.geom.board-space :as gbs]
   [app.common.geom.matrix :as gmt]
   [app.common.geom.point :as gpt]
   [app.common.math :as mth]
   [app.common.test-helpers.compositions :as ctho]
   [app.common.test-helpers.files :as cthf]
   [app.common.test-helpers.ids-map :as cthi]
   [app.common.uuid :as uuid]
   [app.main.ui.workspace.viewport.frame-grid :as frame-grid]
   [cljs.test :as t :include-macros true]))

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
