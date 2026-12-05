;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS SUBSIDIARY SL

(ns frontend-tests.ui.frame-grid-test
  "The viewport draws the grids of the frames that show one. Those frames
  are found in the stored objects, without page geometry."
  (:require
   [app.common.files.board-space :as cfbs]
   [app.common.files.page-view :as cfpv]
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
