;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS SUBSIDIARY SL

(ns frontend-tests.logic.drag-into-board-test
  "Tests for the board a dragged shape drops into (`dwt/start-move`)."
  (:require
   [app.common.data :as d]
   [app.common.geom.point :as gpt]
   [app.common.test-helpers.compositions :as ctho]
   [app.common.test-helpers.files :as cthf]
   [app.common.test-helpers.ids-map :as cthi]
   [app.common.test-helpers.shapes :as cths]
   [app.common.uuid :as uuid]
   [app.main.data.workspace.transforms :as dwt]
   [app.main.snap :as snap]
   [app.main.streams :as ms]
   [beicon.v2.core :as rx]
   [cljs.test :as t :include-macros true]
   [frontend-tests.helpers.async :as async]
   [frontend-tests.helpers.mock :as mock]
   [frontend-tests.helpers.state :as ths]
   [potok.v2.core :as ptk]))

(t/use-fixtures :each {:before cthi/reset-idmap!})

(defn- make-file
  "Board :outer holds board :inner; :rect1 sits outside both."
  []
  (-> (cthf/sample-file :file1)
      (ctho/add-frame :outer :x 200 :y 200 :width 400 :height 400)
      (ctho/add-frame :inner :x 300 :y 300 :width 100 :height 100 :parent-label :outer)
      (ctho/add-rect :rect1 :x 100 :y 100 :width 50 :height 50)))

(defn- ^:async drag
  "Drags the shape labelled `label` of `file` from `from` to `to` and stops
  the drag there. Resolves to the file after the drag."
  [file label from to]
  (let [shape (cths/get-shape file label)
        store (ths/setup-store file {:renderer :svg})]
    (await
     (mock/with-mocks*
       ;; Called with seven arguments, more than a stub forwards
       {snap/closest-snap-move     (fn [& _] (rx/of (gpt/point 0 0)))
        snap/closest-snap-point    (fn [& _] (rx/of (gpt/point 0 0)))
        ;; Moves a DOM node the tests lack
        dwt/set-ghost-displacement (mock/stub (fn [_] (ptk/data-event ::ghost-moved)))}
       (try
         (rx/push! ms/mouse-position from)
         (ptk/emit! store
                    #(assoc-in % [:workspace-local :selected] (d/ordered-set (:id shape)))
                    (dwt/start-move from [(:id shape)]))
         (rx/push! ms/mouse-position to)
         (await (async/wait-for-store store #(seq (:workspace-modifiers @store)) "the drag shows a preview"))
         (ptk/emit! store :interrupt)
         (await (async/settle))
         (finally
           (rx/push! ms/mouse-position nil)))))
    (ths/get-file-from-state @store)))

;; Scenario: the user drags a shape over a board nested in another board.
;; Proves: the shape drops into the deepest board under the pointer.
(t/deftest ^:async a-dragged-shape-drops-into-the-deepest-board
  (let [file  (make-file)
        after (await (drag file :rect1 (gpt/point 120 120) (gpt/point 340 340)))]
    (t/is (= (cthi/id :inner) (:parent-id (cths/get-shape after :rect1))))))

;; Scenario: the user drags a shape over a part of a board outside its
;; nested board. Proves: the shape drops into the board itself.
(t/deftest ^:async a-dragged-shape-drops-into-the-board-under-the-pointer
  (let [file  (make-file)
        after (await (drag file :rect1 (gpt/point 120 120) (gpt/point 520 520)))]
    (t/is (= (cthi/id :outer) (:parent-id (cths/get-shape after :rect1))))))

;; Scenario: the user drags a board so that the pointer ends over its own
;; nested board. Proves: a board never drops into itself or its children.
(t/deftest ^:async a-dragged-board-does-not-drop-into-its-children
  (let [file  (make-file)
        after (await (drag file :outer (gpt/point 320 320) (gpt/point 340 340)))]
    (t/is (= uuid/zero (:parent-id (cths/get-shape after :outer))))
    (t/is (= (cthi/id :outer) (:parent-id (cths/get-shape after :inner))))))
