;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS SUBSIDIARY SL

(ns frontend-tests.logic.board-space-move-test
  "Covers the commit of a gesture on board-space data: board contents
   follow their board, so moving or rotating a board writes the board
   only."
  (:require
   [app.common.files.board-space :as cfbs]
   [app.common.geom.point :as gpt]
   [app.common.math :as mth]
   [app.common.test-helpers.compositions :as ctho]
   [app.common.test-helpers.files :as cthf]
   [app.common.test-helpers.ids-map :as cthi]
   [app.common.test-helpers.shapes :as cths]
   [app.common.types.modifiers :as ctm]
   [app.main.data.workspace.modifiers :as dwm]
   [app.render-wasm.api :as wasm.api]
   [cljs.test :as t :include-macros true]
   [frontend-tests.helpers.state :as ths]
   [frontend-tests.helpers.wasm :as thw]))

(def ^:private captured-kinds
  "The entry kinds of every `wasm.api/propagate-modifiers` call."
  (atom []))

(defn- install-capturing-spy
  "Records the entry kinds of every propagation and returns the entries'
   own transforms. Must run after `thw/setup-wasm-mocks!` so teardown
   restores the real implementation."
  []
  (set! wasm.api/propagate-modifiers
        (fn [entries _snap-pixel? _snap-ignore-axis]
          (swap! captured-kinds conj (mapv (comp :kind second) entries))
          (into []
                (map (fn [[id data]] [id (:transform data)]))
                entries))))

(t/use-fixtures :each
  {:before (fn []
             (cthi/reset-idmap!)
             (reset! captured-kinds [])
             (thw/setup-wasm-mocks!)
             (install-capturing-spy))
   :after  (fn []
             (thw/teardown-wasm-mocks!))})

(defn- board-space-file
  "A board holding a rect and a group with a rect, converted to board
   space."
  []
  (-> (cthf/sample-file :file1)
      (ctho/add-frame :board :x 10 :y 20 :width 200 :height 100)
      (ctho/add-rect :rect1 :x 30 :y 40 :width 50 :height 20 :parent-label :board)
      (ctho/add-group :group1 :x 100 :y 60 :width 20 :height 20 :parent-label :board)
      (ctho/add-rect :rect2 :x 100 :y 60 :width 20 :height 20 :parent-label :group1)
      (update :data cfbs/data->board-space)))

(defn- disable-pixel-grid
  "The test store starts with pixel snapping on, as the default layout
  has it."
  []
  (fn [state]
    (update state :workspace-layout disj :snap-pixel-grid)))

(t/deftest moving-a-board-writes-the-board-only
  (t/async
    done
    (let [file       (board-space-file)
          store      (ths/setup-store file)
          board      (cths/get-shape file :board)
          rect       (cths/get-shape file :rect1)
          modif-tree (dwm/create-modif-tree [(:id board)]
                                            (ctm/move-modifiers (gpt/point 5 3)))
          events     [(dwm/apply-wasm-modifiers modif-tree)]]
      (ths/run-store
       store done events
       (fn [new-state]
         (let [file' (ths/get-file-from-state new-state)]
           (t/is (= [[:parent]] @captured-kinds) "render-wasm snaps the board only")
           (t/is (mth/close? 15 (:x (cths/get-shape file' :board))))
           (t/is (identical? rect (cths/get-shape file' :rect1))
                 "the board's contents keep their stored geometry")))))))

(t/deftest moving-a-board-without-pixel-snapping-writes-the-board-only
  (t/async
    done
    (let [file       (board-space-file)
          store      (ths/setup-store file)
          board      (cths/get-shape file :board)
          rect       (cths/get-shape file :rect1)
          modif-tree (dwm/create-modif-tree [(:id board)]
                                            (ctm/move-modifiers (gpt/point 5 3)))
          events     [(disable-pixel-grid)
                      (dwm/apply-wasm-modifiers modif-tree)]]
      (ths/run-store
       store done events
       (fn [new-state]
         (let [file' (ths/get-file-from-state new-state)]
           (t/is (= [] @captured-kinds) "nothing snaps in render-wasm")
           (t/is (mth/close? 15 (:x (cths/get-shape file' :board))))
           (t/is (identical? rect (cths/get-shape file' :rect1))
                 "the board's contents keep their stored geometry")))))))

(t/deftest moving-a-group-in-a-board-writes-its-members
  (t/async
    done
    (let [file       (board-space-file)
          store      (ths/setup-store file)
          group      (cths/get-shape file :group1)
          rect       (cths/get-shape file :rect2)
          modif-tree (dwm/create-modif-tree [(:id group)]
                                            (ctm/move-modifiers (gpt/point 5 3)))
          events     [(dwm/apply-wasm-modifiers modif-tree)]]
      (ths/run-store
       store done events
       (fn [new-state]
         (let [file'  (ths/get-file-from-state new-state)
               group' (cths/get-shape file' :group1)
               rect'  (cths/get-shape file' :rect2)]
           (t/is (mth/close? (+ 5 (:x group)) (:x group')))
           (t/is (mth/close? (+ 3 (:y rect)) (:y rect')))))))))

(t/deftest moving-a-group-in-a-board-without-pixel-snapping-writes-its-members
  (t/async
    done
    (let [file       (board-space-file)
          store      (ths/setup-store file)
          group      (cths/get-shape file :group1)
          rect       (cths/get-shape file :rect2)
          other      (cths/get-shape file :rect1)
          modif-tree (dwm/create-modif-tree [(:id group)]
                                            (ctm/move-modifiers (gpt/point 5 3)))
          events     [(disable-pixel-grid)
                      (dwm/apply-wasm-modifiers modif-tree)]]
      (ths/run-store
       store done events
       (fn [new-state]
         (let [file'  (ths/get-file-from-state new-state)
               group' (cths/get-shape file' :group1)
               rect'  (cths/get-shape file' :rect2)]
           (t/is (mth/close? (+ 5 (:x group)) (:x group')))
           (t/is (mth/close? (+ 3 (:y rect)) (:y rect')))
           (t/is (identical? other (cths/get-shape file' :rect1))
                 "shapes outside the group keep their stored geometry")))))))

(t/deftest rotating-a-board-keeps-the-labels-of-its-contents
  ;; The contents follow the board in its own space: their stored
  ;; rotation stays, and the page view adds the board's.
  (t/async
    done
    (let [file       (board-space-file)
          store      (ths/setup-store file)
          board      (cths/get-shape file :board)
          rect       (cths/get-shape file :rect1)
          modif-tree (dwm/create-modif-tree [(:id board)]
                                            (ctm/rotation-modifiers board (gpt/point 110 70) 30))
          events     [(dwm/apply-wasm-modifiers modif-tree)]]
      (ths/run-store
       store done events
       (fn [new-state]
         (let [file' (ths/get-file-from-state new-state)]
           (t/is (mth/close? 30 (:rotation (cths/get-shape file' :board))))
           (t/is (identical? rect (cths/get-shape file' :rect1)))))))))

(t/deftest rotating-a-group-in-a-board-rotates-the-labels-of-its-members
  (t/async
    done
    (let [file       (board-space-file)
          store      (ths/setup-store file)
          group      (cths/get-shape file :group1)
          modif-tree (dwm/create-modif-tree [(:id group)]
                                            (ctm/rotation-modifiers group (gpt/point 110 70) 30))
          events     [(dwm/apply-wasm-modifiers modif-tree)]]
      (ths/run-store
       store done events
       (fn [new-state]
         (let [file' (ths/get-file-from-state new-state)]
           (t/is (mth/close? 30 (:rotation (cths/get-shape file' :rect2))))))))))
