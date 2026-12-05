;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS SUBSIDIARY SL

(ns frontend-tests.logic.board-space-file-data-test
  "Covers the file data of a board-space file: it reads as stored, its
   pages read with page geometry, and the events that take shapes from
   the stored data keep their geometry."
  (:require
   [app.common.files.board-space :as cfbs]
   [app.common.files.page-view :as cfpv]
   [app.common.geom.shapes :as gsh]
   [app.common.test-helpers.components :as cthc]
   [app.common.test-helpers.compositions :as ctho]
   [app.common.test-helpers.files :as cthf]
   [app.common.test-helpers.ids-map :as cthi]
   [app.common.types.modifiers :as ctm]
   [app.main.data.helpers :as dsh]
   [app.main.data.workspace.libraries :as dwl]
   [cljs.test :as t :include-macros true]
   [frontend-tests.helpers.state :as ths]
   [frontend-tests.helpers.wasm :as thw]))

(t/use-fixtures :each
  {:before (fn []
             (cthi/reset-idmap!)
             (thw/setup-wasm-mocks!))
   :after  thw/teardown-wasm-mocks!})

(defn- setup-file
  "A board off the origin holding the main of a component with a child,
   stored in board space."
  []
  (-> (cthf/sample-file :file1)
      (ctho/add-frame :board :x 100 :y 50 :width 400 :height 300)
      (ctho/add-frame :main-1 :x 250 :y 150 :width 60 :height 40 :parent-label :board)
      (ctho/add-rect :main-child-1 :x 260 :y 160 :width 20 :height 10 :parent-label :main-1)
      (cthc/make-component :component-1 :main-1)
      (update :data cfbs/data->board-space)))

(defn- turn-board
  "Turns the board of a board-space `file` `angle` degrees around its
   centre. Its contents follow it as stored."
  [file angle]
  (let [page-id (cthf/current-page-id file)]
    (update-in file [:data :pages-index page-id :objects (cthi/id :board)]
               #(gsh/transform-shape % (ctm/rotation-modifiers % (gsh/shape->center %) angle)))))

(defn- get-geometry
  [objects label]
  (-> (get objects (cthi/id label))
      (select-keys [:x :y :width :height :rotation :selrect :points :transform :transform-inverse])))

(t/deftest file-data-reads-as-stored
  (let [file  (setup-file)
        state @(ths/setup-store file)]
    (t/is (identical? (:data file) (dsh/lookup-file-data state)))))

(t/deftest page-objects-read-with-page-geometry
  (let [file    (setup-file)
        state   @(ths/setup-store file)
        objects (dsh/lookup-page-objects state)]
    (t/is (cfpv/page-objects? objects))
    (t/is (= 260 (:x (get objects (cthi/id :main-child-1)))))
    (t/is (= 160 (:y (get objects (cthi/id :main-child-1)))))))

(defn- check-restored-geometry
  "Deletes the component of board-space `file` and restores it, and
   checks that its shapes come back with the geometry they had."
  [file done]
  (let [component-id (cthi/id :component-1)
        page-id      (cthf/current-page-id file)
        objects      (get-in file [:data :pages-index page-id :objects])
        store        (ths/setup-store file)
        events       [(dwl/delete-component {:id component-id})
                      (dwl/restore-component (:id file) component-id)]]
    (ths/run-store
     store done events
     (fn [new-state]
       (let [objects' (dsh/lookup-stored-page-objects new-state)]
         (t/is (= (get-geometry objects :main-1) (get-geometry objects' :main-1))
               "the main comes back with its stored geometry")
         (t/is (= (get-geometry objects :main-child-1) (get-geometry objects' :main-child-1))
               "its child comes back with its stored geometry"))))))

(t/deftest restoring-a-component-keeps-board-space-geometry
  (t/async
    done
    (check-restored-geometry (setup-file) done)))

(t/deftest restoring-a-component-keeps-board-space-geometry-in-a-turned-board
  (t/async
    done
    (check-restored-geometry (turn-board (setup-file) 30) done)))
