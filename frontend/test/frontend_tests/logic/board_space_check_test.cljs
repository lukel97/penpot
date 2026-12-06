;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS SUBSIDIARY SL

(ns frontend-tests.logic.board-space-check-test
  "Covers the debug check that a board-space file stays equal to its
   page-space form after each commit: correct gestures, their undo and
   their redo leave no mismatch, and an error on the board-space side
   is reported."
  (:require
   [app.common.data :as d]
   [app.common.files.board-space :as cfbs]
   [app.common.files.changes-builder :as pcb]
   [app.common.files.helpers :as cfh]
   [app.common.files.page-view :as cfpv]
   [app.common.geom.point :as gpt]
   [app.common.geom.shapes :as gsh]
   [app.common.test-helpers.compositions :as ctho]
   [app.common.test-helpers.files :as cthf]
   [app.common.test-helpers.ids-map :as cthi]
   [app.common.types.modifiers :as ctm]
   [app.main.data.board-space-check :as dbsc]
   [app.main.data.changes :as dch]
   [app.main.data.workspace.modifiers :as dwm]
   [app.main.data.workspace.transforms :as dwt]
   [app.main.data.workspace.undo :as dwu]
   [app.render-wasm.api :as wasm.api]
   [beicon.v2.core :as rx]
   [cljs.test :as t :include-macros true]
   [frontend-tests.helpers.async :as async]
   [frontend-tests.helpers.state :as ths]
   [frontend-tests.helpers.wasm :as thw]
   [potok.v2.core :as ptk]))

(def ^:private originals
  "Board-space functions a test replaces to break the board-space side."
  {:page-transforms->board cfbs/page-transforms->board
   :get-rebase-matrix      cfbs/get-rebase-matrix})

(defn- restore-board-space
  []
  (set! cfbs/page-transforms->board (:page-transforms->board originals))
  (set! cfbs/get-rebase-matrix (:get-rebase-matrix originals)))

(t/use-fixtures :each
  {:before (fn []
             (cthi/reset-idmap!)
             (thw/setup-wasm-mocks!)
             (set! pcb/*record-page-replay* true))
   :after  (fn []
             (set! pcb/*record-page-replay* false)
             (restore-board-space)
             (thw/teardown-wasm-mocks!))})

(defn- rotate-board
  "Rotates board `label` of a board-space `file`: its contents follow."
  [file label angle]
  (let [page-id (cthf/current-page-id file)
        id      (cthi/id label)]
    (update-in file [:data :pages-index page-id :objects id]
               (fn [board]
                 (gsh/transform-shape board (ctm/rotation-modifiers board (gsh/shape->center board) angle))))))

(defn- board-space-file
  "A board rotated 30 degrees holding a rect and a nested board with a
   rect, and a rect on the root, stored in board space."
  []
  (-> (cthf/sample-file :file1)
      (ctho/add-frame :board :x 100 :y 100 :width 400 :height 300)
      (ctho/add-rect :rect1 :x 120 :y 130 :width 50 :height 20 :parent-label :board)
      (ctho/add-frame :nested :x 250 :y 200 :width 120 :height 80 :parent-label :board)
      (ctho/add-rect :rect2 :x 260 :y 210 :width 20 :height 20 :parent-label :nested)
      (ctho/add-rect :top :x 600 :y 50 :width 30 :height 30)
      (update :data cfbs/data->board-space)
      (rotate-board :board 30)))

(defn- page-shape
  "Shape `label` of `file` with page-space geometry."
  [file label]
  (let [page-id (cthf/current-page-id file)]
    (get (cfpv/page-objects (get-in file [:data :pages-index page-id :objects]))
         (cthi/id label))))

(defn- run-check
  "Runs `events` on a store of `file` and calls `check` with the
   counters of the board-space check."
  [done file events check]
  (let [store (ths/setup-store file)]
    (ths/run-store store done events
                   (fn [state]
                     (check (dbsc/get-counters state))))))

(defn- move-event
  [label dx dy]
  (dwm/apply-wasm-modifiers
   (dwm/create-modif-tree [(cthi/id label)] (ctm/move-modifiers (gpt/point dx dy)))))

(defn- rotate-event
  [file label angle]
  (let [shape (page-shape file label)]
    (dwm/apply-wasm-modifiers
     (dwm/create-modif-tree [(:id shape)]
                            (ctm/rotation-modifiers shape (gsh/shape->center shape) angle)))))

(defn- resize-event
  [file label width height]
  (let [shape (page-shape file label)]
    (dwm/apply-wasm-modifiers
     (dwm/create-modif-tree [(:id shape)] (ctm/change-size shape width height)))))

(defn- rigid-propagation
  "A `wasm.api/propagate-modifiers` for `file` that gives the contents of
   each shape the shape's transform, as render-wasm does for a rotation.
   The mock of `thw/setup-wasm-mocks!` transforms the shape alone."
  [file]
  (let [page-id (cthf/current-page-id file)
        objects (cfpv/page-objects (get-in file [:data :pages-index page-id :objects]))]
    (fn [entries _ _]
      (into []
            (mapcat (fn [[id data]]
                      (map #(d/vec2 % (:transform data))
                           (cfh/get-children-ids-with-self objects id))))
            entries))))

(defn- record-undo
  "Adds the undo entry of each commit on `store` to its undo history, as
   the workspace does once it is initialized. Returns the subscription."
  [store]
  (->> (ptk/input-stream store)
       (rx/filter dch/commit?)
       (rx/map deref)
       (rx/filter #(and (:save-undo? %) (seq (:undo-changes %))))
       (rx/subs! (fn [{:keys [undo-changes redo-changes undo-group tags stack-undo?
                              selected-before translation?]}]
                   (ptk/emit! store (dwu/append-undo {:undo-changes undo-changes
                                                      :redo-changes redo-changes
                                                      :undo-group undo-group
                                                      :tags tags
                                                      :selected-before selected-before
                                                      :translation (boolean translation?)}
                                                     stack-undo?))))))

(defn- ^:async emit-in-turn
  "Emits `events` on `store` one at a time, each once the one before is
   in the undo history."
  [store events]
  (when-let [event (first events)]
    (let [history (:workspace-undo @store)]
      (ptk/emit! store event)
      (await (async/wait-for-store
              store
              #(let [history' (:workspace-undo @store)]
                 (and (not (identical? history history'))
                      (nil? (:transaction history'))))
              "the undo history of the event"))
      (await (emit-in-turn store (rest events))))))

(defn- passed?
  "The counters of a check that compared commits and found nothing."
  [{:keys [checks resyncs mismatches]}]
  (and (pos? checks) (zero? resyncs) (zero? mismatches)))

;; --- Correct gestures keep both forms equal

(t/deftest moving-a-board-keeps-both-forms-equal
  (t/async
    done
    (let [file (board-space-file)]
      (run-check done file [(move-event :board 5 3)]
                 (fn [counters]
                   (t/is (passed? counters) (pr-str counters)))))))

(t/deftest moving-a-nested-board-keeps-both-forms-equal
  (t/async
    done
    (let [file (board-space-file)]
      (run-check done file [(move-event :nested -7 11)]
                 (fn [counters]
                   (t/is (passed? counters) (pr-str counters)))))))

(t/deftest reparenting-into-a-rotated-board-keeps-both-forms-equal
  (t/async
    done
    (let [file (board-space-file)]
      (run-check done file [(dwt/move-shapes-to-frame [(cthi/id :top)] (cthi/id :board) nil nil)]
                 (fn [counters]
                   (t/is (passed? counters) (pr-str counters)))))))

(t/deftest rotating-a-shape-in-a-rotated-board-keeps-both-forms-equal
  (t/async
    done
    (let [file (board-space-file)]
      (run-check done file [(rotate-event file :rect1 45)]
                 (fn [counters]
                   (t/is (passed? counters) (pr-str counters)))))))

(t/deftest resizing-a-shape-in-a-nested-board-keeps-both-forms-equal
  (t/async
    done
    (let [file (board-space-file)]
      (run-check done file [(resize-event file :rect2 40 10)]
                 (fn [counters]
                   (t/is (passed? counters) (pr-str counters)))))))

(t/deftest rotating-a-board-keeps-both-forms-equal
  ;; Page space turns the board's contents with it, board space only
  ;; changes the board's space
  (t/async
    done
    (let [file (board-space-file)]
      (set! wasm.api/propagate-modifiers (rigid-propagation file))
      (run-check done file [(rotate-event file :board 20)]
                 (fn [counters]
                   (t/is (passed? counters) (pr-str counters)))))))

(t/deftest ^:async undoing-and-redoing-gestures-keeps-both-forms-equal
  (let [file         (board-space-file)
        store        (ths/setup-store file)
        subscription (record-undo store)]
    (await (emit-in-turn store [(move-event :board 5 3) dwu/undo dwu/redo
                                (rotate-event file :rect1 45) dwu/undo]))
    (await (async/wait-for-store store #(= 5 (:checks (dbsc/get-counters @store)))
                                 "the check of each commit"))
    (rx/dispose! subscription)
    (t/is (= {:checks 5 :resyncs 0 :mismatches 0} (dbsc/get-counters @store)))))

;; --- What the check skips

(t/deftest an-unrecorded-geometry-write-resyncs-instead-of-comparing
  (t/async
    done
    (let [file  (board-space-file)
          page  (cthf/current-page-id file)
          id    (cthi/id :rect1)
          write (dch/commit-changes
                 {:redo-changes [{:type :mod-obj :page-id page :id id
                                  :operations [{:type :set :attr :x :val 0}]}]
                  :undo-changes []
                  :save-undo? false})]
      (run-check done file [write]
                 (fn [counters]
                   (t/is (= {:checks 0 :resyncs 1 :mismatches 0} counters)))))))

(t/deftest the-check-is-off-unless-the-option-is-on
  (t/async
    done
    (set! pcb/*record-page-replay* false)
    (let [file  (board-space-file)
          store (ths/setup-store file)]
      (ths/run-store store done [(move-event :board 5 3)]
                     (fn [state]
                       (t/is (nil? (:board-space-check state))))))))

;; --- Errors on the board-space side are reported

(t/deftest a-gesture-written-in-page-space-is-reported
  (t/async
    done
    ;; The drop writes the page-space transforms to the stored shapes
    (set! cfbs/page-transforms->board (fn [_ transforms] transforms))
    (let [file (board-space-file)]
      (run-check done file [(move-event :rect1 5 3)]
                 (fn [{:keys [mismatches]}]
                   (t/is (pos? mismatches)))))))

(t/deftest a-skipped-rebase-of-a-reparented-shape-is-reported
  (t/async
    done
    ;; `:mov-objects` keeps the stored geometry of the moved shape
    (set! cfbs/get-rebase-matrix (constantly nil))
    (let [file (board-space-file)]
      (run-check done file [(dwt/move-shapes-to-frame [(cthi/id :top)] (cthi/id :board) nil nil)]
                 (fn [{:keys [mismatches]}]
                   (t/is (pos? mismatches)))))))
