;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS SUBSIDIARY SL

(ns frontend-tests.logic.board-space-gesture-test
  "Covers the labels and touched flags a gesture dropped on board-space
   data writes: each test runs the same gesture on a page-space store
   and on a board-space store of the same file, and compares the
   rotation, the flips and the touched flags of every shape on the
   page."
  (:require
   [app.common.data :as d]
   [app.common.files.board-space :as cfbs]
   [app.common.files.helpers :as cfh]
   [app.common.files.page-view :as cfpv]
   [app.common.geom.matrix :as gmt]
   [app.common.geom.point :as gpt]
   [app.common.geom.shapes :as gsh]
   [app.common.math :as mth]
   [app.common.test-helpers.components :as cthc]
   [app.common.test-helpers.compositions :as ctho]
   [app.common.test-helpers.files :as cthf]
   [app.common.test-helpers.ids-map :as cthi]
   [app.common.types.modifiers :as ctm]
   [app.main.data.workspace.modifiers :as dwm]
   [app.render-wasm.api :as wasm.api]
   [cljs.test :as t :include-macros true]
   [frontend-tests.helpers.state :as ths]
   [frontend-tests.helpers.wasm :as thw]))

(t/use-fixtures :each
  {:before (fn []
             (cthi/reset-idmap!)
             (thw/setup-wasm-mocks!))
   :after  thw/teardown-wasm-mocks!})

;; --- Files

(defn- transform-board
  "Applies `modifiers`, a function of the board, to board `label` of a
  board-space `file`: its contents follow it as stored."
  [file label modifiers]
  (let [page-id (cthf/current-page-id file)]
    (update-in file [:data :pages-index page-id :objects (cthi/id label)]
               (fn [board]
                 (gsh/transform-shape board (modifiers board))))))

(defn- turn-board
  [file label angle]
  (transform-board file label #(ctm/rotation-modifiers % (gsh/shape->center %) angle)))

(defn- flip-board
  [file label]
  (transform-board file label #(ctm/resize-modifiers (gpt/point 1.0 -1.0) (gsh/shape->center %))))

(defn- board-file
  "A board holding a rect and a nested board with a rect, and a rect on
  the root, stored in board space."
  []
  (-> (cthf/sample-file :file1)
      (ctho/add-frame :board :x 100 :y 100 :width 400 :height 300)
      (ctho/add-rect :rect1 :x 120 :y 130 :width 50 :height 20 :parent-label :board)
      (ctho/add-frame :nested :x 250 :y 200 :width 120 :height 80 :parent-label :board)
      (ctho/add-rect :rect2 :x 260 :y 210 :width 20 :height 20 :parent-label :nested)
      (ctho/add-rect :top :x 600 :y 50 :width 30 :height 30)
      (update :data cfbs/data->board-space)))

(defn- turn-shape
  "Turns shape `label` of a page-space `file` and its contents by
  `angle` degrees about the shape's centre."
  [file label angle]
  (let [page-id (cthf/current-page-id file)
        objects (get-in file [:data :pages-index page-id :objects])
        center  (gsh/shape->center (get objects (cthi/id label)))]
    (update-in file [:data :pages-index page-id :objects]
               (fn [objects]
                 (reduce (fn [objects id]
                           (update objects id #(gsh/transform-shape % (ctm/rotation-modifiers % center angle))))
                         objects
                         (cfh/get-children-ids-with-self objects (cthi/id label)))))))

(defn- group-board-file
  "A board holding a plain group of two rects, turned 10 degrees, and a
  nested board holding another plain group, stored in board space."
  []
  (-> (cthf/sample-file :file1)
      (ctho/add-frame :board :x 100 :y 100 :width 400 :height 300)
      (ctho/add-group :group :x 120 :y 130 :width 80 :height 40 :parent-label :board)
      (ctho/add-rect :part-a :x 120 :y 130 :width 30 :height 20 :parent-label :group)
      (ctho/add-rect :part-b :x 160 :y 150 :width 40 :height 20 :parent-label :group)
      (turn-shape :group 10)
      (ctho/add-frame :nested :x 250 :y 200 :width 120 :height 80 :parent-label :board)
      (ctho/add-group :inner-group :x 260 :y 210 :width 40 :height 30 :parent-label :nested)
      (ctho/add-rect :part-c :x 260 :y 210 :width 40 :height 30 :parent-label :inner-group)
      (update :data cfbs/data->board-space)))

(defn- copy-board-file
  "A board holding a copy of a component, stored in board space."
  []
  (-> (cthf/sample-file :file1)
      (ctho/add-frame :board :x 100 :y 100 :width 400 :height 300)
      (ctho/add-simple-component :component :main-root :main-child)
      (cthc/instantiate-component :component :copy-root :parent-label :board)
      (update :data cfbs/data->board-space)))

;; --- Gestures

(defn- page-objects
  "The objects of the current page of `file`, read with page geometry:
  converted for a board-space file, as stored for a page-space one."
  [file]
  (let [page-id (cthf/current-page-id file)]
    (get-in (cfpv/page-data (:data file)) [:pages-index page-id :objects])))

(defn- page-shape
  [file label]
  (get (page-objects file) (cthi/id label)))

(defn- rigid-propagation
  "A `wasm.api/propagate-modifiers` for `file` that gives the contents of
  each shape the shape's transform, as render-wasm does for a turn or a
  flip; the mock of `thw/setup-wasm-mocks!` transforms the shape alone.
  Deeper entries win. With `nudged`, the label of a shape, that shape
  also moves by a thousandth of a pixel, as render-wasm's float32
  transforms can move a shape."
  ([file]
   (rigid-propagation file nil))
  ([file nudged]
   (let [objects (page-objects file)
         nudge   (gmt/translate-matrix (gpt/point 1e-3 0))
         depth   (fn [[id _]] (count (cfh/get-parent-ids objects id)))]
     (fn [entries _ _]
       (into []
             (mapcat (fn [[id data]]
                       (map (fn [child-id]
                              (d/vec2 child-id
                                      (cond->> (:transform data)
                                        (and (some? nudged) (= child-id (cthi/id nudged)))
                                        (gmt/multiply nudge))))
                            (cfh/get-children-ids-with-self objects id))))
             (sort-by depth entries))))))

(defn- turn-event
  [file label angle & {:as params}]
  (let [shape (page-shape file label)]
    (dwm/apply-wasm-modifiers
     (dwm/create-modif-tree [(:id shape)]
                            (ctm/rotation-modifiers shape (gsh/shape->center shape) angle))
     params)))

(defn- flip-event
  "Flips shape `label` about its centre on the page: vertically, as
  `dwt/flip-vertical-selected` does, or horizontally with `:x`."
  [file label axis]
  (let [shape (page-shape file label)
        scale (if (= :x axis) (gpt/point -1.0 1.0) (gpt/point 1.0 -1.0))]
    (dwm/apply-wasm-modifiers
     (dwm/create-modif-tree [(:id shape)] (ctm/resize-modifiers scale (gsh/shape->center shape)))
     {:ignore-snap-pixel true})))

;; --- Both forms

(defn- labels
  "The rotation, flips and touched flags of each shape of the current
  page of `file`, read on the page."
  [file]
  (update-vals (page-objects file)
               (fn [shape]
                 {:rotation (mod (d/nilv (:rotation shape) 0) 360)
                  :flip-x   (true? (:flip-x shape))
                  :flip-y   (true? (:flip-y shape))
                  :touched  (not-empty (:touched shape))})))

(defn- same-rotation?
  [a b]
  (let [delta (mod (- a b) 360)]
    (or (mth/close? delta 0 1e-6) (mth/close? delta 360 1e-6))))

(defn- label-differences
  "The shapes whose labels differ between `expected` and `actual`, the
  results of `labels`, with both values."
  [expected actual]
  (into {}
        (keep (fn [[id want]]
                (let [got (get actual id)]
                  (when-not (and (same-rotation? (:rotation want) (:rotation got))
                                 (= (dissoc want :rotation) (dissoc got :rotation)))
                    [(cthi/label id) {:page-space want :board-space got}]))))
        expected))

(defn- run-both
  "Runs the events `(make-events file)` gives on a store of the
  board-space `file`, and again on a store of its page-space form, and
  checks that every shape ends with the same labels on the page. Calls
  `check`, when given, with the board-space file after the events."
  [done file make-events & [check]]
  (let [page-file   (update file :data cfbs/data->page-space)
        board-store (ths/setup-store file)
        page-store  (ths/setup-store page-file)
        board-state (atom nil)]
    (t/is (empty? (label-differences (labels page-file) (labels file)))
          "both forms start with the same labels")
    (ths/run-store
     board-store
     (fn []
       (ths/run-store
        page-store done (make-events page-file)
        (fn [page-state]
          (let [expected (labels (ths/get-file-from-state page-state))
                actual   (labels (ths/get-file-from-state @board-state))]
            (t/is (empty? (label-differences expected actual))
                  (pr-str (label-differences expected actual)))
            (when (some? check)
              (check (ths/get-file-from-state @board-state)))))))
     (make-events file)
     #(reset! board-state %))))

;; --- Labels

(t/deftest turning-a-shape-in-a-flipped-board-gives-page-space-labels
  ;; A turn on the page is the opposite turn in a flipped board
  (t/async
    done
    (let [file (-> (board-file) (flip-board :board))]
      (run-both done file #(vector (turn-event % :rect1 20))))))

(t/deftest flipping-a-shape-in-a-turned-board-gives-page-space-labels
  ;; Page space negates the rotation label of a flipped shape on the
  ;; page, where the board's turn is part of it
  (t/async
    done
    (let [file (-> (board-file) (turn-board :board 30))]
      (run-both done file #(vector (flip-event % :rect1 :y))))))

(t/deftest flipping-a-turned-board-holding-plain-groups-gives-page-space-labels
  ;; The groups follow their board. Page space negates the rotation of
  ;; each one the flip turns over, and clears its flip when it
  ;; regenerates the group
  (t/async
    done
    (let [file (-> (group-board-file) (turn-board :board 30))]
      (set! wasm.api/propagate-modifiers (rigid-propagation file))
      (run-both done file #(vector (flip-event % :board :y))))))

(t/deftest turning-a-flipped-board-holding-plain-groups-gives-page-space-labels
  (t/async
    done
    (let [file (-> (group-board-file) (flip-board :board))]
      (set! wasm.api/propagate-modifiers (rigid-propagation file))
      (run-both done file #(vector (turn-event % :board 100))))))

;; --- Touched flags

(t/deftest turning-a-board-with-a-copy-touches-it-as-page-space-does
  ;; Page space marks the copy root touched, since its turn overrides
  ;; the component's; board space stores nothing new for a copy that
  ;; follows its board
  (t/async
    done
    (let [file (-> (copy-board-file) (turn-board :board 30))]
      (set! wasm.api/propagate-modifiers (rigid-propagation file))
      (run-both done file #(vector (turn-event % :board 20))))))

(t/deftest turning-a-board-with-a-copy-written-by-a-hair-touches-it-as-page-space-does
  ;; render-wasm moves the copy root by a hair, so board space writes
  ;; it: its stored values barely change, but page space still marks it
  ;; touched for its turn
  (t/async
    done
    (let [file (-> (copy-board-file) (turn-board :board 30))]
      (set! wasm.api/propagate-modifiers (rigid-propagation file :copy-root))
      (run-both done file #(vector (turn-event % :board 20))))))

(t/deftest turning-a-board-with-a-copy-ignoring-touched-leaves-it-untouched
  ;; A commit that ignores touched, as a layout pass, marks no copy
  (t/async
    done
    (let [file (-> (copy-board-file) (turn-board :board 30))]
      (set! wasm.api/propagate-modifiers (rigid-propagation file :copy-root))
      (run-both done file #(vector (turn-event % :board 20 :ignore-touched true))
                (fn [file']
                  (t/is (nil? (:touched (page-shape file' :copy-root)))))))))
