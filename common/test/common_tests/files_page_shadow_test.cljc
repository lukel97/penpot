;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS SUBSIDIARY SL

(ns common-tests.files-page-shadow-test
  (:require
   [app.common.features :as ffeat]
   [app.common.files.board-space :as cfbs]
   [app.common.files.changes :as ch]
   [app.common.files.changes-builder :as pcb]
   [app.common.files.helpers :as cfh]
   [app.common.files.page-shadow :as cfps]
   [app.common.files.page-view :as cfpv]
   [app.common.geom.matrix :as gmt]
   [app.common.geom.point :as gpt]
   [app.common.geom.shapes :as gsh]
   [app.common.math :as mth]
   [app.common.types.file :as ctf]
   [app.common.types.modifiers :as ctm]
   [app.common.types.shape :as cts]
   [app.common.uuid :as uuid]
   [clojure.test :as t]))

(def ^:private page-id (uuid/next))

(def ^:private ids
  {:board (uuid/next) :nested (uuid/next) :in-board (uuid/next) :in-nested (uuid/next)
   :group (uuid/next) :in-group (uuid/next) :top (uuid/next)})

(defn- make-board
  [id parent-id x y w h angle children]
  (let [tf (gmt/rotate-matrix angle)]
    (assoc (cts/setup-shape {:id id :type :frame :name "Board"
                             :frame-id parent-id :parent-id parent-id
                             :x x :y y :width w :height h :rotation angle
                             :transform tf :transform-inverse (gmt/inverse tf)})
           :shapes children)))

(defn- make-rect
  [id frame-id parent-id x y w h]
  (cts/setup-shape {:id id :type :rect :name "Rect"
                    :frame-id frame-id :parent-id parent-id
                    :x x :y y :width w :height h}))

(defn- make-group
  [id frame-id x y w h children]
  (assoc (cts/setup-shape {:id id :type :group :name "Group"
                           :frame-id frame-id :parent-id frame-id
                           :x x :y y :width w :height h})
         :shapes children))

(defn- board-space-data
  "File data stored in board space: a board rotated 30 degrees holding a
  rect, a group with a rect and a nested board with a rect, and a rect
  on the root."
  []
  (let [{:keys [board nested in-board in-nested group in-group top]} ids
        objects {uuid/zero {:id uuid/zero :type :frame :frame-id uuid/zero :parent-id uuid/zero
                            :shapes [board top]}
                 board     (make-board board uuid/zero 100 100 400 300 30 [in-board group nested])
                 nested    (make-board nested board 50 60 120 80 0 [in-nested])
                 in-board  (make-rect in-board board board 10 20 30 40)
                 group     (make-group group board 200 150 40 40 [in-group])
                 in-group  (make-rect in-group board group 200 150 40 40)
                 in-nested (make-rect in-nested nested nested 5 5 10 10)
                 top       (make-rect top uuid/zero uuid/zero 1 2 3 4)}]
    (binding [ffeat/*current* #{"components/v2"}]
      (-> (ctf/make-file-data (uuid/next) page-id)
          (assoc-in [:pages-index page-id :objects] objects)
          (assoc-in [:options :board-space] true)))))

(defn- stored-objects
  [data]
  (get-in data [:pages-index page-id :objects]))

(defn- page-builder
  [data]
  (-> (pcb/empty-changes nil page-id)
      (pcb/with-objects (cfpv/page-objects (stored-objects data)))))

(defn- record
  "Builds changes with `build` while the builder records page replays,
  as it does with the debug option on."
  [build]
  (binding [pcb/*record-page-replay* true]
    (build)))

(defn- move
  [shape dx dy]
  (gsh/apply-transform shape (gmt/translate-matrix (gpt/point dx dy))))

(defn- rotate
  [shape angle]
  (gsh/transform-shape shape (ctm/rotation-modifiers shape (gsh/shape->center shape) angle)))

(defn- resize
  [shape width height]
  (gsh/transform-shape shape (ctm/change-size shape width height)))

(defn- apply-both
  "Applies `changes` to the board-space `data` and to a page-space
  shadow of its objects. Returns `[shadow after]`, the new shadow and
  the new board-space data."
  [data changes]
  (let [shadow (cfps/make-shadow (stored-objects data))]
    [(cfps/replay-changes shadow page-id (:redo-changes changes))
     (ch/process-changes data (:redo-changes changes))]))

(defn- mismatches
  [data changes]
  (let [[shadow after] (apply-both data changes)]
    (cfps/diff-objects shadow (stored-objects after))))

(defn- page-shape
  [data id]
  (get (cfpv/page-objects (stored-objects data)) id))

(defn- close?
  [a b]
  (and (cfpv/geometry-close? :selrect (:selrect a) (:selrect b) 1000)
       (cfpv/geometry-close? :points (:points a) (:points b) 1000)))

(defn- mismatched-ids
  [mismatches]
  (into #{} (map :id) mismatches))

;; --- Correct changes keep both forms equal

(t/deftest the-shadow-of-unchanged-objects-matches-their-page-view
  (let [data (board-space-data)]
    (t/is (= [] (cfps/diff-objects (cfps/make-shadow (stored-objects data))
                                   (stored-objects data))))))

(t/deftest moving-a-board-keeps-both-forms-equal
  (let [{:keys [board]} ids
        data     (board-space-data)
        changes  (record #(-> (page-builder data)
                              (pcb/update-shapes [board] (fn [shape] (move shape 0 25)))))
        [shadow] (apply-both data changes)]
    (t/is (= [] (mismatches data changes)))
    (t/testing "the shadow moved the board in page space"
      (t/is (close? (move (page-shape data board) 0 25) (get shadow board))))))

(t/deftest moving-a-board-with-its-contents-keeps-both-forms-equal
  (let [{:keys [board in-nested]} ids
        data     (board-space-data)
        moved    (into [board] (cfh/get-children-ids (stored-objects data) board))
        changes  (record #(-> (page-builder data)
                              (pcb/update-shapes moved (fn [shape] (move shape 0 25)))))
        [shadow] (apply-both data changes)]
    (t/is (= [] (mismatches data changes)))
    (t/is (close? (move (page-shape data in-nested) 0 25) (get shadow in-nested)))))

(t/deftest moving-a-nested-board-keeps-both-forms-equal
  (let [{:keys [nested]} ids
        data    (board-space-data)
        changes (record #(-> (page-builder data)
                             (pcb/update-shapes [nested] (fn [shape] (move shape 15 -10)))))]
    (t/is (= [] (mismatches data changes)))))

(t/deftest moving-a-nested-board-with-its-contents-keeps-both-forms-equal
  (let [{:keys [nested in-nested]} ids
        data    (board-space-data)
        changes (record #(-> (page-builder data)
                             (pcb/update-shapes [nested in-nested] (fn [shape] (move shape 15 -10)))))]
    (t/is (= [] (mismatches data changes)))))

(t/deftest reparenting-into-a-rotated-board-keeps-both-forms-equal
  (let [{:keys [board top]} ids
        data     (board-space-data)
        changes  (record #(-> (page-builder data)
                              (pcb/change-parent board [(page-shape data top)])))
        [shadow] (apply-both data changes)]
    (t/is (= [] (mismatches data changes)))
    (t/testing "the shadow keeps the page position"
      (t/is (= board (get-in shadow [top :frame-id])))
      (t/is (close? (page-shape data top) (get shadow top))))))

(t/deftest rotating-a-shape-in-a-rotated-board-keeps-both-forms-equal
  (let [{:keys [in-board]} ids
        data     (board-space-data)
        changes  (record #(-> (page-builder data)
                              (pcb/update-shapes [in-board] (fn [shape] (rotate shape 45)))))
        [shadow] (apply-both data changes)]
    (t/is (= [] (mismatches data changes)))
    (t/is (not (close? (page-shape data in-board) (get shadow in-board))))))

(t/deftest rotating-a-board-keeps-both-forms-equal
  (let [{:keys [board]} ids
        data    (board-space-data)
        changes (record #(-> (page-builder data)
                             (pcb/update-shapes [board] (fn [shape] (rotate shape 20)))))]
    (t/is (= [] (mismatches data changes)))))

(t/deftest resizing-a-shape-in-a-nested-board-keeps-both-forms-equal
  (let [{:keys [in-nested]} ids
        data     (board-space-data)
        changes  (record #(-> (page-builder data)
                              (pcb/update-shapes [in-nested] (fn [shape] (resize shape 24 18)))))
        [shadow] (apply-both data changes)]
    (t/is (= [] (mismatches data changes)))
    (t/is (mth/close? 24 (get-in shadow [in-nested :selrect :width])))))

(t/deftest resizing-a-group-child-and-its-group-keeps-both-forms-equal
  (let [{:keys [in-group]} ids
        data    (board-space-data)
        changes (record #(-> (page-builder data)
                             (pcb/update-shapes [in-group] (fn [shape] (resize shape 60 30)))
                             (pcb/resize-parents [in-group])))]
    (t/is (= [] (mismatches data changes)))))

(t/deftest adding-a-shape-in-a-nested-board-keeps-both-forms-equal
  (let [{:keys [nested]} ids
        data    (board-space-data)
        frame   (page-shape data nested)
        rect    (-> (make-rect (uuid/next) nested nested 0 0 8 8)
                    (move (-> frame :selrect :x) (-> frame :selrect :y)))
        changes (record #(-> (page-builder data)
                             (pcb/add-object rect)))]
    (t/is (= [] (mismatches data changes)))))

(t/deftest changes-carry-no-replay-unless-recording
  (let [{:keys [board]} ids
        data    (board-space-data)
        changes (-> (page-builder data)
                    (pcb/update-shapes [board] (fn [shape] (move shape 0 25)))
                    (pcb/resize-parents [board]))]
    (t/is (seq (:redo-changes changes)))
    (t/is (every? (comp nil? pcb/get-page-replay) (:redo-changes changes)))))

;; --- Undo and redo

(defn- undo-both
  "Applies the undo changes of `changes` to both forms `[shadow data]`
  it took there."
  [[shadow data] changes]
  [(cfps/replay-changes shadow page-id (:undo-changes changes))
   (ch/process-changes data (:undo-changes changes))])

(defn- redo-both
  "Applies the redo changes of `changes` again to both forms
  `[shadow data]`."
  [[shadow data] changes]
  [(cfps/replay-changes shadow page-id (:redo-changes changes))
   (ch/process-changes data (:redo-changes changes))])

(defn- both-diff
  [[shadow data]]
  (cfps/diff-objects shadow (stored-objects data)))

(t/deftest undoing-and-redoing-a-board-move-keeps-both-forms-equal
  (let [{:keys [board]} ids
        data    (board-space-data)
        changes (record #(-> (page-builder data)
                             (pcb/update-shapes [board] (fn [shape] (move shape 0 25)))))
        done    (apply-both data changes)
        undone  (undo-both done changes)
        redone  (redo-both undone changes)]
    (t/is (= [] (both-diff undone)))
    (t/testing "the shadow puts the board back"
      (t/is (close? (page-shape data board) (get (first undone) board))))
    (t/is (= [] (both-diff redone)))
    (t/is (close? (move (page-shape data board) 0 25) (get (first redone) board)))))

(t/deftest undoing-an-edit-of-two-replays-keeps-both-forms-equal
  (let [{:keys [in-group group]} ids
        data    (board-space-data)
        changes (record #(-> (page-builder data)
                             (pcb/update-shapes [in-group] (fn [shape] (resize shape 60 30)))
                             (pcb/resize-parents [in-group])))
        undone  (undo-both (apply-both data changes) changes)]
    (t/is (= [] (both-diff undone)))
    (t/is (close? (page-shape data group) (get (first undone) group)))))

(t/deftest undoing-an-added-shape-keeps-both-forms-equal
  (let [{:keys [nested]} ids
        data    (board-space-data)
        frame   (page-shape data nested)
        rect    (-> (make-rect (uuid/next) nested nested 0 0 8 8)
                    (move (-> frame :selrect :x) (-> frame :selrect :y)))
        changes (record #(-> (page-builder data)
                             (pcb/add-object rect)))
        undone  (undo-both (apply-both data changes) changes)]
    (t/is (= [] (both-diff undone)))
    (t/is (not (contains? (first undone) (:id rect))))
    (t/is (= [] (both-diff (redo-both undone changes))))))

(t/deftest undoing-a-reparent-into-a-rotated-board-keeps-both-forms-equal
  (let [{:keys [board top]} ids
        data    (board-space-data)
        changes (record #(-> (page-builder data)
                             (pcb/change-parent board [(page-shape data top)])))
        undone  (undo-both (apply-both data changes) changes)]
    (t/is (= [] (both-diff undone)))
    (t/is (= uuid/zero (get-in (first undone) [top :frame-id])))))

(t/deftest an-undo-of-an-edit-replayed-on-another-shadow-is-not-followed
  ;; The replay of the edit ran on the shadow it was committed on: a
  ;; shadow made afresh after it has no page undo for it
  (let [{:keys [board]} ids
        data    (board-space-data)
        changes (record #(-> (page-builder data)
                             (pcb/update-shapes [board] (fn [shape] (move shape 0 25)))))
        after   (second (apply-both data changes))
        shadow  (cfps/make-shadow (stored-objects after))]
    (t/is (nil? (cfps/replay-changes shadow page-id (:undo-changes changes))))))

;; --- What the shadow can not follow

(t/deftest an-unmarked-geometry-write-in-a-board-is-not-replayed
  (let [{:keys [in-board]} ids
        data   (board-space-data)
        change {:type :mod-obj :page-id page-id :id in-board
                :operations [{:type :set :attr :x :val 0}]}]
    (t/is (nil? (cfps/replay-changes (cfps/make-shadow (stored-objects data)) page-id [change])))))

(t/deftest an-unmarked-change-without-geometry-is-replayed
  (let [{:keys [in-board]} ids
        data   (board-space-data)
        change {:type :mod-obj :page-id page-id :id in-board
                :operations [{:type :set :attr :name :val "Renamed"}]}
        shadow (cfps/replay-changes (cfps/make-shadow (stored-objects data)) page-id [change])]
    (t/is (= "Renamed" (get-in shadow [in-board :name])))))

;; --- Errors on the board-space side are reported

(t/deftest a-skipped-rebase-of-a-reparented-shape-is-reported
  (let [{:keys [board top]} ids
        data       (board-space-data)
        changes    (record #(-> (page-builder data)
                                (pcb/change-parent board [(page-shape data top)])))
        shadow     (cfps/replay-changes (cfps/make-shadow (stored-objects data))
                                        page-id (:redo-changes changes))
        ;; The board-space side keeps the stored geometry of the moved
        ;; shape, as if `:mov-objects` did not rebase it
        after      (with-redefs [cfbs/get-rebase-matrix (constantly nil)]
                     (ch/process-changes data (:redo-changes changes)))
        mismatches (cfps/diff-objects shadow (stored-objects after))]
    (t/is (= #{top} (mismatched-ids mismatches)))
    (t/is (contains? (into #{} (map :attr) mismatches) :selrect))))

(t/deftest board-contents-left-uncompensated-are-reported
  (let [{:keys [board in-board group nested]} ids
        data    (board-space-data)
        changes (record #(-> (page-builder data)
                             (pcb/update-shapes [board] (fn [shape] (move shape 0 25)))))
        ;; Keep the board's own change only: its contents follow it in
        ;; board space instead of keeping their page position
        changes (update changes :redo-changes
                        (fn [redo-changes] (filterv #(= board (:id %)) redo-changes)))
        found   (mismatched-ids (mismatches data changes))]
    (t/is (= 1 (count (:redo-changes changes))))
    (t/is (contains? found in-board))
    (t/is (contains? found group))
    (t/is (contains? found nested))
    (t/is (not (contains? found board)))))
