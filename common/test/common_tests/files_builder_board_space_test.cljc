;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS SUBSIDIARY SL

(ns common-tests.files-builder-board-space-test
  (:require
   [app.common.features :as ffeat]
   [app.common.files.changes :as ch]
   [app.common.files.changes-builder :as pcb]
   [app.common.files.helpers :as cfh]
   [app.common.files.page-view :as cfpv]
   [app.common.geom.matrix :as gmt]
   [app.common.geom.point :as gpt]
   [app.common.geom.shapes :as gsh]
   [app.common.math :as mth]
   [app.common.types.file :as ctf]
   [app.common.types.shape :as cts]
   [app.common.uuid :as uuid]
   [clojure.test :as t]))

(def ^:private page-id (uuid/next))

(def ^:private ids
  {:board (uuid/next) :nested (uuid/next) :in-board (uuid/next) :in-nested (uuid/next)
   :top (uuid/next)})

(defn- make-board
  [id parent-id x y w h angle children]
  (let [tf (gmt/rotate-matrix angle)]
    (assoc (cts/setup-shape {:id id :type :frame :name "Board"
                             :frame-id parent-id :parent-id parent-id
                             :x x :y y :width w :height h :rotation angle
                             :transform tf :transform-inverse (gmt/inverse tf)})
           :shapes children)))

(defn- make-rect
  [id frame-id x y w h]
  (cts/setup-shape {:id id :type :rect :name "Rect"
                    :frame-id frame-id :parent-id frame-id
                    :x x :y y :width w :height h}))

(defn- board-space-data
  "File data stored in board space: a rotated board holding a rect and
  a nested board with a rect, and a rect on the root."
  []
  (let [{:keys [board nested in-board in-nested top]} ids
        objects {uuid/zero {:id uuid/zero :type :frame :frame-id uuid/zero :parent-id uuid/zero
                            :shapes [board top]}
                 board     (make-board board uuid/zero 100 100 400 300 30 [in-board nested])
                 nested    (make-board nested board 50 60 120 80 0 [in-nested])
                 in-board  (make-rect in-board board 10 20 30 40)
                 in-nested (make-rect in-nested nested 5 5 10 10)
                 top       (make-rect top uuid/zero 1 2 3 4)}]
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

(defn- move
  [shape dx dy]
  (gsh/apply-transform shape (gmt/translate-matrix (gpt/point dx dy))))

(defn- changed-ids
  [changes]
  (into #{} (map :id) (:redo-changes changes)))

(defn- page-shape
  [data id]
  (get (cfpv/page-objects (stored-objects data)) id))

(defn- close?
  [a b]
  (and (cfpv/geometry-close? :selrect (:selrect a) (:selrect b) 1000)
       (cfpv/geometry-close? :points (:points a) (:points b) 1000)))

(t/deftest update-fn-sees-page-space-and-writes-board-space
  (let [data    (board-space-data)
        id      (:in-nested ids)
        before  (page-shape data id)
        changes (-> (page-builder data)
                    (pcb/update-shapes [id] #(move % 10 0)))
        after   (ch/process-changes data (:redo-changes changes))]
    (t/is (= #{id} (changed-ids changes)))
    (t/is (close? (move before 10 0) (page-shape after id)))
    (t/testing "the stored value moves as far in the space of its board"
      (let [dx (- (get-in (stored-objects after) [id :selrect :x])
                  (get-in (stored-objects data) [id :selrect :x]))
            dy (- (get-in (stored-objects after) [id :selrect :y])
                  (get-in (stored-objects data) [id :selrect :y]))]
        (t/is (mth/close? 10 (mth/sqrt (+ (* dx dx) (* dy dy))) 1e-6))
        (t/is (not (mth/close? 10 dx 1e-3)))))
    (t/testing "undo restores the stored value"
      (let [undone (ch/process-changes after (:undo-changes changes))]
        (t/is (= (get-in (stored-objects data) [id :selrect])
                 (get-in (stored-objects undone) [id :selrect])))))))

(t/deftest changing-other-attrs-writes-no-geometry
  (let [data    (board-space-data)
        id      (:in-nested ids)
        changes (-> (page-builder data)
                    (pcb/update-shapes [id] #(assoc % :name "Renamed")))]
    (t/is (= [{:type :set :attr :name :val "Renamed" :ignore-geometry false :ignore-touched false}]
             (-> changes :redo-changes first :operations)))))

(t/deftest a-shape-the-builder-does-not-hold-gets-the-update-as-written
  (let [data     (board-space-data)
        id       (uuid/next)
        widen    #(assoc % :width 25)
        expected (-> (pcb/empty-changes nil page-id)
                     (pcb/with-objects (stored-objects data))
                     (pcb/update-shapes [id] widen))
        changes  (-> (page-builder data)
                     (pcb/update-shapes [id (:in-nested ids)] widen))]
    (t/is (= [(:in-nested ids) id] (mapv :id (:redo-changes changes))))
    (t/is (= (last (:redo-changes expected)) (last (:redo-changes changes))))))

(t/deftest the-builder-holds-the-container-it-was-given
  (let [data    (board-space-data)
        page    {:id page-id :type :page}
        changes (page-builder data)]
    (t/is (pcb/on-container? changes page))
    (t/is (not (pcb/on-container? changes {:id (uuid/next) :type :page})))
    (t/is (not (pcb/on-container? changes {:id page-id :type :component})))
    (t/is (not (pcb/on-container? (pcb/empty-changes nil page-id) page)))))

(t/deftest moving-a-board-with-its-contents-writes-the-board-only
  (let [{:keys [board in-board nested in-nested]} ids
        data    (board-space-data)
        moved   (into [board] (cfh/get-children-ids (stored-objects data) board))
        changes (-> (page-builder data)
                    (pcb/update-shapes moved #(move % 0 25)))
        after   (ch/process-changes data (:redo-changes changes))]
    (t/is (= #{board} (changed-ids changes)))
    (doseq [id [in-board nested in-nested]]
      (t/is (close? (move (page-shape data id) 0 25) (page-shape after id))))))

(t/deftest moving-a-board-alone-keeps-its-contents-in-place
  (let [{:keys [board in-board nested in-nested]} ids
        data    (board-space-data)
        changes (-> (page-builder data)
                    (pcb/update-shapes [board] #(move % 0 25)))
        after   (ch/process-changes data (:redo-changes changes))]
    (t/is (= #{board in-board nested} (changed-ids changes)))
    (doseq [id [in-board nested in-nested]]
      (t/is (close? (page-shape data id) (page-shape after id))))
    (t/testing "with move-frame-contents the contents follow"
      (let [changes (-> (page-builder data)
                        (pcb/update-shapes [board] #(move % 0 25) {:move-frame-contents true}))
            after   (ch/process-changes data (:redo-changes changes))]
        (t/is (= #{board} (changed-ids changes)))
        (t/is (close? (move (page-shape data in-nested) 0 25) (page-shape after in-nested)))))))

(t/deftest added-shapes-are-stored-in-their-board-space
  (let [data    (board-space-data)
        nested  (page-shape data (:nested ids))
        id      (uuid/next)
        rect    (-> (make-rect id (:nested ids) 0 0 8 8)
                    (assoc :parent-id (:nested ids))
                    (move (-> nested :selrect :x) (-> nested :selrect :y)))
        changes (-> (page-builder data)
                    (pcb/add-object rect))
        after   (ch/process-changes data (:redo-changes changes))]
    (t/is (close? rect (page-shape after id)))
    (t/is (not (close? rect (get (stored-objects after) id))))))

(t/deftest removed-shapes-come-back-as-stored
  (let [{:keys [nested in-nested]} ids
        data    (board-space-data)
        changes (-> (page-builder data)
                    (pcb/remove-objects [nested in-nested]))
        after   (ch/process-changes data (:redo-changes changes))
        undone  (ch/process-changes after (:undo-changes changes))]
    (t/is (nil? (get (stored-objects after) nested)))
    (t/is (= (get-in (stored-objects data) [in-nested :selrect])
             (get-in (stored-objects undone) [in-nested :selrect])))
    (t/is (= (get-in (stored-objects data) [nested :selrect])
             (get-in (stored-objects undone) [nested :selrect])))))
