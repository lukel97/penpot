;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS SUBSIDIARY SL

(ns common-tests.files.board-relative-test
  (:require
   [app.common.files.board-relative :as cbr]
   [app.common.files.changes-builder :as pcb]
   [app.common.geom.point :as gpt]
   [app.common.geom.shapes :as gsh]
   [app.common.logic.libraries :as cll]
   [app.common.logic.shapes :as cls]
   [app.common.math :as mth]
   [app.common.test-helpers.components :as thc]
   [app.common.test-helpers.compositions :as tho]
   [app.common.test-helpers.files :as thf]
   [app.common.test-helpers.ids-map :as thi]
   [app.common.transit :as transit]
   [app.common.types.components-list :as ctkl]
   [app.common.types.file :as ctf]
   [app.common.types.modifiers :as ctm]
   [app.common.types.path :as path]
   [app.common.types.shape :as cts]
   [app.common.types.shape-tree :as ctst]
   [app.common.uuid :as uuid]
   [clojure.test :as t]))

(t/use-fixtures :each thi/test-fixture)

;; :board1 at (100, 100)
;;   :rect1 at (150, 160)
;;   :board2 at (200, 220)
;;     :rect2 at (210, 230)
;;   :group1 at (150, 300)
;;     :rect4 at (150, 300)
;; :rect3 at (1000, 1000)
(defn- setup-file
  []
  (-> (thf/sample-file :file1)
      (tho/add-frame :board1 :x 100 :y 100 :width 500 :height 500)
      (tho/add-rect :rect1 :parent-label :board1 :x 150 :y 160 :width 10 :height 10)
      (tho/add-frame :board2 :parent-label :board1 :x 200 :y 220 :width 100 :height 100)
      (tho/add-rect :rect2 :parent-label :board2 :x 210 :y 230 :width 10 :height 10)
      (tho/add-group :group1 :parent-label :board1 :x 150 :y 300 :width 50 :height 50)
      (tho/add-rect :rect4 :parent-label :group1 :x 150 :y 300 :width 50 :height 50)
      (tho/add-rect :rect3 :x 1000 :y 1000 :width 10 :height 10)))

(defn- relativize
  [file]
  (ctf/update-file-data file cbr/relativize-data))

(defn- stored-objects
  [file]
  (:objects (thf/current-page file)))

(defn- absolute-objects
  [file]
  (cbr/absolute-objects (stored-objects file)))

(defn- stored
  [file label]
  (get (stored-objects file) (thi/id label)))

(defn- absolute
  [file label]
  (get (absolute-objects file) (thi/id label)))

(defn- as-double
  [v]
  (some-> v double))

(defn- xy
  [shape]
  [(as-double (:x shape)) (as-double (:y shape))])

(defn- position
  [shape]
  [(as-double (-> shape :selrect :x)) (as-double (-> shape :selrect :y)) (as-double (:x shape)) (as-double (:y shape))
   (mapv (juxt (comp as-double :x) (comp as-double :y)) (:points shape))])

(defn- builder
  [file]
  (-> (pcb/empty-changes nil (:id (thf/current-page file)))
      (pcb/with-objects (absolute-objects file))))

(defn- move-by
  [dx dy]
  #(gsh/move % (gpt/point dx dy)))

(t/deftest relativize-stores-geometry-relative-to-the-board
  (let [file  (setup-file)
        file' (relativize file)]
    (t/is (cbr/relative-data? (:data file')))
    (t/is (= [50.0 60.0] (xy (stored file' :rect1))))
    (t/is (= [100.0 120.0] (xy (stored file' :board2))))
    (t/is (= [10.0 10.0] (xy (stored file' :rect2))))
    (t/is (= [1000.0 1000.0] (xy (stored file' :rect3))))
    (t/is (= [[50.0 60.0] [60.0 60.0] [60.0 70.0] [50.0 70.0]]
             (mapv xy (:points (stored file' :rect1)))))

    (t/testing "the view gives back the absolute shapes"
      (doseq [label [:board1 :rect1 :board2 :rect2 :group1 :rect4 :rect3]]
        (t/is (= (position (get (stored-objects file) (thi/id label)))
                 (position (absolute file' label)))
              (str label))))

    (t/testing "converting back gives the absolute data"
      (let [data (cbr/absolutize-data (:data file'))
            page (get-in data [:pages-index (:id (thf/current-page file))])]
        (t/is (not (cbr/relative-data? data)))
        (doseq [label [:board1 :rect1 :board2 :rect2 :rect3]]
          (t/is (= (position (get (stored-objects file) (thi/id label)))
                   (position (get-in page [:objects (thi/id label)])))
                (str label)))))))

(t/deftest translate-shape-moves-every-geometry-attr
  (let [path   (cts/setup-shape {:type :path
                                 :content (path/content [{:command :move-to :params {:x 0 :y 0}}
                                                         {:command :line-to :params {:x 10 :y 20}}])})
        path'  (cbr/translate-shape path 5 7)
        text   (-> (cts/setup-shape {:type :text :x 1 :y 2 :width 10 :height 10})
                   (assoc :position-data [{:x 1 :y 12 :width 10 :height 10 :text "a"}]))
        text'  (cbr/translate-shape text 5 7)]
    (t/is (= [[5.0 7.0] [15.0 27.0]]
             (mapv xy (path/get-points (:content path')))))
    (t/is (= (as-double (+ 5 (-> path :selrect :x))) (as-double (-> path' :selrect :x))))
    (t/is (= [6.0 19.0] (xy (first (:position-data text')))))
    (t/is (= [6.0 9.0] (xy text')))
    (t/is (= (:transform text) (:transform text')))
    (t/is (identical? text (cbr/translate-shape text 0 0)))))

(t/deftest absolute-view-behaves-as-a-map
  (let [file    (relativize (setup-file))
        stored  (stored-objects file)
        view    (cbr/absolute-objects stored)
        rect1   (get view (thi/id :rect1))]
    (t/is (= (count stored) (count view)))
    (t/is (= (set (keys stored)) (set (keys view))))
    (t/is (contains? view (thi/id :rect2)))
    (t/is (= 150.0 (as-double (:x rect1))))
    (t/is (= rect1 (view (thi/id :rect1))))
    (t/is (= (reduce-kv (fn [acc id shape] (assoc acc id (:x shape))) {} view)
             (into {} (map (fn [[id shape]] [id (:x shape)])) view)))

    (t/testing "assoc takes absolute shapes and converts them back"
      (let [moved (gsh/move rect1 (gpt/point 10 0))
            view' (assoc view (thi/id :rect1) moved)]
        (t/is (= 160.0 (as-double (:x (get view' (thi/id :rect1))))))
        (t/is (= 60.0 (as-double (:x (get (cbr/stored-objects view') (thi/id :rect1))))))
        (t/is (= 150.0 (as-double (:x (get view (thi/id :rect1))))))))

    (t/testing "a moved board moves its contents"
      (let [board1 (get view (thi/id :board1))
            view'  (assoc view (thi/id :board1) (gsh/move board1 (gpt/point 0 50)))]
        (t/is (= 210.0 (as-double (:y (get view' (thi/id :rect1))))))
        (t/is (= 280.0 (as-double (:y (get view' (thi/id :rect2))))))))

    (t/testing "dissoc and count"
      (let [view' (-> view
                      (dissoc (thi/id :rect3))
                      (assoc (uuid/next) rect1))]
        (t/is (= (count view) (count view')))
        (t/is (not (contains? view' (thi/id :rect3))))))

    (t/testing "the frames index has absolute frames"
      (let [view   (cbr/absolute-objects (ctst/start-page-index stored))
            frames (::ctst/index-frames (meta view))]
        (t/is (= #{100.0 200.0}
                 (into #{} (comp (remove #(= uuid/zero (:id %))) (map (comp as-double :x))) frames)))))))

(t/deftest absolute-view-keeps-metadata
  (let [view  (absolute-objects (relativize (setup-file)))
        view' (vary-meta view assoc ::mark true)]
    (t/is (true? (::mark (meta view'))))
    (t/is (= (count view) (count view')))
    (t/is (= (get view (thi/id :rect2)) (get view' (thi/id :rect2))))))

(t/deftest moving-a-board-with-its-contents-writes-the-board-only
  (let [file    (relativize (setup-file))
        changes (-> (builder file)
                    (pcb/update-shapes [(thi/id :board1)] (move-by 30 40)
                                       {:move-frame-contents true}))
        file'   (thf/apply-changes file changes)
        file''  (thf/apply-undo-changes file' changes)]
    (t/is (= [(thi/id :board1)] (mapv :id (:redo-changes changes))))
    (t/is (= [130.0 140.0] (xy (absolute file' :board1))))
    (t/is (= [180.0 200.0] (xy (absolute file' :rect1))))
    (t/is (= [240.0 270.0] (xy (absolute file' :rect2))))
    (t/is (identical? (stored file :rect1) (stored file' :rect1)))
    (t/is (= (position (absolute file :rect2)) (position (absolute file'' :rect2))))))

(t/deftest moving-a-board-alone-keeps-its-contents-in-place
  (let [file    (relativize (setup-file))
        changes (-> (builder file)
                    (pcb/update-shapes [(thi/id :board1)] (move-by 30 40)))
        file'   (thf/apply-changes file changes)
        file''  (thf/apply-undo-changes file' changes)]
    (t/is (= #{(thi/id :board1) (thi/id :rect1) (thi/id :board2) (thi/id :group1) (thi/id :rect4)}
             (into #{} (map :id) (:redo-changes changes))))
    (t/is (= [130.0 140.0] (xy (absolute file' :board1))))
    (doseq [label [:rect1 :board2 :rect2 :group1 :rect4]]
      (t/is (= (position (absolute file label)) (position (absolute file' label))) (str label))
      (t/is (= (position (absolute file label)) (position (absolute file'' label))) (str label)))
    (t/testing "the stored shape inside the nested board does not change"
      (t/is (identical? (stored file :rect2) (stored file' :rect2))))))

(t/deftest moving-a-board-and-its-contents-together-drops-the-content-writes
  (let [file    (relativize (setup-file))
        ids     (mapv thi/id [:board1 :rect1 :board2 :rect2 :group1 :rect4])
        changes (-> (builder file)
                    (pcb/update-shapes ids (move-by 0.1 1e4)))
        file'   (thf/apply-changes file changes)]
    (t/is (= [(thi/id :board1)] (mapv :id (:redo-changes changes))))
    (t/is (= [210.1 10230.0] (xy (absolute file' :rect2))))))

(t/deftest moving-a-shape-inside-a-board-stores-it-relative
  (let [file    (relativize (setup-file))
        changes (-> (builder file)
                    (pcb/update-shapes [(thi/id :rect2)] (move-by 5 0)))
        file'   (thf/apply-changes file changes)
        op      (->> (:redo-changes changes) first :operations
                     (filter #(= :x (:attr %))) first)]
    (t/is (= 15.0 (as-double (:val op))))
    (t/is (= 215.0 (as-double (:x (absolute file' :rect2)))))))

(t/deftest changing-board-rebases-the-shape
  (let [file    (relativize (setup-file))
        objects (absolute-objects file)]
    (t/testing "a shape moved to the root keeps its absolute place"
      (let [changes (-> (builder file)
                        (pcb/change-parent uuid/zero [(get objects (thi/id :rect1))]))
            file'   (thf/apply-changes file changes)
            file''  (thf/apply-undo-changes file' changes)]
        (t/is (= uuid/zero (:frame-id (stored file' :rect1))))
        (t/is (= [150.0 160.0] (xy (stored file' :rect1))))
        (t/is (= (position (absolute file :rect1)) (position (absolute file' :rect1))))
        (t/is (= (position (stored file :rect1)) (position (stored file'' :rect1))))))

    (t/testing "a board moved to the root keeps its contents in place"
      (let [changes (-> (builder file)
                        (pcb/change-parent uuid/zero [(get objects (thi/id :board2))]))
            file'   (thf/apply-changes file changes)]
        (t/is (= [200.0 220.0] (xy (stored file' :board2))))
        (t/is (identical? (stored file :rect2) (stored file' :rect2)))
        (t/is (= (position (absolute file :rect2)) (position (absolute file' :rect2))))))

    (t/testing "a group moved into a nested board rebases its children"
      (let [changes (-> (builder file)
                        (pcb/change-parent (thi/id :board2) [(get objects (thi/id :group1))]))
            file'   (thf/apply-changes file changes)]
        (t/is (= (thi/id :board2) (:frame-id (stored file' :rect4))))
        (t/is (= [-50.0 80.0] (xy (stored file' :rect4))))
        (t/is (= (position (absolute file :rect4)) (position (absolute file' :rect4))))))))

(t/deftest adding-and-removing-shapes-uses-the-stored-space
  (let [file    (relativize (setup-file))
        shape   (cts/setup-shape {:id (thi/new-id! :rect5) :type :rect
                                  :x 400 :y 450 :width 10 :height 10
                                  :frame-id (thi/id :board2) :parent-id (thi/id :board2)})
        changes (-> (builder file)
                    (pcb/add-object shape))
        file'   (thf/apply-changes file changes)]
    (t/is (= [200.0 230.0] (xy (stored file' :rect5))))
    (t/is (= [400.0 450.0] (xy (absolute file' :rect5))))

    (let [changes (-> (builder file')
                      (pcb/remove-objects [(thi/id :rect5)]))
          file''  (thf/apply-changes file' changes)
          file''' (thf/apply-undo-changes file'' changes)]
      (t/is (nil? (stored file'' :rect5)))
      (t/is (= (position (stored file' :rect5)) (position (stored file''' :rect5)))))))

(t/deftest resizing-a-group-inside-a-board
  (let [file    (relativize (setup-file))
        changes (-> (builder file)
                    (pcb/update-shapes [(thi/id :rect4)] (move-by 10 0))
                    (pcb/resize-parents [(thi/id :rect4)]))
        file'   (thf/apply-changes file changes)]
    (t/is (= 160.0 (as-double (-> (absolute file' :group1) :selrect :x))))
    (t/is (= 60.0 (as-double (-> (stored file' :group1) :selrect :x))))))

(t/deftest to-stored-attr-subtracts-the-board-offset
  (let [file    (relativize (setup-file))
        objects (absolute-objects file)
        rect2   (absolute file :rect2)
        pdata   [{:x 215 :y 240 :width 5 :height 5 :text "a"}]]
    ;; :board2 is at (200, 220)
    (t/is (= [[15.0 20.0]]
             (mapv xy (cbr/to-stored-attr objects rect2 :position-data pdata))))
    (t/is (nil? (cbr/to-stored-attr objects rect2 :position-data nil)))
    ;; Plain objects are absolute: the value stays
    (t/is (= pdata (cbr/to-stored-attr (stored-objects (setup-file)) rect2 :position-data pdata)))))

(t/deftest to-stored-shapes-reads-new-boards-from-the-batch
  (let [file      (relativize (setup-file))
        objects   (absolute-objects file)
        board-id  (uuid/next)
        rect-id   (uuid/next)
        ;; A new board inside :board1 (at 100, 100) and a rect inside it
        new-board (-> (cts/setup-shape {:type :frame :id board-id :x 400 :y 450 :width 50 :height 50})
                      (assoc :frame-id (thi/id :board1) :parent-id (thi/id :board1)))
        new-rect  (-> (cts/setup-shape {:type :rect :id rect-id :x 410 :y 470 :width 5 :height 5})
                      (assoc :frame-id board-id :parent-id board-id))
        [board' rect'] (cbr/to-stored-shapes objects [new-board new-rect])]
    (t/is (= [300.0 350.0] (xy board')))
    (t/is (= [10.0 20.0] (xy rect')))
    ;; Plain objects are absolute: the shapes stay
    (t/is (= [new-board new-rect]
             (cbr/to-stored-shapes (stored-objects (setup-file)) [new-board new-rect])))))

(t/deftest absolute-view-encodes-as-a-plain-map
  (let [file    (relativize (setup-file))
        objects (absolute-objects file)
        decoded (-> objects transit/encode-str transit/decode-str)]
    (t/is (map? decoded))
    (t/is (not (cbr/absolute-objects? decoded)))
    (t/is (= (count objects) (count decoded)))
    (t/is (= [210.0 230.0] (xy (get decoded (thi/id :rect2)))))))

(defn- ops-of
  [changes label]
  (->> (:redo-changes changes)
       (filter #(= (thi/id label) (:id %)))
       (mapcat :operations)))

(defn- op-attrs
  [changes label]
  (into #{} (keep :attr) (ops-of changes label)))

(t/deftest small-edits-far-from-the-origin-are-kept
  (let [file (-> (thf/sample-file :file1)
                 (tho/add-frame :far :x 20000 :y 20000 :width 100 :height 100)
                 (tho/add-rect :near :parent-label :far :x 20005 :y 20005 :width 10 :height 10)
                 (relativize))]
    (t/testing "a nudge of 0.01"
      (let [changes (-> (builder file)
                        (pcb/update-shapes [(thi/id :near)] (move-by 0.01 0)))
            file'   (thf/apply-changes file changes)]
        (t/is (= #{:x :selrect :points} (op-attrs changes :near)))
        (t/is (mth/close? 20005.01 (:x (absolute file' :near)) 1e-9))))

    (t/testing "a resize of 0.01 writes the selrect and points too"
      ;; Width 10 to 10.01
      (let [resize  #(gsh/transform-shape % (ctm/change-dimensions-modifiers % :width 10.01))
            changes (-> (builder file)
                        (pcb/update-shapes [(thi/id :near)] resize))
            file'   (thf/apply-changes file changes)
            near'   (absolute file' :near)]
        (t/is (contains? (op-attrs changes :near) :width))
        (t/is (contains? (op-attrs changes :near) :selrect))
        (t/is (contains? (op-attrs changes :near) :points))
        (t/is (= (as-double (:width near')) (as-double (-> near' :selrect :width))))))))

(t/deftest a-shape-returned-unchanged-keeps-its-place-when-its-board-moves
  (let [file    (relativize (setup-file))
        move    (fn [shape]
                  (if (= (:id shape) (thi/id :board1))
                    (gsh/move shape (gpt/point 30 40))
                    shape))
        changes (-> (builder file)
                    (pcb/update-shapes [(thi/id :board1) (thi/id :rect1)] move))
        file'   (thf/apply-changes file changes)]
    (t/is (= [130.0 140.0] (xy (absolute file' :board1))))
    (t/is (= (position (absolute file :rect1)) (position (absolute file' :rect1))))
    (t/testing "the compensating ops neither check geometry nor touch"
      (t/is (seq (ops-of changes :rect1)))
      (t/is (every? #(and (:ignore-geometry %) (:ignore-touched %)) (ops-of changes :rect1))))))

(t/deftest a-board-moves-its-contents-only-when-its-geometry-is-written
  (let [file    (relativize (setup-file))
        changes (-> (builder file)
                    (pcb/update-shapes [(thi/id :board1)]
                                       #(-> % (gsh/move (gpt/point 30 40)) (assoc :name "moved"))
                                       {:attrs [:name]}))
        file'   (thf/apply-changes file changes)]
    (t/is (= [(thi/id :board1)] (mapv :id (:redo-changes changes))))
    (t/is (= "moved" (:name (absolute file' :board1))))
    (doseq [label [:board1 :rect1 :board2 :rect2]]
      (t/is (= (position (absolute file label)) (position (absolute file' label))) (str label)))))

(t/deftest undo-of-removing-a-board-restores-its-contents-in-place
  (doseq [ids [[:board2 :rect2] [:rect2 :board2]]]
    (let [file    (relativize (setup-file))
          changes (-> (builder file)
                      (pcb/remove-objects (mapv thi/id ids)))
          file'   (thf/apply-changes file changes)
          file''  (thf/apply-undo-changes file' changes)]
      (t/is (nil? (stored file' :rect2)))
      (t/is (= (thi/id :board2) (:frame-id (stored file'' :rect2))) (str ids))
      (t/is (= (position (absolute file :rect2)) (position (absolute file'' :rect2))) (str ids)))))

(t/deftest syncing-a-copy-writes-stored-geometry
  ;; The copy root is a board at (100, 100)
  (let [file     (-> (thf/sample-file :file1)
                     (tho/add-simple-component-with-copy :component1 :main-root :main-child :copy-root
                                                         :copy-root-params {:children-labels [:copy-child]})
                     (relativize))
        page     (thf/current-page file)
        changes1 (cls/generate-update-shapes (pcb/empty-changes nil (:id page))
                                             #{(thi/id :main-child)}
                                             (move-by 5 7)
                                             (absolute-objects file)
                                             {})
        edited   (thf/apply-changes file changes1)
        changes2 (cll/generate-sync-file-changes (pcb/empty-changes)
                                                 nil
                                                 :components
                                                 (:id edited)
                                                 (thi/id :component1)
                                                 (:id edited)
                                                 {(:id edited) (cbr/absolute-file edited)}
                                                 (:id edited))
        synced   (thf/apply-changes edited changes2)
        undone   (thf/apply-undo-changes synced changes2)
        offset   (fn [file root child]
                   (let [[rx ry] (xy (absolute file root))
                         [cx cy] (xy (absolute file child))]
                     [(- cx rx) (- cy ry)]))]
    (t/is (seq (:redo-changes changes2)))
    (t/is (= (offset edited :main-root :main-child)
             (offset synced :copy-root :copy-child)))
    (t/is (= (position (absolute edited :copy-child))
             (position (absolute undone :copy-child))))))

(t/deftest deleting-a-component-moves-its-children-once
  (let [file      (-> (setup-file)
                      (thc/make-component :component1 :board1)
                      (relativize))
        data      (ctf/delete-component (ctf/file-data file) (thi/id :component1) false (gpt/point 50 0))
        component (ctkl/get-deleted-component data (thi/id :component1))
        objects   (cbr/absolute-objects (:objects component))]
    (t/is (= [150.0 100.0] (xy (get objects (thi/id :board1)))))
    (t/is (= [200.0 160.0] (xy (get objects (thi/id :rect1)))))
    (t/is (= [250.0 220.0] (xy (get objects (thi/id :board2)))))
    (t/is (= [260.0 230.0] (xy (get objects (thi/id :rect2)))))))

(t/deftest component-objects-read-from-absolute-data-are-absolute
  ;; :board2 sits inside :board1
  (let [file      (-> (setup-file)
                      (thc/make-component :component2 :board2)
                      (relativize))
        data      (cbr/absolute-data (ctf/file-data file))
        component (ctkl/get-component data (thi/id :component2))
        objects   (:objects (ctf/load-component-objects data component))]
    (t/is (= [200.0 220.0] (xy (get objects (thi/id :board2)))))
    (t/is (= [210.0 230.0] (xy (get objects (thi/id :rect2)))))))

(t/deftest restoring-a-deleted-main-places-its-children
  (let [file     (-> (setup-file)
                     (thc/make-component :component1 :board1)
                     (relativize))
        page     (cbr/absolute-container (thf/current-page file))
        deleting (-> (pcb/empty-changes nil (:id page))
                     (cls/generate-delete-shapes (cbr/absolute-data (ctf/file-data file))
                                                 page (:objects page) #{(thi/id :board1)} {})
                     (second))
        deleted  (thf/apply-changes file deleting)
        data     (cbr/absolute-data (ctf/file-data deleted))
        page     (cbr/absolute-container (thf/current-page deleted))
        changes  (-> (pcb/empty-changes nil (:id page))
                     (pcb/with-library-data data)
                     (cll/prepare-restore-component data (thi/id :component1) page
                                                    (gpt/point 3000 3000) nil nil nil)
                     (:changes))
        restored (thf/apply-changes deleted changes)]
    (t/is (nil? (stored deleted :rect1)))
    (t/is (= [3000.0 3000.0] (xy (absolute restored :board1))))
    (t/is (= [3050.0 3060.0] (xy (absolute restored :rect1))))
    (t/is (= [3110.0 3130.0] (xy (absolute restored :rect2))))))
