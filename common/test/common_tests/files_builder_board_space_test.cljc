;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS SUBSIDIARY SL

(ns common-tests.files-builder-board-space-test
  (:require
   [app.common.features :as ffeat]
   [app.common.files.board-space :as cfbs]
   [app.common.files.changes :as ch]
   [app.common.files.changes-builder :as pcb]
   [app.common.files.helpers :as cfh]
   [app.common.files.page-view :as cfpv]
   [app.common.geom.matrix :as gmt]
   [app.common.geom.point :as gpt]
   [app.common.geom.rect :as grc]
   [app.common.geom.shapes :as gsh]
   [app.common.math :as mth]
   [app.common.test-helpers.shapes :as ths]
   [app.common.types.file :as ctf]
   [app.common.types.modifiers :as ctm]
   [app.common.types.path :as path]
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

(defn- skewed-board-space-data
  "`board-space-data` with the turned board resized by 1.4, 0.7 along
  the page axes from the top-left corner of its box: it skews, and the
  shapes stored in it follow."
  []
  (let [data      (board-space-data)
        board     (get (stored-objects data) (:board ids))
        rect      (gsh/shapes->rect [board])
        modifiers (ctm/resize-modifiers (gpt/point 1.4 0.7) (gpt/point (:x rect) (:y rect)))]
    (update-in data [:pages-index page-id :objects (:board ids)] gsh/transform-shape modifiers)))

(t/deftest turning-a-skewed-board-alone-keeps-the-labels-of-its-contents
  ;; Its contents keep their place on the page, so their labels too.
  ;; The turn of the product of two matrices that skew is not the sum
  ;; of their turns
  (let [{:keys [board in-board nested]} ids
        data    (skewed-board-space-data)
        changes (-> (page-builder data)
                    (pcb/update-shapes [board] #(gsh/transform-shape % (ctm/rotation-modifiers % (gsh/shape->center %) 20))))
        after   (ch/process-changes data (:redo-changes changes))]
    (doseq [id [in-board nested]]
      (let [before (page-shape data id)
            after  (page-shape after id)]
        (t/is (close? before after))
        (t/is (mth/close? (:rotation before) (:rotation after) 1e-6)
              (pr-str (:rotation before) (:rotation after)))
        (t/is (= (true? (:flip-x before)) (true? (:flip-x after))))))))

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

(def ^:private bool-id (uuid/next))

(def ^:private bool-segments
  "A bool as render-wasm makes it: a move, a line, a curve and a close
  path with numbers left in its slots."
  [[1 0 0 0 0 10 10]
   [2 0 0 0 0 60 10]
   [3 70 20 70 40 60 50]
   [4 -31.5 412 7 0.25 60 50]])

(defn- bool-data
  "`board-space-data` with a bool of `bool-segments` in its rotated
  board."
  []
  (let [{:keys [board]} ids
        content (ths/sample-raw-path-content bool-segments)
        bool    (cts/setup-shape {:id bool-id :type :bool :name "Bool" :bool-type :union
                                  :frame-id board :parent-id board
                                  :content content
                                  :selrect (path/calc-selrect content)
                                  :points (-> content path/calc-selrect gsh/rect->points)})]
    (-> (board-space-data)
        (update-in [:pages-index page-id :objects] assoc bool-id bool)
        (update-in [:pages-index page-id :objects board :shapes] conj bool-id))))

(defn- rebuild-bool
  "The changes that make the bool of `data` again in page space, with
  its box and a content of `segments` in the space of its board."
  [data segments]
  (let [world   (cfpv/frame-world (stored-objects data) (:board ids))
        content (path/transform-content (ths/sample-raw-path-content segments) world)]
    (-> (page-builder data)
        (pcb/update-shapes [bool-id] #(assoc % :content content)))))

(defn- written-attrs
  [changes]
  (into #{} (comp (mapcat :operations) (map :attr)) (:redo-changes changes)))

(t/deftest a-bool-made-again-with-other-numbers-in-its-close-paths-writes-only-its-content
  ;; render-wasm leaves other numbers in the close paths of each bool
  ;; it makes, and no reader takes them: page space writes the content
  ;; and nothing else
  (let [changes (rebuild-bool (bool-data) (assoc bool-segments 3 [4 5 -6 1e4 0.5 0 0]))]
    (t/is (= #{:content} (written-attrs changes)))))

(t/deftest a-bool-made-again-with-a-moved-point-writes-its-content
  (let [changes (rebuild-bool (bool-data) (assoc-in bool-segments [1 5] 61))]
    (t/is (contains? (written-attrs changes) :content))))

(t/deftest moving-a-board-with-a-bool-in-it-writes-the-board-only
  ;; The bool's content moves on the page, but not in its board
  (let [{:keys [board]} ids
        data    (bool-data)
        moved   (into [board] (cfh/get-children-ids (stored-objects data) board))
        changes (-> (page-builder data)
                    (pcb/update-shapes moved #(move % 0 25)))]
    (t/is (contains? (set moved) bool-id))
    (t/is (= #{board} (changed-ids changes)))))

(t/deftest moving-a-board-with-a-bool-whose-point-moves-writes-its-content
  ;; Its board moves too, so only the comparison of the content in the
  ;; board's new space shows that a point moved
  (let [{:keys [board]} ids
        data    (bool-data)
        world   (cfpv/frame-world (stored-objects data) board)
        content (-> (ths/sample-raw-path-content (assoc-in bool-segments [1 5] 61))
                    (path/transform-content world)
                    (path/transform-content (gmt/translate-matrix (gpt/point 0 25))))
        moved   (into [board] (cfh/get-children-ids (stored-objects data) board))
        changes (-> (page-builder data)
                    (pcb/update-shapes moved #(cond-> (move % 0 25)
                                                (= bool-id (:id %))
                                                (assoc :content content))))]
    (t/is (= #{board bool-id} (changed-ids changes)))
    (t/is (contains? (written-attrs (update changes :redo-changes
                                            (partial filter #(= bool-id (:id %)))))
                     :content))))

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

(defn- with-svg-group
  "`data` with an svg group in the rotated board, as an imported icon
  has it: its box is the 24x24 viewbox of the SVG, larger than the path
  it holds, whose box has another centre. Returns `[data group-id
  path-id]`."
  [data]
  (let [board    (:board ids)
        group-id (uuid/next)
        path-id  (uuid/next)
        group    (-> (make-rect group-id board 200 50 24 24)
                     (assoc :type :group :shapes [path-id]
                            :svg-viewbox (grc/make-rect 0 0 24 24)))
        path     (-> (make-rect path-id board 202 52 14 12)
                     (assoc :parent-id group-id))]
    [(-> data
         (update-in [:pages-index page-id :objects] assoc group-id group path-id path)
         (update-in [:pages-index page-id :objects board :shapes] conj group-id))
     group-id
     path-id]))

(defn- page-space-resize
  "The group `group-id` of board-space `data` after a page-space file
  resizes the parents of `path-id`."
  [data group-id path-id]
  (let [page-data (cfbs/data->page-space data)
        changes   (-> (pcb/empty-changes nil page-id)
                      (pcb/with-objects (stored-objects page-data))
                      (pcb/resize-parents [path-id]))]
    (get (stored-objects (ch/process-changes page-data (:redo-changes changes))) group-id)))

(t/deftest resizing-an-svg-group-moves-its-viewbox-as-page-space-does
  ;; The group takes its path's box, and its viewbox moves by the
  ;; offsets of that box on the page, not in the rotated board
  (let [[data group-id path-id] (with-svg-group (board-space-data))
        changes  (-> (page-builder data)
                     (pcb/resize-parents [path-id]))
        after    (ch/process-changes data (:redo-changes changes))
        expected (page-space-resize data group-id path-id)
        actual   (page-shape after group-id)]
    (t/is (mth/close? 14 (-> actual :selrect :width)))
    (t/is (not (mth/close? 2 (-> expected :svg-viewbox :x))) (pr-str (:svg-viewbox expected)))
    (t/is (grc/close-rect? (:svg-viewbox expected) (:svg-viewbox actual))
          (pr-str (:svg-viewbox expected) (:svg-viewbox actual)))))

(defn- with-bool
  "`data` with a bool in the rotated board, the union of two rects,
  built on the page, and the board flipped on x with `:flipped`.
  Returns `[data bool-id part-id]`."
  [data & {:keys [flipped]}]
  (let [board    (:board ids)
        bool-id  (uuid/next)
        part-id  (uuid/next)
        other-id (uuid/next)
        bool     (assoc (cts/setup-shape {:id bool-id :type :bool :bool-type :union :name "Bool"
                                          :frame-id board :parent-id board
                                          :x 200 :y 50 :width 30 :height 25})
                        :shapes [part-id other-id])
        part     (assoc (make-rect part-id board 200 50 20 20) :parent-id bool-id)
        other    (assoc (make-rect other-id board 210 55 20 20) :parent-id bool-id)
        flip     (fn [shape]
                   (gsh/apply-transform shape (gmt/scale-matrix (gpt/point -1 1) (gsh/shape->center shape))))
        data     (-> data
                     (update-in [:pages-index page-id :objects] assoc bool-id bool part-id part other-id other)
                     (update-in [:pages-index page-id :objects board :shapes] conj bool-id)
                     (cond-> flipped (update-in [:pages-index page-id :objects board] flip)))
        page     (cfbs/data->page-space data)
        objects  (stored-objects page)
        built    (path/update-bool-shape (get objects bool-id) objects)]
    [(cfbs/data->board-space (assoc-in page [:pages-index page-id :objects bool-id] built))
     bool-id
     part-id]))

(defn- board-space-resize
  "`changes`, given the stored objects of board-space `data` as the drop
  of a gesture gives them, after it resizes the parents of `id`."
  [data id]
  (-> (pcb/empty-changes nil page-id)
      (pcb/with-objects (stored-objects data))
      (pcb/with-board-space-objects)
      (pcb/resize-parents [id])))

(defn- content-close?
  "True when path contents `a` and `b` hold the same segments, with
  coordinates within 1e-3."
  [a b]
  (let [a (vec a)
        b (vec b)]
    (and (= (count a) (count b))
         (every? true? (map (fn [sa sb]
                              (and (= (:command sa) (:command sb))
                                   (= (set (keys (:params sa))) (set (keys (:params sb))))
                                   (every? (fn [[k v]] (mth/close? v (get-in sb [:params k]) 1e-3))
                                           (:params sa))))
                            a b)))))

(t/deftest resizing-a-bool-in-a-flipped-board-builds-it-as-page-space-does
  ;; Page space builds the bool from its parts on the page, where the
  ;; flip turned them over: the path of a union built in the board runs
  ;; the other way, and the points of the bool come in another order
  (let [[data bool-id part-id] (with-bool (board-space-data) :flipped true)
        changes  (board-space-resize data part-id)
        after    (ch/process-changes data (:redo-changes changes))
        expected (page-space-resize data bool-id part-id)
        actual   (page-shape after bool-id)]
    (t/is (content-close? (:content expected) (:content actual))
          (pr-str (:content expected) (:content actual)))
    (t/is (cfpv/geometry-close? :points (:points expected) (:points actual) 1000)
          (pr-str (:points expected) (:points actual)))))

(t/deftest resizing-a-bool-in-a-turned-board-whose-parts-stay-writes-nothing
  ;; Board space builds the bool on the page and brings it back, which
  ;; rounds its path to float32 twice: it keeps the path it stores when
  ;; the new one parts from it by that alone
  (let [[data _ part-id] (with-bool (board-space-data))]
    (t/is (empty? (:redo-changes (board-space-resize data part-id))))))

(t/deftest resizing-an-svg-group-over-stored-objects-moves-its-viewbox-as-page-space-does
  ;; A builder given the stored objects, as the drop of a gesture
  ;; commits them, does the same once it knows they are in board space
  (let [[data group-id path-id] (with-svg-group (board-space-data))
        changes  (-> (pcb/empty-changes nil page-id)
                     (pcb/with-objects (stored-objects data))
                     (pcb/with-board-space-objects)
                     (pcb/resize-parents [path-id]))
        after    (ch/process-changes data (:redo-changes changes))
        expected (page-space-resize data group-id path-id)]
    (t/is (grc/close-rect? (:svg-viewbox expected) (:svg-viewbox (page-shape after group-id)))
          (pr-str (:svg-viewbox expected) (:svg-viewbox (page-shape after group-id))))))
