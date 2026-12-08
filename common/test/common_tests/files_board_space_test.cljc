;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS SUBSIDIARY SL

(ns common-tests.files-board-space-test
  (:require
   [app.common.data :as d]
   [app.common.features :as ffeat]
   [app.common.files.board-space :as cfbs]
   [app.common.files.changes :as ch]
   [app.common.geom.board-space :as gbs]
   [app.common.geom.matrix :as gmt]
   [app.common.geom.point :as gpt]
   [app.common.geom.rect :as grc]
   [app.common.geom.shapes :as gsh]
   [app.common.math :as mth]
   [app.common.test-helpers.shapes :as ths]
   [app.common.types.file :as ctf]
   [app.common.types.modifiers :as ctm]
   [app.common.types.path :as path]
   [app.common.types.path.impl :as path.impl]
   [app.common.types.shape :as cts]
   [app.common.uuid :as uuid]
   [clojure.test :as t]))

(def ^:private page-id (uuid/next))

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

(defn- shape-close?
  [a b]
  (and (mth/close? (-> a :selrect :x) (-> b :selrect :x) 1e-6)
       (mth/close? (-> a :selrect :y) (-> b :selrect :y) 1e-6)
       (mth/close? (-> a :selrect :width) (-> b :selrect :width) 1e-6)
       (gmt/close? (:transform a) (:transform b))
       (every? true? (map (fn [p q] (and (mth/close? (:x p) (:x q) 1e-6)
                                         (mth/close? (:y p) (:y q) 1e-6)))
                          (:points a) (:points b)))))

(defn- points-close?
  ([a b]
   (points-close? a b 1e-6))
  ([a b tolerance]
   (every? true? (map (fn [p q] (and (mth/close? (:x p) (:x q) tolerance)
                                     (mth/close? (:y p) (:y q) tolerance)))
                      (:points a) (:points b)))))

(def ^:private ids
  {:board (uuid/next) :nested (uuid/next) :in-board (uuid/next) :in-nested (uuid/next)
   :other (uuid/next) :top (uuid/next)})

(defn- page-space-objects
  "A rotated board holding a rect and a rotated nested board with a
  rect, an unrotated second board, and a rect on the root, all with
  page-space geometry."
  []
  (let [{:keys [board nested in-board in-nested other top]} ids
        board-shape  (make-board board uuid/zero 100 100 400 300 30 [in-board nested])
        nested-local (make-board nested board 50 60 120 80 15 [in-nested])
        rect-local   (make-rect in-board board 10 20 30 40)
        inner-local  (make-rect in-nested nested 5 5 10 10)
        local        {uuid/zero  {:id uuid/zero :type :frame :frame-id uuid/zero :parent-id uuid/zero
                                  :shapes [board other top]}
                      board      board-shape
                      nested     nested-local
                      in-board   rect-local
                      in-nested  inner-local
                      other      (make-board other uuid/zero 900 100 100 100 0 [])
                      top        (make-rect top uuid/zero 1 2 3 4)}]
    (cfbs/objects->page-space local)))

(t/deftest objects-round-trip-between-spaces
  (let [objects (page-space-objects)
        board   (cfbs/objects->board-space objects)
        back    (cfbs/objects->page-space board)]
    (t/is (every? (fn [id] (shape-close? (get objects id) (get back id)))
                  (remove #{uuid/zero} (keys objects))))))

(t/deftest a-part-converts-as-the-whole-gives-it
  ;; The nested board's subtree, converted alone with the frame chains of
  ;; the whole, matches the same shapes of the whole converted.
  (let [board   (cfbs/objects->board-space (page-space-objects))
        whole   (cfbs/objects->page-space board)
        part    (select-keys board [(:nested ids) (:in-nested ids)])
        result  (cfbs/objects->page-space part board)]
    (t/is (= (set (keys part)) (set (keys result))))
    (t/is (= (get whole (:nested ids)) (get result (:nested ids))))
    (t/is (= (get whole (:in-nested ids)) (get result (:in-nested ids))))
    (t/testing "without the whole, the part lacks its frame chain"
      (t/is (not= (get whole (:in-nested ids))
                  (get (cfbs/objects->page-space part) (:in-nested ids)))))))

(t/deftest board-space-leaves-root-shapes-alone
  (let [objects (page-space-objects)
        board   (cfbs/objects->board-space objects)]
    (t/is (identical? (get objects (:top ids)) (get board (:top ids))))
    (t/is (identical? (get objects (:board ids)) (get board (:board ids))))))

(t/deftest children-of-a-board-are-stored-relative-to-it
  (let [objects (page-space-objects)
        board   (cfbs/objects->board-space objects)
        rect    (get board (:in-board ids))]
    (t/is (mth/close? 10 (-> rect :selrect :x) 1e-9))
    (t/is (mth/close? 20 (-> rect :selrect :y) 1e-9))
    (t/is (mth/close? 0 (:rotation rect) 1e-9))))

(t/deftest a-board-in-its-own-frame-still-holds-its-contents
  ;; A broken board names itself as its frame. It stays on the page, and
  ;; its contents, met after it, still move into its space.
  (let [board-id (uuid/next)
        rect-id  (uuid/next)
        board    (-> (make-board board-id uuid/zero 100 100 400 300 0 [rect-id])
                     (assoc :frame-id board-id))
        objects  (array-map
                  uuid/zero {:id uuid/zero :type :frame :frame-id uuid/zero
                             :parent-id uuid/zero :shapes [board-id]}
                  board-id  board
                  rect-id   (make-rect rect-id board-id 110 120 30 40))
        result   (cfbs/objects->board-space objects)]
    (t/is (identical? board (get result board-id)))
    (t/is (mth/close? 10 (-> result (get rect-id) :selrect :x) 1e-9))
    (t/is (mth/close? 20 (-> result (get rect-id) :selrect :y) 1e-9))))

(t/deftest a-board-in-its-own-frame-comes-back-where-it-was
  (let [board-id (uuid/next)
        rect-id  (uuid/next)
        board    (-> (make-board board-id uuid/zero 100 100 400 300 30 [rect-id])
                     (assoc :frame-id board-id))
        objects  (array-map
                  uuid/zero {:id uuid/zero :type :frame :frame-id uuid/zero
                             :parent-id uuid/zero :shapes [board-id]}
                  board-id  board
                  rect-id   (make-rect rect-id board-id 110 120 30 40))
        result   (cfbs/objects->page-space (cfbs/objects->board-space objects))]
    (t/is (identical? board (get result board-id)))
    (t/is (mth/close? 110 (-> result (get rect-id) :selrect :x) 1e-9))
    (t/is (mth/close? 120 (-> result (get rect-id) :selrect :y) 1e-9))))

(defn- make-data
  [objects]
  (binding [ffeat/*current* #{"components/v2"}]
    (-> (ctf/make-file-data (uuid/next) page-id)
        (assoc-in [:pages-index page-id :objects] objects))))

(t/deftest data-conversion-marks-the-data
  (let [data  (make-data (page-space-objects))
        board (cfbs/data->board-space data)]
    (t/is (cfbs/board-space-data? board))
    (t/is (not (cfbs/board-space-data? (cfbs/data->page-space board))))))

(t/deftest data-without-options-converts-back-without-options
  (let [data (dissoc (make-data (page-space-objects)) :options)]
    (t/is (not (contains? (cfbs/data->page-space (cfbs/data->board-space data)) :options)))))

(t/deftest data-converts-back-with-the-options-it-had
  (let [data (make-data (page-space-objects))]
    (t/is (seq (:options data)))
    (t/is (= (:options data)
             (:options (cfbs/data->page-space (cfbs/data->board-space data)))))))

(t/deftest moving-a-shape-between-boards-keeps-its-page-position
  (let [page-objects (page-space-objects)
        data         (cfbs/data->board-space (make-data page-objects))
        change       {:type :mov-objects :page-id page-id
                      :parent-id (:other ids) :shapes [(:in-nested ids)]}
        moved        (ch/process-changes data [change])
        objects      (get-in moved [:pages-index page-id :objects])
        rect         (get objects (:in-nested ids))
        page-rect    (cfbs/shape->page-space objects rect)]
    (t/is (= (:other ids) (:frame-id rect)))
    (t/is (shape-close? (get page-objects (:in-nested ids)) page-rect))))

(defn- skew-board
  "`page-objects` with the board and its contents resized by 1.4, 0.7
  along the page axes, from the top-left corner of the board's box: the
  turned board skews, and so does the board in it."
  [page-objects]
  (let [rect      (gsh/shapes->rect [(get page-objects (:board ids))])
        modifiers (ctm/resize-modifiers (gpt/point 1.4 0.7) (gpt/point (:x rect) (:y rect)))]
    (reduce (fn [objects id]
              (update objects id gsh/transform-shape modifiers))
            page-objects
            (map ids [:board :nested :in-board :in-nested]))))

(t/deftest moving-a-shape-between-skewed-boards-keeps-its-page-labels
  ;; The turn of the product of two matrices that skew is not the sum
  ;; of their turns
  (let [page-objects (skew-board (page-space-objects))
        data         (cfbs/data->board-space (make-data page-objects))
        change       {:type :mov-objects :page-id page-id
                      :parent-id (:nested ids) :shapes [(:in-board ids)]}
        moved        (ch/process-changes data [change])
        objects      (get-in moved [:pages-index page-id :objects])
        before       (get page-objects (:in-board ids))
        after        (cfbs/shape->page-space objects (get objects (:in-board ids)))]
    (t/is (= (:nested ids) (:frame-id after)))
    (t/is (shape-close? before after))
    (t/is (mth/close? (:rotation before) (:rotation after) 1e-6)
          (pr-str (:rotation before) (:rotation after)))
    (t/is (= (true? (:flip-x before)) (true? (:flip-x after))))
    (t/is (= (true? (:flip-y before)) (true? (:flip-y after))))))

(t/deftest a-regenerated-group-in-a-flipped-board-has-no-page-flips
  ;; Page space clears the flips of a group it regenerates from its
  ;; contents, and so does board space: a plain group has the same flips
  ;; in every space
  (let [board-id   (uuid/next)
        group-id   (uuid/next)
        rect-id    (uuid/next)
        flip       (gmt/matrix -1 0 0 1 0 0)
        board      (assoc (cts/setup-shape {:id board-id :type :frame :name "Board"
                                            :frame-id uuid/zero :parent-id uuid/zero
                                            :x 100 :y 100 :width 200 :height 100
                                            :flip-x true :transform flip :transform-inverse flip})
                          :shapes [group-id])
        group      (assoc (cts/setup-shape {:id group-id :type :group :name "Group"
                                            :frame-id board-id :parent-id board-id
                                            :x 10 :y 20 :width 30 :height 40})
                          :shapes [rect-id])
        rect       (assoc (make-rect rect-id board-id 10 20 30 40) :parent-id group-id)
        local      {uuid/zero {:id uuid/zero :type :frame :frame-id uuid/zero :parent-id uuid/zero
                               :shapes [board-id]}
                    board-id  board
                    group-id  group
                    rect-id   rect}
        page-data  (make-data (cfbs/objects->page-space local))
        data       (cfbs/data->board-space page-data)
        change     {:type :reg-objects :page-id page-id :shapes [rect-id]}
        in-page    (get-in (ch/process-changes page-data [change]) [:pages-index page-id :objects group-id])
        objects    (get-in (ch/process-changes data [change]) [:pages-index page-id :objects])
        from-board (cfbs/shape->page-space objects (get objects group-id))]
    (t/is (not (:flip-x in-page)))
    (t/is (not (:flip-x from-board)))
    (t/is (not (:flip-y from-board)))
    (t/is (mth/close? (d/nilv (:rotation in-page) 0) (d/nilv (:rotation from-board) 0) 1e-6))))

(t/deftest a-regenerated-svg-group-in-a-turned-and-flipped-board-moves-its-viewbox-as-on-the-page
  ;; Board space stores `:svg-viewbox` as page space does, so a group
  ;; that takes its path's box moves its viewbox by the offsets of that
  ;; box on the page: in a turned and flipped board they are not the
  ;; offsets in the board
  (let [board-id   (uuid/next)
        group-id   (uuid/next)
        path-id    (uuid/next)
        tf         (gmt/multiply (gmt/rotate-matrix 30) (gmt/matrix -1 0 0 1 0 0))
        board      (assoc (cts/setup-shape {:id board-id :type :frame :name "Board"
                                            :frame-id uuid/zero :parent-id uuid/zero
                                            :x 100 :y 100 :width 200 :height 100
                                            :flip-x true :rotation 330
                                            :transform tf :transform-inverse (gmt/inverse tf)})
                          :shapes [group-id])
        group      (assoc (cts/setup-shape {:id group-id :type :group :name "Icon"
                                            :frame-id board-id :parent-id board-id
                                            :x 10 :y 20 :width 24 :height 24})
                          :shapes [path-id]
                          :svg-viewbox (grc/make-rect 0 0 24 24))
        path       (assoc (make-rect path-id board-id 12 22 14 12) :parent-id group-id)
        local      {uuid/zero {:id uuid/zero :type :frame :frame-id uuid/zero :parent-id uuid/zero
                               :shapes [board-id]}
                    board-id  board
                    group-id  group
                    path-id   path}
        page-data  (make-data (cfbs/objects->page-space local))
        data       (cfbs/data->board-space page-data)
        change     {:type :reg-objects :page-id page-id :shapes [path-id]}
        in-page    (get-in (ch/process-changes page-data [change]) [:pages-index page-id :objects group-id])
        objects    (get-in (ch/process-changes data [change]) [:pages-index page-id :objects])
        from-board (cfbs/shape->page-space objects (get objects group-id))]
    (t/is (mth/close? 14 (-> from-board :svg-viewbox :width)))
    (t/is (not (mth/close? 2 (-> in-page :svg-viewbox :x))) (pr-str (:svg-viewbox in-page)))
    (t/is (grc/close-rect? (:svg-viewbox in-page) (:svg-viewbox from-board))
          (pr-str (:svg-viewbox in-page) (:svg-viewbox from-board)))
    (t/is (shape-close? in-page from-board))))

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

(defn- bool-in-board-data
  "Page-space file data with a board turned `angle` degrees, flipped on
  x with `:flipped`, at `:at` (`[x y]`, 100 by 100 when missing), that
  holds a bool, the union of two rects, built on the page. Returns
  `[data bool-id part-id]`."
  [angle & {:keys [flipped at]}]
  (let [[bx by]  (or at [100 100])
        board-id (uuid/next)
        bool-id  (uuid/next)
        part-id  (uuid/next)
        other-id (uuid/next)
        tf       (cond-> (gmt/rotate-matrix angle)
                   flipped (gmt/multiply (gmt/matrix -1 0 0 1 0 0)))
        board    (assoc (cts/setup-shape {:id board-id :type :frame :name "Board"
                                          :frame-id uuid/zero :parent-id uuid/zero
                                          :x bx :y by :width 200 :height 100
                                          :rotation angle :flip-x (boolean flipped)
                                          :transform tf :transform-inverse (gmt/inverse tf)})
                        :shapes [bool-id])
        bool     (assoc (cts/setup-shape {:id bool-id :type :bool :bool-type :union :name "Bool"
                                          :frame-id board-id :parent-id board-id
                                          :x 10 :y 10 :width 30 :height 25})
                        :shapes [part-id other-id])
        part     (assoc (make-rect part-id board-id 10 10 20 20) :parent-id bool-id)
        other    (assoc (make-rect other-id board-id 20 15 20 20) :parent-id bool-id)
        local    {uuid/zero {:id uuid/zero :type :frame :frame-id uuid/zero :parent-id uuid/zero
                             :shapes [board-id]}
                  board-id  board
                  bool-id   bool
                  part-id   part
                  other-id  other}
        objects  (cfbs/objects->page-space local)
        objects  (assoc objects bool-id (path/update-bool-shape (get objects bool-id) objects))]
    [(make-data objects) bool-id part-id]))

(t/deftest a-regenerated-bool-in-a-flipped-board-runs-as-on-the-page
  ;; Page space builds the bool from its parts on the page, where the
  ;; flip turned them over: the path of a union built in the board runs
  ;; the other way, and the points of the bool come in another order
  (let [[page-data bool-id part-id] (bool-in-board-data 30 :flipped true)
        data       (cfbs/data->board-space page-data)
        change     {:type :reg-objects :page-id page-id :shapes [part-id]}
        in-page    (get-in (ch/process-changes page-data [change]) [:pages-index page-id :objects bool-id])
        objects    (get-in (ch/process-changes data [change]) [:pages-index page-id :objects])
        from-board (cfbs/shape->page-space objects (get objects bool-id))]
    (t/is (content-close? (:content in-page) (:content from-board))
          (pr-str (:content in-page) (:content from-board)))
    ;; The bool stays as stored when its points part from the ones built
    ;; on the page by the rounding of the conversion alone: their order
    ;; tells
    (t/is (points-close? in-page from-board 1e-3) (pr-str (:points in-page) (:points from-board)))))

(t/deftest a-regenerated-bool-in-a-turned-board-keeps-its-path-when-its-parts-stay
  ;; Board space builds the bool on the page and brings it back, which
  ;; rounds its path to float32 twice: it keeps the path it stores when
  ;; the new one parts from it by that alone
  (let [[page-data bool-id part-id] (bool-in-board-data 30)
        data    (cfbs/data->board-space page-data)
        objects (get-in data [:pages-index page-id :objects])
        change  {:type :reg-objects :page-id page-id :shapes [part-id]}
        after   (get-in (ch/process-changes data [change]) [:pages-index page-id :objects bool-id])]
    (t/is (= (:content (get objects bool-id)) (:content after)))))

(defn- turn-board
  "Board-space `data` with the board of the shape `id` turned `angle`
  degrees around its centre."
  [data id angle]
  (let [board-id (get-in data [:pages-index page-id :objects id :frame-id])]
    (update-in data [:pages-index page-id :objects board-id]
               (fn [board]
                 (gsh/transform-shape board (ctm/rotation-modifiers board (gsh/shape->center board) angle))))))

(t/deftest a-regenerated-bool-far-from-the-origin-stays-as-stored-when-its-board-turns
  ;; The way to the page and back rounds the path and the box at the
  ;; size of their page values: far from the origin, that parts them
  ;; from the stored ones by more than a tolerance in the board allows
  (let [[page-data bool-id part-id] (bool-in-board-data 41 :at [25000 10000])
        data    (turn-board (cfbs/data->board-space page-data) bool-id 60)
        objects (get-in data [:pages-index page-id :objects])
        change  {:type :reg-objects :page-id page-id :shapes [part-id]}
        after   (get-in (ch/process-changes data [change]) [:pages-index page-id :objects bool-id])]
    (t/is (= (get objects bool-id) after))))

(defn- closed-bool-content
  "The path `path/calc-bool-content` gives `shape` in `objects`, with a
  close path that ends each subpath and holds the numbers `slots` in
  its slots, which no segment type reads: render-wasm closes the
  subpaths of the bools it makes and leaves numbers there."
  [slots shape objects]
  (let [content (path/calc-bool-content shape objects)
        close   (into [4] slots)
        raw     (mapv (fn [index]
                        (path.impl/-lookup content index
                                           (fn [type c1x c1y c2x c2y x y]
                                             [(case type :move-to 1 :line-to 2 :curve-to 3) c1x c1y c2x c2y x y])))
                      (range (count content)))]
    (ths/sample-raw-path-content
     (cond-> (reduce (fn [result segment]
                       (if (and (= 1 (nth segment 0)) (seq result))
                         (conj result close segment)
                         (conj result segment)))
                     []
                     raw)
       (seq raw) (conj close)))))

(t/deftest a-regenerated-bool-with-numbers-in-its-close-paths-stays-as-stored-when-its-board-turns
  ;; render-wasm leaves other numbers in the close paths each time it
  ;; makes a bool: the comparison reads the slots each segment type
  ;; reads alone
  (let [calls (atom 0)]
    (with-redefs [path/wasm:calc-bool-content
                  (fn [shape objects]
                    (let [n (swap! calls inc)]
                      (closed-bool-content [(- n 31.5) 412 7 0.25 (+ n 60) 50] shape objects)))]
      (let [[page-data bool-id part-id] (bool-in-board-data 30)
            data    (turn-board (cfbs/data->board-space page-data) bool-id 60)
            objects (get-in data [:pages-index page-id :objects])
            change  {:type :reg-objects :page-id page-id :shapes [part-id]}
            after   (get-in (ch/process-changes data [change]) [:pages-index page-id :objects bool-id])]
        (t/is (= 2 @calls))
        (t/is (= (get objects bool-id) after))))))

(t/deftest a-regenerated-bool-far-from-the-origin-takes-the-path-of-a-moved-part
  (let [[page-data bool-id part-id] (bool-in-board-data 30 :at [25000 10000])
        data    (update-in (cfbs/data->board-space page-data) [:pages-index page-id :objects part-id]
                           #(gsh/transform-shape % (ctm/move-modifiers (gpt/point 0.05 0))))
        objects (get-in data [:pages-index page-id :objects])
        change  {:type :reg-objects :page-id page-id :shapes [part-id]}
        after   (get-in (ch/process-changes data [change]) [:pages-index page-id :objects bool-id])]
    (t/is (not= (:content (get objects bool-id)) (:content after)))))

(t/deftest moving-a-shape-in-page-space-data-keeps-its-values
  (let [data    (make-data (page-space-objects))
        change  {:type :mov-objects :page-id page-id
                 :parent-id (:other ids) :shapes [(:in-nested ids)]}
        moved   (ch/process-changes data [change])
        before  (get-in data [:pages-index page-id :objects (:in-nested ids)])
        after   (get-in moved [:pages-index page-id :objects (:in-nested ids)])]
    (t/is (= (:selrect before) (:selrect after)))
    (t/is (= (:points before) (:points after)))))

(t/deftest moving-a-board-to-the-root-keeps-its-contents-in-its-space
  (let [page-objects (page-space-objects)
        data         (cfbs/data->board-space (make-data page-objects))
        change       {:type :mov-objects :page-id page-id
                      :parent-id uuid/zero :shapes [(:nested ids)]}
        moved        (ch/process-changes data [change])
        before       (get-in data [:pages-index page-id :objects])
        objects      (get-in moved [:pages-index page-id :objects])]
    (t/is (identical? (get before (:in-nested ids)) (get objects (:in-nested ids))))
    (t/is (shape-close? (get page-objects (:nested ids))
                        (get objects (:nested ids))))
    (t/is (shape-close? (get page-objects (:in-nested ids))
                        (cfbs/shape->page-space objects (get objects (:in-nested ids)))))))

(t/deftest write-back-keeps-untouched-shapes
  (let [stored (page-space-objects)
        before (cfbs/objects->board-space stored)
        after  (update before (:in-board ids) assoc :name "Renamed")
        result (cfbs/write-back-objects stored before after)]
    (t/is (identical? (get stored (:in-nested ids)) (get result (:in-nested ids))))
    (t/is (= "Renamed" (get-in result [(:in-board ids) :name])))
    (t/is (identical? (get-in stored [(:in-board ids) :selrect])
                      (get-in result [(:in-board ids) :selrect])))))

(t/deftest write-back-moves-the-contents-of-a-moved-board
  (let [stored (page-space-objects)
        before (cfbs/objects->board-space stored)
        shift  (gmt/translate-matrix 50 0)
        after  (update before (:board ids) gbs/transform-geometry shift)
        result (cfbs/write-back-objects stored before after)]
    (t/is (shape-close? (gbs/transform-geometry (get stored (:in-nested ids)) shift)
                        (get result (:in-nested ids))))
    (t/is (shape-close? (gbs/transform-geometry (get stored (:in-board ids)) shift)
                        (get result (:in-board ids))))
    (t/is (identical? (get stored (:other ids)) (get result (:other ids))))))

(t/deftest write-back-keeps-children-of-a-renamed-board
  (let [stored (page-space-objects)
        before (cfbs/objects->board-space stored)
        after  (assoc-in before [(:board ids) :name] "Renamed")
        result (cfbs/write-back-objects stored before after)]
    (t/is (identical? (get stored (:in-board ids)) (get result (:in-board ids))))))

(t/deftest write-back-removes-deleted-shapes
  (let [stored (page-space-objects)
        before (cfbs/objects->board-space stored)
        after  (dissoc before (:top ids))
        result (cfbs/write-back-objects stored before after)]
    (t/is (not (contains? result (:top ids))))))

(t/deftest world-matrices-give-the-page-geometry-of-each-space
  (let [page-objects (page-space-objects)
        objects      (cfbs/objects->board-space page-objects)
        world        (cfbs/world-matrices objects)]
    (t/is (nil? (world uuid/zero)))
    (t/is (shape-close? (get page-objects (:in-nested ids))
                        (gbs/transform-geometry (get objects (:in-nested ids)) (world (:nested ids)))))
    (t/is (gmt/close? (gbs/get-frame-world-matrix objects (:board ids))
                      (world (:board ids))))))

(t/deftest page-changed-ids-add-the-contents-of-a-moved-board
  (let [before (cfbs/objects->board-space (page-space-objects))
        after  (-> before
                   (update (:board ids) gbs/transform-geometry (gmt/translate-matrix 5 0))
                   (assoc-in [(:other ids) :name] "Renamed"))]
    (t/is (= #{(:board ids) (:in-board ids) (:nested ids) (:in-nested ids) (:other ids)}
             (cfbs/page-changed-ids before after [(:board ids) (:other ids)])))))

(t/deftest page-changed-ids-keep-the-contents-of-a-renamed-board
  (let [before (cfbs/objects->board-space (page-space-objects))
        after  (assoc-in before [(:board ids) :name] "Renamed")]
    (t/is (= #{(:board ids)}
             (cfbs/page-changed-ids before after [(:board ids)])))))

(t/deftest page-transforms-of-a-moved-board-write-the-board-only
  (let [objects    (cfbs/objects->board-space (page-space-objects))
        shift      (gmt/translate-matrix 50 20)
        transforms (into {} (map (fn [id] [(get ids id) shift]))
                         [:board :nested :in-board :in-nested])
        local      (cfbs/page-transforms->board objects transforms)]
    (t/is (= #{(:board ids)} (set (keys local))))
    (t/is (gmt/close? shift (get local (:board ids))))))

(t/deftest page-transforms-of-a-shape-apply-in-its-board-space
  (let [page-objects (page-space-objects)
        objects      (cfbs/objects->board-space page-objects)
        shift        (gmt/translate-matrix 10 0)
        rect-id      (:in-nested ids)
        local        (cfbs/page-transforms->board objects {rect-id shift})
        moved        (gsh/apply-transform (get objects rect-id) (get local rect-id))]
    (t/is (= #{rect-id} (set (keys local))))
    (t/is (shape-close? (gbs/transform-geometry (get page-objects rect-id) shift)
                        (cfbs/shape->page-space objects moved)))))

(t/deftest page-transforms-of-a-resized-board-keep-its-contents-on-the-page
  ;; Scaling the nested board about its page origin changes its space, so
  ;; its rect, which the gesture leaves in place (an identity entry, as
  ;; render-wasm gives it), needs a local transform.
  (let [page-objects (page-space-objects)
        objects      (cfbs/objects->board-space page-objects)
        nested       (get page-objects (:nested ids))
        origin       (first (:points nested))
        scale        (gmt/scale-matrix (gpt/point 2 1) origin)
        rect-id      (:in-nested ids)
        local        (cfbs/page-transforms->board objects {(:nested ids) scale
                                                           rect-id (gmt/matrix)})
        objects'     (reduce-kv (fn [objects id mtx]
                                  (update objects id gsh/apply-transform mtx))
                                objects
                                local)]
    ;; The skewed board can split the rect's geometry into selrect and
    ;; transform another way, so compare where its corners land.
    (t/is (= #{(:nested ids) rect-id} (set (keys local))))
    (t/is (points-close? (get page-objects rect-id)
                         (cfbs/shape->page-space objects' (get objects' rect-id))))))

(t/deftest world-after-gives-the-space-a-shape-lands-in
  ;; Squashing a shape gives a transform with no inverse, so `W'` cannot
  ;; come from the shape's own entry: it comes from its frames
  (let [page-objects (page-space-objects)
        objects      (cfbs/objects->board-space page-objects)
        nested       (get page-objects (:nested ids))
        turn         (gmt/rotate-matrix 15 (gsh/shape->center nested))
        rect-id      (:in-nested ids)
        squash       (gmt/scale-matrix (gpt/point 0 0) (first (:points (get page-objects rect-id))))
        before       (gbs/get-shape-world-matrix objects (get objects rect-id))
        still        (cfbs/world-after-fn objects {rect-id squash})
        turned       (cfbs/world-after-fn objects {(:nested ids) turn rect-id turn})]
    (t/is (gmt/close? before (still rect-id)) "the rect's board stays where it was")
    (t/is (gmt/close? (gmt/multiply turn before) (turned rect-id)) "the rect's board turns with the gesture")
    (t/is (nil? ((cfbs/world-after-fn objects {}) (:other ids))) "a shape on the root has the identity")))

(t/deftest frame-member-ids-stop-at-nested-boards
  (let [objects (page-space-objects)]
    (t/is (= #{(:in-board ids) (:nested ids)}
             (set (cfbs/frame-member-ids objects (:board ids)))))
    (t/is (= [(:in-nested ids)] (cfbs/frame-member-ids objects (:nested ids))))
    (t/is (= [] (cfbs/frame-member-ids objects (:other ids))))))

(t/deftest write-back-board-keeps-untouched-geometry
  (let [before (page-space-objects)
        stored (cfbs/objects->board-space before)
        after  (assoc-in before [(:board ids) :name] "Renamed")
        result (cfbs/write-back-board stored before after)]
    (t/is (= "Renamed" (get-in result [(:board ids) :name])))
    (t/is (identical? (get stored (:in-board ids)) (get result (:in-board ids))))
    (t/is (identical? (get-in stored [(:board ids) :selrect])
                      (get-in result [(:board ids) :selrect])))))

(t/deftest write-back-board-stores-changes-in-board-space
  (let [before (page-space-objects)
        stored (cfbs/objects->board-space before)
        shift  (gmt/translate-matrix 0 25)
        moved  (into [(:board ids)] [(:in-board ids) (:nested ids) (:in-nested ids)])
        after  (reduce (fn [objects id] (update objects id gbs/transform-geometry shift))
                       before
                       moved)
        result (cfbs/write-back-board stored before after)
        back   (cfbs/objects->page-space result)]
    (t/testing "the page view of the result is the new page-space data"
      (doseq [id moved]
        (t/is (shape-close? (get after id) (get back id)))))
    (t/testing "contents that follow their board keep their stored values"
      (t/is (shape-close? (get stored (:in-nested ids)) (get result (:in-nested ids)))))))

(t/deftest write-back-board-keeps-contents-of-a-board-moved-alone
  (let [before (page-space-objects)
        stored (cfbs/objects->board-space before)
        after  (update before (:board ids) gbs/transform-geometry (gmt/translate-matrix 0 25))
        result (cfbs/write-back-board stored before after)
        back   (cfbs/objects->page-space result)]
    (doseq [id [(:in-board ids) (:nested ids) (:in-nested ids)]]
      (t/is (shape-close? (get before id) (get back id))))))

(t/deftest write-back-board-removes-deleted-shapes
  (let [before (page-space-objects)
        stored (cfbs/objects->board-space before)
        after  (dissoc before (:top ids))
        result (cfbs/write-back-board stored before after)]
    (t/is (not (contains? result (:top ids))))))
