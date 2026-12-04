;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS SUBSIDIARY SL

(ns frontend-tests.worker.selection-test
  "The selection index answers the same on board-space objects as on
  their page-space form."
  (:require
   [app.common.files.board-space :as cfbs]
   [app.common.files.builder :as fb]
   [app.common.geom.matrix :as gmt]
   [app.common.geom.point :as gpt]
   [app.common.geom.rect :as grc]
   [app.common.geom.shapes :as gsh]
   [app.common.types.modifiers :as ctm]
   [app.common.types.path :as path]
   [app.common.types.shape :as cts]
   [app.common.uuid :as uuid]
   [app.worker.impl :as impl]
   [app.worker.index :as idx]
   [app.worker.selection :as selection]
   [cljs.test :as t :include-macros true]))

(t/use-fixtures :each
  {:before #(reset! idx/state {:pages-index {}})
   :after  #(reset! idx/state {:pages-index {}})})

(def ^:private ids
  (into {}
        (map (fn [label] [label (uuid/next)]))
        [:board :in-board :hidden :group :group-a :group-b :masked :mask
         :masked-content :nested :in-nested :outline :path :copy :open
         :spill :top]))

(defn- sample-shape
  "A shape `label` of `type` inside `parent` (a label, nil for the root)
  whose frame is `frame` (a label, nil for the root)."
  [label type parent frame x y w h & {:as attrs}]
  (merge (cts/setup-shape {:id (get ids label) :type type :name (name label)
                           :parent-id (if parent (get ids parent) uuid/zero)
                           :frame-id (if frame (get ids frame) uuid/zero)
                           :x x :y y :width w :height h})
         attrs))

(defn- sample-path
  [label parent frame x y]
  (let [content (path/content [{:command :move-to :params {:x x :y y}}
                               {:command :line-to :params {:x (+ x 60) :y (+ y 20)}}
                               {:command :line-to :params {:x (+ x 10) :y (+ y 40)}}
                               {:command :close-path :params {}}])]
    (cts/setup-shape {:id (get ids label) :type :path :name (name label)
                      :parent-id (get ids parent) :frame-id (get ids frame)
                      :content content
                      :selrect (path/calc-selrect content)
                      :points (-> content path/calc-selrect grc/rect->points)})))

(defn- rotate-around
  [shape center angle]
  (gsh/transform-shape shape (ctm/rotation-modifiers shape center angle)))

(defn- page-objects
  "Page-space objects: a board turned by 30 degrees that holds a rect, a
  hidden rect, a group, a masked group, a nested board whose rect sticks
  out of it, a rect with strokes and no fills, a path and a copy of a
  component; a board that shows its content, with a rect sticking out
  of it; and a rect on the root."
  []
  (let [ids-of (fn [& labels] (mapv ids labels))
        board  (sample-shape :board :frame nil nil 100 100 400 300
                             :shapes (ids-of :in-board :hidden :group :masked :nested
                                             :outline :path :copy))
        center (gsh/shape->center board)
        turned [board
                (sample-shape :in-board :rect :board :board 120 130 50 20)
                (sample-shape :hidden :rect :board :board 200 130 40 40 :hidden true)
                (sample-shape :group :group :board :board 120 200 100 40
                              :shapes (ids-of :group-a :group-b))
                (sample-shape :group-a :rect :group :board 120 200 40 40)
                (sample-shape :group-b :rect :group :board 180 200 40 40)
                (sample-shape :masked :group :board :board 260 130 80 80
                              :masked-group true :shapes (ids-of :mask :masked-content))
                (sample-shape :mask :rect :masked :board 260 130 40 40)
                (sample-shape :masked-content :rect :masked :board 260 130 80 80)
                (sample-shape :nested :frame :board :board 250 220 120 60
                              :shapes (ids-of :in-nested))
                (sample-shape :in-nested :rect :nested :nested 340 240 60 20)
                (sample-shape :outline :rect :board :board 130 260 60 40
                              :fills [] :strokes [{:stroke-width 4 :stroke-alignment :center}])
                (sample-path :path :board :board 400 140)
                (sample-shape :copy :rect :board :board 420 300 40 40
                              :component-id (uuid/next))]
        others [(sample-shape :open :frame nil nil 650 100 150 150
                              :show-content true :shapes (ids-of :spill))
                (sample-shape :spill :rect :open :open 760 200 80 80)
                (sample-shape :top :rect nil nil 600 450 30 30)]
        root   (-> (fb/create-state)
                   (fb/add-file {:name "Test"})
                   (fb/add-page {:name "Page"})
                   (fb/get-current-page)
                   (get-in [:objects uuid/zero])
                   (assoc :shapes (ids-of :board :open :top)))]
    (as-> {uuid/zero root} $
      (reduce #(assoc %1 (:id %2) (rotate-around %2 center 30)) $ turned)
      (reduce #(assoc %1 (:id %2) %2) $ others))))

(defn- board-space-page
  []
  {:id (uuid/next) :objects (cfbs/objects->board-space (page-objects))})

(defn- page-space-form
  "`page` with its board-space objects in page space."
  [page]
  (update page :objects cfbs/objects->page-space))

(defn- board-space-index
  ([page]
   (board-space-index page (cfbs/world-matrices (:objects page))))
  ([page world]
   (selection/add-board-space-page {} page world)))

(defn- page-space-index
  [page]
  (selection/add-page {} page))

(def ^:private sweep
  "Rects over the whole sample, small and large."
  (vec (for [x    (range -100 1000 55)
             y    (range -100 800 55)
             size [40 160]]
         (grc/make-rect x y size size))))

(defn- answers
  "The ids each rect of the sweep finds in `index` with the query
  `options`."
  [index page-id options]
  (mapv #(set (selection/query index (assoc options :page-id page-id :rect %))) sweep))

(defn- mismatches
  "The rects where the board-space index of `page` and the page-space
  index of its page form answer differently to the query `options`."
  [page options]
  (let [expected (answers (page-space-index (page-space-form page)) (:id page) options)
        result   (answers (board-space-index page) (:id page) options)]
    (into []
          (remove (fn [[_ e r]] (= e r)))
          (map vector sweep expected result))))

(defn- found
  "Every id some rect of the sweep finds with the query `options` in
  the board-space index of `page`."
  [page options]
  (reduce into #{} (answers (board-space-index page) (:id page) options)))

(t/deftest distance-snap-queries-match-page-space
  ;; Distance snapping asks for the shapes of one frame, boards included
  (let [page    (board-space-page)
        options {:frame-id uuid/zero :include-frames? true}]
    (t/is (= [] (mismatches page options)))
    (t/is (= #{(:board ids) (:open ids) (:top ids)} (found page options)))))

(t/deftest queries-of-a-turned-board-match-page-space
  (let [page    (board-space-page)
        options {:frame-id (:board ids) :include-frames? true}]
    (t/is (= [] (mismatches page options)))
    (t/is (contains? (found page options) (:nested ids)))
    (t/is (not (contains? (found page options) (:in-nested ids))))))

(t/deftest queries-of-a-nested-board-match-page-space
  (let [page    (board-space-page)
        options {:frame-id (:nested ids)}]
    (t/is (= [] (mismatches page options)))
    (t/is (= #{(:in-nested ids)} (found page options)))))

(t/deftest hover-queries-match-page-space
  (let [page (board-space-page)]
    (t/is (= [] (mismatches page {})))
    (t/is (contains? (found page {}) (:group ids)))))

(t/deftest queries-that-ignore-groups-match-page-space
  (let [page    (board-space-page)
        options {:ignore-groups? true :include-frames? true}]
    (t/is (= [] (mismatches page options)))
    (t/is (contains? (found page options) (:group-a ids)))
    (t/is (not (contains? (found page options) (:group ids))))))

(t/deftest full-frame-queries-match-page-space
  (let [page (board-space-page)]
    (t/is (= [] (mismatches page {:full-frame? true :include-frames? true})))
    (t/is (= [] (mismatches page {:full-frame? true :ignore-groups? true :include-frames? true})))))

(t/deftest unclipped-queries-match-page-space
  (let [page    (board-space-page)
        options {:clip-children? false :include-frames? true}]
    (t/is (= [] (mismatches page options)))
    (t/is (contains? (found page options) (:masked-content ids)))))

(t/deftest selrect-queries-match-page-space
  (let [page    (board-space-page)
        options {:using-selrect? true :include-frames? true}]
    (t/is (= [] (mismatches page options)))
    (t/is (contains? (found page options) (:outline ids)))
    (t/is (contains? (found page options) (:path ids)))))

(t/deftest hover-queries-with-boards-match-page-space
  ;; The viewport asks with boards, and without clipping while a key is
  ;; held
  (let [page (board-space-page)]
    (t/is (= [] (mismatches page {:include-frames? true :using-selrect? false})))
    (t/is (= [] (mismatches page {:include-frames? true :clip-children? false
                                  :using-selrect? false})))
    (t/is (contains? (found page {:include-frames? true}) (:nested ids)))))

(t/deftest area-select-queries-match-page-space
  ;; Area selection and the drawing of a board ask for the shapes inside
  ;; a rect by their selrects
  (let [page    (board-space-page)
        options {:include-frames? true :full-frame? true :using-selrect? true}]
    (t/is (= [] (mismatches page options)))
    (t/is (= [] (mismatches page (assoc options :ignore-groups? true))))
    (t/is (contains? (found page options) (:in-board ids)))))

(defn- point-of
  "The point of `shape` at the fractions `fx` of its width and `fy` of
  its height from its top left corner, on the page."
  [shape fx fy]
  (let [[p0 p1 _ p3] (:points shape)]
    (-> p0
        (gpt/add (gpt/scale (gpt/subtract p1 p0) fx))
        (gpt/add (gpt/scale (gpt/subtract p3 p0) fy)))))

(t/deftest clipped-shapes-are-found-inside-their-clip-parents-only
  ;; The left half of `:in-nested` lies inside `:nested`, the right half
  ;; out of it
  (let [page      (board-space-page)
        in-nested (get-in (page-space-form page) [:objects (:in-nested ids)])
        index     (board-space-index page)
        query     #(set (selection/query index {:page-id (:id page)
                                                :rect (grc/center->rect % 2)}))]
    (t/is (contains? (query (point-of in-nested 0.25 0.5)) (:in-nested ids)))
    (t/is (not (contains? (query (point-of in-nested 0.75 0.5)) (:in-nested ids))))))

(t/deftest hidden-shapes-are-never-found
  (let [page (board-space-page)]
    (t/is (not (contains? (found page {}) (:hidden ids))))
    (t/is (not (contains? (found page {:frame-id (:board ids)}) (:hidden ids))))
    (t/is (contains? (found page {:frame-id (:board ids)}) (:in-board ids)))))

(t/deftest an-updated-index-matches-page-space
  (let [page     (board-space-page)
        board-id (:board ids)
        moved    (update-in page [:objects board-id]
                            gsh/apply-transform (gmt/translate-matrix 70 -40))
        changed  (cfbs/page-changed-ids (:objects page) (:objects moved) [board-id])
        index    (-> (board-space-index page)
                     (selection/update-board-space-page
                      moved (cfbs/world-matrices (:objects moved)) changed))
        options  {:include-frames? true}
        expected (answers (page-space-index (page-space-form moved)) (:id page) options)]
    (t/is (= expected (answers index (:id page) options)))
    (t/is (some seq expected))))

(t/deftest frame-filtered-queries-convert-only-the-shapes-they-keep
  ;; The index converts a board-space shape to page space when a query
  ;; reaches it, which asks for the world matrix of the shape's frame
  (let [page   (board-space-page)
        world  (cfbs/world-matrices (:objects page))
        asked  (atom #{})
        index  (board-space-index page (fn [frame-id]
                                         (swap! asked conj frame-id)
                                         (world frame-id)))
        rect   (grc/make-rect -100 -100 1100 900)]
    (reset! asked #{})
    (t/is (= #{(:board ids) (:open ids) (:top ids)}
             (set (selection/query index {:page-id (:id page) :rect rect
                                          :frame-id uuid/zero :include-frames? true}))))
    ;; Only shapes on the root were converted
    (t/is (= #{} (disj @asked uuid/zero)))
    ;; A query that keeps the contents of the boards converts them
    (selection/query index {:page-id (:id page) :rect rect :include-frames? true})
    (t/is (contains? @asked (:nested ids)))))

;; --- Updates after queries

(def ^:private caller-options
  "The flags of the queries the app sends: hover, area selection and
  distance snapping."
  [{:include-frames? true :using-selrect? false}
   {:include-frames? true :clip-children? false :using-selrect? false}
   {:include-frames? true :full-frame? true :using-selrect? true}
   {:include-frames? true :full-frame? true :using-selrect? true :ignore-groups? true}
   {:frame-id uuid/zero :include-frames? true}
   {:frame-id (:board ids) :include-frames? true}
   {:frame-id (:nested ids) :include-frames? true}
   {:frame-id (:open ids) :include-frames? true}])

(defn- worker-answers
  "The ids each rect of the sweep finds in the worker index of the page
  `page-id` with the query `options`, as sets: an update inserts the
  shapes again, after the others."
  [page-id options]
  (mapv #(set (impl/handler (assoc options :cmd :index/query-selection
                                   :page-id page-id :rect %)))
        sweep))

(defn- updated-mismatches
  "Indexes the sample in the worker, queries it so that every entry has
  its page data, applies the changes `make-changes` gives for the
  stored page, and returns the queries where the worker answers
  differently from a new page-space index of the page it stores."
  [make-changes]
  (let [page    (board-space-page)
        page-id (:id page)]
    (impl/handler {:cmd :index/initialize :page page :board-space? true})
    (worker-answers page-id {:include-frames? true})
    (impl/handler {:cmd :index/update :page-id page-id
                   :changes (make-changes page-id (get-in @idx/state [:pages-index page-id]))})
    (let [stored (get-in @idx/state [:pages-index page-id])
          index  (page-space-index (page-space-form stored))]
      (into []
            (remove (fn [options]
                      (= (answers index page-id options)
                         (worker-answers page-id options))))
            caller-options))))

(defn- geometry-change
  "A change that sets the geometry of the shape `label` of `page` to
  the one `f` gives."
  [page-id page label f]
  (let [shape (f (get-in page [:objects (get ids label)]))]
    {:type :mod-obj :id (:id shape) :page-id page-id
     :operations (for [attr [:x :y :width :height :selrect :points :transform
                             :transform-inverse :rotation :flip-x :flip-y]]
                   {:type :set :attr attr :val (get shape attr)})}))

(t/deftest moving-a-board-after-queries-moves-its-contents
  (t/is (= [] (updated-mismatches
               (fn [page-id page]
                 [(geometry-change page-id page :board
                                   #(gsh/apply-transform % (gmt/translate-matrix 70 -40)))])))))

(t/deftest turning-a-nested-board-after-queries-turns-its-contents
  (t/is (= [] (updated-mismatches
               (fn [page-id page]
                 [(geometry-change page-id page :nested
                                   #(rotate-around % (gsh/shape->center %) 45))])))))

(t/deftest moving-a-board-to-the-root-after-queries-changes-its-clip-parents
  (t/is (= [] (updated-mismatches
               (fn [page-id _]
                 [{:type :mov-objects :page-id page-id :parent-id uuid/zero
                   :shapes [(:nested ids)]}])))))

(t/deftest deleting-a-board-after-queries-drops-its-contents
  (t/is (= [] (updated-mismatches
               (fn [page-id _]
                 [{:type :del-obj :page-id page-id :id (:nested ids)}])))))

(t/deftest a-board-that-starts-clipping-after-queries-clips-its-contents
  (t/is (= [] (updated-mismatches
               (fn [page-id _]
                 [{:type :mod-obj :id (:open ids) :page-id page-id
                   :operations [{:type :set :attr :show-content :val false}]}])))))

(t/deftest moving-a-mask-after-queries-moves-the-clip
  (t/is (= [] (updated-mismatches
               (fn [page-id page]
                 [(geometry-change page-id page :mask
                                   #(gsh/apply-transform % (gmt/translate-matrix 25 15)))
                  {:type :reg-objects :page-id page-id :shapes [(:mask ids)]}])))))
