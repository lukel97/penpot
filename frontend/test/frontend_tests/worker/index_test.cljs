;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS SUBSIDIARY SL

(ns frontend-tests.worker.index-test
  (:require
   [app.common.files.board-space :as cfbs]
   [app.common.files.builder :as fb]
   [app.common.files.changes :as ch]
   [app.common.geom.matrix :as gmt]
   [app.common.geom.point :as gpt]
   [app.common.geom.rect :as grc]
   [app.common.geom.shapes :as gsh]
   [app.common.types.modifiers :as ctm]
   [app.common.types.path :as path]
   [app.common.types.shape :as cts]
   [app.common.uuid :as uuid]
   [app.util.quadtree :as qdt]
   [app.worker.impl :as impl]
   [app.worker.index :as idx]
   [cljs.test :as t :include-macros true]
   [clojure.set :as set]))

(t/use-fixtures :each
  {:before #(reset! idx/state {:pages-index {}})})

(defn- make-page
  [name]
  (-> (fb/create-state)
      (fb/add-file {:name "Test"})
      (fb/add-page {:name name})
      (fb/add-shape {:type :rect :x 0 :y 0 :width 100 :height 100})
      (fb/get-current-page)))

(defn- initialize
  [page]
  (impl/handler {:cmd :index/initialize :page page}))

(defn- update-index
  [page-id changes]
  (impl/handler {:cmd :index/update :page-id page-id :changes changes}))

(defn- indexed-ids
  [state]
  {:pages     (set (keys (:pages-index state)))
   :selection (set (keys (::idx/selection state)))
   :snap      (set (keys (::idx/snap state)))})

(defn- add-rect-change
  [page-id shape-id]
  (let [shape (cts/setup-shape {:id shape-id :type :rect
                                :x 200 :y 200 :width 50 :height 50})]
    {:type :add-obj
     :id shape-id
     :page-id page-id
     :parent-id uuid/zero
     :frame-id uuid/zero
     :obj shape}))

(t/deftest finalize-drops-only-that-page
  (let [page-a (make-page "Page A")
        page-b (make-page "Page B")]
    (initialize page-a)
    (initialize page-b)
    (impl/handler {:cmd :index/finalize :page-id (:id page-a)})
    (t/is (= {:pages     #{(:id page-b)}
              :selection #{(:id page-b)}
              :snap      #{(:id page-b)}}
             (indexed-ids @idx/state)))))

(t/deftest finalize-unknown-page-is-noop
  (let [page (make-page "Page 1")]
    (initialize page)
    (let [before @idx/state]
      (impl/handler {:cmd :index/finalize :page-id (uuid/next)})
      (t/is (= before @idx/state)))))

(t/deftest update-ignores-pages-not-indexed
  (let [page    (make-page "Page 1")
        page-id (uuid/next)]
    (initialize page)
    (update-index page-id [(add-rect-change page-id (uuid/next))])
    (t/is (= {:pages     #{(:id page)}
              :selection #{(:id page)}
              :snap      #{(:id page)}}
             (indexed-ids @idx/state)))))

(t/deftest update-drops-indexes-of-deleted-page
  (let [page    (make-page "Page 1")
        page-id (:id page)]
    (initialize page)
    (update-index page-id [{:type :del-page :id page-id :page-id page-id}])
    (t/is (= {:pages #{} :selection #{} :snap #{}}
             (indexed-ids @idx/state)))))

(t/deftest update-indexes-new-shapes-of-indexed-page
  (let [page     (make-page "Page 1")
        page-id  (:id page)
        shape-id (uuid/next)]
    (initialize page)
    (update-index page-id [(add-rect-change page-id shape-id)])
    (t/is (contains? (get-in @idx/state [:pages-index page-id :objects]) shape-id))
    (t/is (contains? (set (impl/handler {:cmd :index/query-selection
                                         :page-id page-id
                                         :rect (grc/make-rect 190 190 70 70)}))
                     shape-id))))

(defn- get-stored-shape
  [page-id shape-id]
  (get-in @idx/state [:pages-index page-id :objects shape-id]))

(t/deftest initialize-stores-a-trimmed-page
  (let [page     (make-page "Page 1")
        shape-id (-> page :objects (dissoc uuid/zero) keys first)]
    (initialize page)
    (t/is (some? (get-stored-shape (:id page) shape-id)))
    (t/is (nil? (:name (get-stored-shape (:id page) shape-id))))))

(t/deftest update-stores-trimmed-fills
  (let [page     (make-page "Page 1")
        page-id  (:id page)
        shape-id (-> page :objects (dissoc uuid/zero) keys first)]
    (initialize page)
    (update-index page-id [{:type :mod-obj :id shape-id :page-id page-id
                            :operations [{:type :set :attr :fills
                                          :val [{:fill-color "#ff0000" :fill-opacity 1}]}]}])
    (t/is (= [{}] (:fills (get-stored-shape page-id shape-id))))))

(t/deftest update-renaming-a-shape-keeps-the-indexes
  (let [page     (make-page "Page 1")
        page-id  (:id page)
        shape-id (-> page :objects (dissoc uuid/zero) keys first)]
    (initialize page)
    (let [before @idx/state]
      (update-index page-id [{:type :mod-obj :id shape-id :page-id page-id
                              :operations [{:type :set :attr :name :val "renamed"}]}])
      (t/is (identical? (::idx/selection before) (::idx/selection @idx/state)))
      (t/is (identical? (::idx/snap before) (::idx/snap @idx/state))))))

(t/deftest update-skips-changes-the-indexes-do-not-read
  (let [page     (make-page "Page 1")
        page-id  (:id page)
        shape-id (-> page :objects (dissoc uuid/zero) keys first)]
    (initialize page)
    (let [before (get-in @idx/state [:pages-index page-id])]
      (update-index page-id [{:type :set-plugin-data :object-type :shape
                              :object-id shape-id :page-id page-id
                              :namespace "ns" :key "k" :value "v"}
                             {:type :mod-page :id page-id :page-id page-id :name "Renamed"}])
      (t/is (= before (get-in @idx/state [:pages-index page-id]))))))

(t/deftest every-change-type-is-replayed-or-skipped
  (let [known (set/union idx/index-change-types idx/skipped-change-types)]
    (t/is (= #{} (set/difference (set (keys (methods ch/process-change))) known))
          "Add the new change type to one set; replaying it may need attributes in `app.worker.trim`")
    (t/is (= #{} (set/intersection idx/index-change-types idx/skipped-change-types)))))

(t/deftest update-skips-unknown-change-types
  (let [page     (make-page "Page 1")
        page-id  (:id page)
        shape-id (-> page :objects (dissoc uuid/zero) keys first)]
    (initialize page)
    (let [before (get-in @idx/state [:pages-index page-id])]
      (update-index page-id [{:type :unknown-change :id shape-id :page-id page-id}])
      (t/is (= before (get-in @idx/state [:pages-index page-id]))))))

(defn- board-space-page
  "A page with a board at (100, 100) holding a rect at (10, 10) in the
  board's space."
  [board-id rect-id]
  (let [board (assoc (cts/setup-shape {:id board-id :type :frame :name "Board"
                                       :frame-id uuid/zero :parent-id uuid/zero
                                       :x 100 :y 100 :width 200 :height 200})
                     :shapes [rect-id])
        rect  (cts/setup-shape {:id rect-id :type :rect :name "Rect"
                                :frame-id board-id :parent-id board-id
                                :x 10 :y 10 :width 20 :height 20})
        page  (make-page "Page 1")]
    (-> page
        (update-in [:objects uuid/zero :shapes] conj board-id)
        (update :objects assoc board-id board rect-id rect))))

(defn- query-selection
  [page-id rect]
  (set (impl/handler {:cmd :index/query-selection :page-id page-id :rect rect})))

(t/deftest board-space-pages-index-page-geometry
  (let [board-id (uuid/next)
        rect-id  (uuid/next)
        page     (board-space-page board-id rect-id)]
    (impl/handler {:cmd :index/initialize :page page :board-space? true})
    (t/is (contains? (query-selection (:id page) (grc/make-rect 105 105 30 30)) rect-id))
    (t/is (not (contains? (query-selection (:id page) (grc/make-rect 5 5 30 30)) rect-id)))))

(t/deftest board-space-index-moves-board-contents-with-the-board
  (let [board-id (uuid/next)
        rect-id  (uuid/next)
        page     (board-space-page board-id rect-id)
        page-id  (:id page)
        moved    (-> (get-in page [:objects board-id])
                     (gsh/apply-transform (gmt/translate-matrix 500 0)))]
    (impl/handler {:cmd :index/initialize :page page :board-space? true})
    (update-index page-id [{:type :mod-obj :id board-id :page-id page-id
                            :operations (for [attr [:x :y :selrect :points]]
                                          {:type :set :attr attr :val (get moved attr)})}])
    (t/is (contains? (query-selection page-id (grc/make-rect 605 105 30 30)) rect-id))
    (t/is (not (contains? (query-selection page-id (grc/make-rect 105 105 30 30)) rect-id)))))

;; --- Board-space indexes read the same page as page-space ones

(def ^:private sample-ids
  {:board (uuid/next) :in-board (uuid/next) :text (uuid/next)
   :nested (uuid/next) :in-nested (uuid/next) :top (uuid/next)
   :guide (uuid/next)})

(defn- sample-shape
  [label type parent-label x y w h & {:as attrs}]
  (let [parent-id (if parent-label (get sample-ids parent-label) uuid/zero)]
    (merge (cts/setup-shape {:id (get sample-ids label) :type type :name (name label)
                             :frame-id parent-id :parent-id parent-id
                             :x x :y y :width w :height h})
           attrs)))

(defn- rotate-shape
  [shape angle]
  (gsh/transform-shape shape (ctm/rotation-modifiers shape (gsh/shape->center shape) angle)))

(defn- sample-board-space-page
  "A board-space page: a rotated board holding a rect, a text and a
  nested board with a grid, a guide and a rect, and a rect on the root."
  []
  (let [{:keys [board in-board text nested in-nested top guide]} sample-ids
        page    (make-page "Board space")
        objects {board     (-> (sample-shape :board :frame nil 100 100 400 300
                                             :shapes [in-board text nested])
                               (rotate-shape 30))
                 in-board  (sample-shape :in-board :rect :board 120 130 50 20)
                 text      (sample-shape :text :text :board 300 150 80 20
                                         :position-data [{:x 300 :y 170 :width 60 :height 20
                                                          :text "Text"}])
                 nested    (sample-shape :nested :frame :board 250 200 120 80
                                         :shapes [in-nested]
                                         :grids [{:type :square :display true
                                                  :params {:size 20}}])
                 in-nested (sample-shape :in-nested :rect :nested 260 210 20 20)
                 top       (sample-shape :top :rect nil 600 50 30 30)}]
    (-> page
        (update-in [:objects uuid/zero :shapes] into [board top])
        (update :objects merge objects)
        (update :objects cfbs/objects->board-space)
        (assoc :guides {guide {:id guide :axis :x :position 280 :frame-id nested}}))))

(defn- indexes-of
  "The snap points and the selection answers of the indexes of `page`."
  [page board-space?]
  (reset! idx/state {:pages-index {}})
  (impl/handler {:cmd :index/initialize :page page :board-space? board-space?})
  (let [page-id (:id page)]
    {:snap      (update-vals (get-in @idx/state [::idx/snap page-id]) :objects-data)
     :selection (into {}
                      (for [x (range -100 1000 60)
                            y (range -100 800 60)
                            :let [rect (grc/make-rect x y 70 70)]]
                        [[x y] (set (impl/handler {:cmd :index/query-selection :page-id page-id
                                                   :rect rect :include-frames? true}))]))}))

(t/deftest board-space-indexes-match-the-page-space-ones
  (let [page      (sample-board-space-page)
        reference (update page :objects cfbs/objects->page-space)
        result    (indexes-of page true)
        expected  (indexes-of reference false)]
    (t/is (= (:snap expected) (:snap result)))
    (t/is (= (:selection expected) (:selection result)))
    ;; The sample is found where its page geometry is
    (t/is (some seq (vals (:selection result))))))

(t/deftest an-updated-board-space-index-matches-a-new-one
  (let [page      (sample-board-space-page)
        page-id   (:id page)
        board-id  (:board sample-ids)
        moved     (-> (get-in page [:objects board-id])
                      (gsh/apply-transform (gmt/translate-matrix 70 -40)))
        changes   [{:type :mod-obj :id board-id :page-id page-id
                    :operations (for [attr [:x :y :selrect :points]]
                                  {:type :set :attr attr :val (get moved attr)})}]
        expected  (indexes-of (assoc-in page [:objects board-id] moved) true)]
    (reset! idx/state {:pages-index {}})
    (impl/handler {:cmd :index/initialize :page page :board-space? true})
    (update-index page-id changes)
    (let [snap      (update-vals (get-in @idx/state [::idx/snap page-id]) :objects-data)
          selection (into {}
                          (for [[[x y] _] (:selection expected)]
                            [[x y] (set (impl/handler {:cmd :index/query-selection :page-id page-id
                                                       :rect (grc/make-rect x y 70 70)
                                                       :include-frames? true}))]))]
      (t/is (= (:snap expected) snap))
      (t/is (= (:selection expected) selection)))))

;; --- Nested, turned and flipped boards

(def ^:private nested-ids
  (into {} (map (fn [label] [label (uuid/next)]))
        [:turned :turned-rect :turned-text :turned-path :inner :inner-rect
         :turned-inner :turned-inner-rect :flipped :flipped-rect :flipped-inner
         :flipped-inner-circle :plain :plain-inner :group :group-rect :top]))

(defn- nested-shape
  "A shape of the nested sample, in page space. `frame` and `parent` are
  labels, nil for the root."
  [label type frame parent x y w h & {:as attrs}]
  (let [id-of #(if (some? %) (get nested-ids %) uuid/zero)]
    (merge (cts/setup-shape {:id (id-of label) :type type :name (name label)
                             :frame-id (id-of frame) :parent-id (id-of parent)
                             :x x :y y :width w :height h})
           attrs)))

(defn- children
  [& labels]
  (mapv nested-ids labels))

(defn- flip-shape
  [shape scale]
  (gsh/transform-shape shape (ctm/resize-modifiers scale (gsh/shape->center shape))))

(defn- nested-board-space-page
  "A board-space page with boards nested up to three deep: a turned
  board holding a plain board that holds a turned board, a board flipped
  on x holding one flipped on y, and plain boards whose spaces are
  translations, one holding a group."
  []
  (let [ids     nested-ids
        content (path/content [{:command :move-to :params {:x 140 :y 330}}
                               {:command :line-to :params {:x 200 :y 360}}
                               {:command :line-to :params {:x 150 :y 390}}])
        shapes  [(-> (nested-shape :turned :frame nil nil 100 100 420 320
                                   :shapes (children :turned-rect :turned-text :turned-path :inner))
                     (rotate-shape 30))
                 (nested-shape :turned-rect :rect :turned :turned 121 133 51 23)
                 (nested-shape :turned-text :text :turned :turned 301 152 83 21
                               :position-data [{:x 301 :y 173 :width 61 :height 21
                                                :text "Text"}])
                 (cts/setup-shape {:id (:turned-path ids) :type :path :name "turned-path"
                                   :frame-id (:turned ids) :parent-id (:turned ids)
                                   :content content})
                 (nested-shape :inner :frame :turned :turned 251 203 163 117
                               :shapes (children :inner-rect :turned-inner)
                               :grids [{:type :square :display true :params {:size 20}}])
                 (nested-shape :inner-rect :rect :inner :inner 262 213 21 19)
                 (-> (nested-shape :turned-inner :frame :inner :inner 300 240 70 50
                                   :shapes (children :turned-inner-rect))
                     (rotate-shape 45))
                 (nested-shape :turned-inner-rect :rect :turned-inner :turned-inner 311 251 17 13)
                 (-> (nested-shape :flipped :frame nil nil 600 400 300 200
                                   :shapes (children :flipped-rect :flipped-inner))
                     (flip-shape (gpt/point -1 1)))
                 (nested-shape :flipped-rect :rect :flipped :flipped 611 412 41 27)
                 (-> (nested-shape :flipped-inner :frame :flipped :flipped 700 450 150 100
                                   :shapes (children :flipped-inner-circle))
                     (flip-shape (gpt/point 1 -1)))
                 (nested-shape :flipped-inner-circle :circle :flipped-inner :flipped-inner
                               712 463 31 29)
                 (nested-shape :plain :frame nil nil 1000 100 300 300 :shapes (children :plain-inner))
                 (nested-shape :plain-inner :frame :plain :plain 1050 150 200 200 :shapes (children :group))
                 (nested-shape :group :group :plain-inner :plain-inner 1070 170 40 40
                               :shapes (children :group-rect))
                 (nested-shape :group-rect :rect :plain-inner :group 1070 170 40 40)
                 (nested-shape :top :rect nil nil 50 650 30 30)]
        objects (into {} (map (juxt :id identity)) shapes)]
    (-> (make-page "Nested")
        (update-in [:objects uuid/zero :shapes] into (mapv ids [:turned :flipped :plain :top]))
        (update :objects merge objects)
        (update :objects cfbs/objects->board-space))))

(defn- kept-geometry
  "The page geometry the selection index of the indexed page keeps for
  each shape and its clip parents. A board-space entry gives it on
  deref; it keeps no `:frame`, which no query reads."
  [page-id]
  (let [index (get-in @idx/state [::idx/selection page-id :index])
        geom  #(select-keys % [:x :y :selrect :points :transform :rotation :flip-x :flip-y
                               :content :position-data])]
    (into {}
          (map (fn [^js node]
                 (let [entry (.-data node)
                       data  (if (implements? IDeref entry) (deref entry) entry)]
                   [(.-id node) {:shape        (geom data)
                                 :clip-parents (mapv geom (:clip-parents data))}])))
          (qdt/search index #js {:x -1e6 :y -1e6 :width 2e6 :height 2e6}))))

(defn- nested-indexes
  "The snap points, the selection answers and the kept page geometry of
  the indexes of the indexed page `page-id`."
  [page-id]
  {:snap      (update-vals (get-in @idx/state [::idx/snap page-id]) :objects-data)
   :geometry  (kept-geometry page-id)
   :selection (into {}
                    (for [x (range -97 1400 61)
                          y (range -97 800 61)
                          :let [rect (grc/make-rect x y 73 73)]]
                      [[x y] (set (impl/handler {:cmd :index/query-selection :page-id page-id
                                                 :rect rect :include-frames? true}))]))})

(defn- nested-indexes-of
  "The snap points, the selection answers and the kept page geometry of
  new indexes of `page`."
  [page board-space?]
  (reset! idx/state {:pages-index {}})
  (impl/handler {:cmd :index/initialize :page page :board-space? board-space?})
  (nested-indexes (:id page)))

(t/deftest board-space-indexes-match-on-nested-turned-and-flipped-boards
  (let [page      (nested-board-space-page)
        reference (update page :objects cfbs/objects->page-space)
        result    (nested-indexes-of page true)
        expected  (nested-indexes-of reference false)]
    (t/is (= (:snap expected) (:snap result)))
    (t/is (= (:geometry expected) (:geometry result)))
    (t/is (= (:selection expected) (:selection result)))
    ;; Every shape of the sample is indexed and found somewhere
    (t/is (set/subset? (set (vals nested-ids)) (set (keys (:geometry result)))))
    (t/is (set/subset? (set (vals nested-ids)) (reduce into #{} (vals (:selection result)))))))

(t/deftest updated-indexes-match-new-ones-on-nested-turned-and-flipped-boards
  ;; Moving a board moves its contents on the page: the update reads them
  ;; through their new world matrices
  (doseq [label [:flipped :turned-inner :plain]]
    (let [page     (nested-board-space-page)
          page-id  (:id page)
          board-id (get nested-ids label)
          moved    (-> (get-in page [:objects board-id])
                       (gsh/apply-transform (gmt/translate-matrix 70 -40)))
          expected (nested-indexes-of (assoc-in page [:objects board-id] moved) true)]
      (reset! idx/state {:pages-index {}})
      (impl/handler {:cmd :index/initialize :page page :board-space? true})
      (update-index page-id [{:type :mod-obj :id board-id :page-id page-id
                              :operations (for [attr [:x :y :selrect :points]]
                                            {:type :set :attr attr :val (get moved attr)})}])
      (let [result (nested-indexes page-id)]
        (t/is (= (:snap expected) (:snap result)) (name label))
        (t/is (= (:geometry expected) (:geometry result)) (name label))
        (t/is (= (:selection expected) (:selection result)) (name label))))))

;; --- World lookup

(defn- new-instance
  "A new instance of the uuid `id`, nil for nil."
  [id]
  (some-> id str uuid/uuid))

(t/deftest world-lookup-gives-the-matrices-of-world-matrices
  ;; Every frame id of the nested sample, ids that name no board, and a
  ;; board that names itself as its frame, asked twice and then through
  ;; new id instances, as a page whose shapes share no instance asks
  (let [plain-id  (:plain nested-ids)
        objects   (-> (nested-board-space-page)
                      :objects
                      (assoc-in [plain-id :frame-id] plain-id))
        world     (cfbs/world-matrices objects)
        lookup    (idx/world-lookup objects)
        frame-ids (concat [nil uuid/zero (uuid/next) (:group nested-ids)]
                          (map :frame-id (vals objects))
                          (keys objects))]
    (doseq [frame-id (concat frame-ids frame-ids (map new-instance frame-ids))]
      (t/is (= (world frame-id) (lookup frame-id)) (str frame-id)))
    ;; The sample holds boards in turned, flipped and moved spaces
    (t/is (= 7 (count (into #{} (keep lookup) (keys objects)))))))

(t/deftest world-lookup-ends-on-a-frame-cycle
  ;; Broken data: two boards that name each other as their frame. Asked
  ;; in the same order through the same id instances, both functions cut
  ;; the product at the same depth
  (let [a       (uuid/next)
        b       (uuid/next)
        board   (fn [id frame-id x]
                  (cts/setup-shape {:id id :type :frame :name "Board"
                                    :frame-id frame-id :parent-id frame-id
                                    :x x :y 20 :width 100 :height 50}))
        objects {a (board a b 10) b (board b a 30)}
        world   (cfbs/world-matrices objects)
        lookup  (idx/world-lookup objects)]
    (doseq [frame-id [a b a b]]
      (t/is (= (world frame-id) (lookup frame-id))))
    (t/is (some? (lookup a)))))
