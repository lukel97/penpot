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
   [app.common.geom.rect :as grc]
   [app.common.geom.shapes :as gsh]
   [app.common.types.modifiers :as ctm]
   [app.common.types.shape :as cts]
   [app.common.uuid :as uuid]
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
