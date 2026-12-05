;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS SUBSIDIARY SL

(ns common-tests.types-shape-tree-test
  (:require
   [app.common.files.board-space :as cfbs]
   [app.common.files.page-view :as cfpv]
   [app.common.geom.matrix :as gmt]
   [app.common.geom.point :as gpt]
   [app.common.geom.shapes :as gsh]
   [app.common.types.shape :as cts]
   [app.common.types.shape-tree :as ctt]
   [app.common.uuid :as uuid]
   [clojure.test :as t]))

(defn- make-frame
  [id parent-id shapes x y width height show-content]
  {:id id
   :type :frame
   :parent-id parent-id
   :frame-id parent-id
   :shapes (vec shapes)
   :x x
   :y y
   :width width
   :height height
   :rotation nil
   :hidden false
   :blocked false
   :show-content show-content})

(t/deftest top-nested-frame-clip-content-test
  (t/testing "board A (clip) contains a wider board B; point inside both resolves to B"
    (let [a-id     (uuid/next)
          b-id     (uuid/next)
          objects  {a-id (make-frame a-id uuid/zero [b-id] 0 0 200 200 false)
                    b-id (make-frame b-id a-id [] 50 50 300 300 false)}
          position (gpt/point 150 150)
          result   (ctt/top-nested-frame objects position)]
      (t/is (= b-id result))))

  (t/testing "point inside B but outside A's clipped bounds is not reachable at all"
    (let [a-id     (uuid/next)
          b-id     (uuid/next)
          objects  {a-id (make-frame a-id uuid/zero [b-id] 0 0 200 200 false)
                    b-id (make-frame b-id a-id [] 50 50 300 300 false)}
          position (gpt/point 300 300)
          result   (ctt/top-nested-frame objects position)]
      ;; Outside A (the clip ancestor) and B's visible/clipped region there is
      ;; not visible either, so no frame should be resolved at that point.
      (t/is (= uuid/zero result))))

  (t/testing "with show-content true on A, the same point can resolve into B"
    (let [a-id     (uuid/next)
          b-id     (uuid/next)
          objects  {a-id (make-frame a-id uuid/zero [b-id] 0 0 200 200 true)
                    b-id (make-frame b-id a-id [] 50 50 300 300 false)}
          position (gpt/point 300 300)
          result   (ctt/top-nested-frame objects position)]
      (t/is (= b-id result)))))

(t/deftest add-shape-without-root-test
  (t/testing "a missing parent does not create a root entry"
    (let [id        (uuid/next)
          container {:objects {}}
          result    (ctt/add-shape id {:type :rect} container nil nil nil false)]
      (t/is (= #{id} (set (keys (:objects result)))))
      (t/is (= uuid/zero (get-in result [:objects id :parent-id])))
      (t/is (not (contains? (:objects result) uuid/zero)))))

  (t/testing "a root shape does not list itself"
    (let [result (ctt/add-shape uuid/zero {:type :frame :shapes []} {:objects {}}
                                uuid/zero uuid/zero nil false)]
      (t/is (= [] (get-in result [:objects uuid/zero :shapes])))))

  (t/testing "a shape replaces a stub root without the root listing itself"
    (let [child  (uuid/next)
          result (ctt/add-shape uuid/zero {:type :frame :shapes [child]}
                                {:objects {uuid/zero {:shapes [child]}}}
                                uuid/zero uuid/zero nil false)]
      (t/is (= [child] (get-in result [:objects uuid/zero :shapes]))))))

;; --- Frames by position

(def ^:private board-ids
  {:a (uuid/next) :b (uuid/next) :c (uuid/next) :d (uuid/next)
   :e (uuid/next) :f (uuid/next)})

(defn- make-board
  [id parent-id x y w h angle show-content children]
  (let [tf (gmt/rotate-matrix angle)]
    (assoc (cts/setup-shape {:id id :type :frame :name "Board"
                             :frame-id parent-id :parent-id parent-id
                             :x x :y y :width w :height h :rotation angle
                             :transform tf :transform-inverse (gmt/inverse tf)
                             :show-content show-content})
           :shapes children)))

(defn- page-space-boards
  "Boards made in the spaces of their parents, then converted to page
  space: A holds a rotated B, which holds C; D overlaps A and holds E,
  which spills out of D; F is a flipped board on the root."
  []
  (let [{:keys [a b c d e f]} board-ids
        flipped (make-board f uuid/zero 700 50 120 90 0 false [])
        center  (gsh/shape->center flipped)]
    (cfbs/objects->page-space
     {uuid/zero {:id uuid/zero :type :frame :frame-id uuid/zero :parent-id uuid/zero
                 :shapes [a d f]}
      a (make-board a uuid/zero 0 0 400 300 0 false [b])
      b (make-board b a 50 40 200 150 30 false [c])
      c (make-board c b 20 20 60 50 0 false [])
      d (make-board d uuid/zero 300 200 250 200 10 true [e])
      e (make-board e d 150 120 200 150 0 false [])
      f (gsh/apply-transform flipped (gmt/scale-matrix (gpt/point -1 1) center))})))

(def ^:private clipped-by-ancestor?
  @#'ctt/clipped-by-ancestor?)

(defn- frames-at-linear
  "Ids of the frames that hold `position`, tested one by one."
  [objects position]
  (->> (ctt/get-frames objects)
       (filter #(and (gsh/has-point? % position)
                     (not (clipped-by-ancestor? objects % position))))
       (map :id)
       (set)))

(def ^:private probe-points
  ;; Off the round coordinates of the boards, so that float error at an
  ;; edge does not decide a test
  (for [x (range -30.37 900 17.3)
        y (range -30.61 500 13.9)]
    (gpt/point x y)))

(t/deftest frames-by-position-match-a-linear-scan
  (let [objects (page-space-boards)
        view    (cfpv/page-objects (cfbs/objects->board-space objects))]
    (doseq [position probe-points]
      (let [expected (frames-at-linear objects position)]
        (t/is (= expected (set (map :id (ctt/get-frames-by-position objects position))))
              (str "page space at " position))
        (t/is (= expected (set (map :id (ctt/get-frames-by-position view position))))
              (str "page view at " position))
        (t/is (= (ctt/top-nested-frame objects position)
                 (ctt/top-nested-frame view position))
              (str "top frame at " position))))))

(t/deftest frames-by-position-follow-a-moved-board
  (let [{:keys [a b c]} board-ids
        objects  (page-space-boards)
        view     (cfpv/page-objects (cfbs/objects->board-space objects))
        inside-c (gsh/shape->center (get view c))
        _        (t/is (= c (ctt/top-nested-frame view inside-c)))
        moved    (gsh/apply-transform (get view a) (gmt/translate-matrix (gpt/point 0 1000)))
        view'    (cfpv/page-objects (cfpv/stored-objects (assoc view a moved)))]
    (t/testing "the old place of the board holds no frame"
      (t/is (= uuid/zero (ctt/top-nested-frame view' inside-c))))
    (t/testing "its contents moved with it"
      (t/is (= c (ctt/top-nested-frame view' (gpt/add inside-c (gpt/point 0 1000)))))
      (t/is (= #{a b c}
               (set (map :id (ctt/get-frames-by-position
                              view' (gpt/add inside-c (gpt/point 0 1000))))))))))

(t/deftest top-nested-frame-takes-an-excluded-predicate
  (let [{:keys [a b c]} board-ids
        objects  (page-space-boards)
        inside-c (gsh/shape->center (get objects c))]
    (t/is (= c (ctt/top-nested-frame objects inside-c)))
    (t/is (= b (ctt/top-nested-frame objects inside-c #{c})))
    (t/is (= b (ctt/top-nested-frame objects inside-c #(= % c))))
    (t/is (= a (ctt/top-nested-frame objects inside-c #(contains? #{b c} %))))))

;; --- Structure epochs

(t/deftest geometry-only-changes-set-geometry-or-regroup
  (let [id (uuid/next)]
    (t/is (ctt/geometry-only-changes?
           [{:type :mod-obj :id id :operations [{:type :set :attr :x :val 10}
                                                {:type :set :attr :selrect :val nil}]}
            {:type :reg-objects :shapes [id]}]))
    (t/is (not (ctt/geometry-only-changes?
                [{:type :mod-obj :id id :operations [{:type :set :attr :fills :val []}]}]))
          "a style")
    (t/is (not (ctt/geometry-only-changes?
                [{:type :mod-obj :id id :operations [{:type :set-touched :touched nil}]}]))
          "touched flags")
    (t/is (not (ctt/geometry-only-changes? [{:type :add-obj :id id}]))
          "a new shape")
    (t/is (not (ctt/geometry-only-changes? [{:type :mov-objects :shapes [id]}]))
          "a move in the tree")))

(defn- page-file
  [objects]
  {:pages-index {:page {:objects objects}}})

(defn- page-objects
  [file]
  (get-in file [:pages-index :page :objects]))

(t/deftest page-index-keeps-the-epoch-through-geometry-changes
  (let [{:keys [a]} board-ids
        file      (page-file (page-space-boards))
        file      (ctt/update-object-indices file :page)
        moved     (update file :pages-index update :page update :objects
                          assoc-in [a :x] 10)
        geometry  [{:type :mod-obj :id a :operations [{:type :set :attr :x :val 10}]}]
        style     [{:type :mod-obj :id a :operations [{:type :set :attr :fills :val []}]}]
        epoch     (ctt/structure-epoch (page-objects file))]
    #?(:cljs
       (do
         (t/is (some? epoch))
         (t/testing "geometry changes keep the epoch"
           (t/is (identical? epoch (ctt/structure-epoch
                                    (page-objects (ctt/update-object-indices moved :page file geometry))))))
         (t/testing "other changes start a new one"
           (t/is (not (identical? epoch (ctt/structure-epoch
                                         (page-objects (ctt/update-object-indices moved :page file style)))))))
         (t/testing "without changes, a new one"
           (t/is (not (identical? epoch (ctt/structure-epoch
                                         (page-objects (ctt/update-object-indices moved :page)))))))
         (t/testing "objects changed outside the index have none"
           (t/is (nil? (ctt/structure-epoch (page-objects moved))))))
       :clj
       (t/is (nil? epoch) "the backend keeps no epochs"))))

(t/deftest memoize-structure-runs-again-on-a-new-epoch
  (let [{:keys [a]} board-ids
        calls     (atom 0)
        f         (ctt/memoize-structure (fn [objects] (swap! calls inc) (count objects)))
        file      (ctt/update-object-indices (page-file (page-space-boards)) :page)
        moved     (update file :pages-index update :page update :objects
                          assoc-in [a :x] 10)
        geometry  [{:type :mod-obj :id a :operations [{:type :set :attr :x :val 10}]}]
        style     [{:type :mod-obj :id a :operations [{:type :set :attr :fills :val []}]}]]
    (f (page-objects file))
    (f (page-objects (ctt/update-object-indices moved :page file geometry)))
    (t/is (= #?(:cljs 1 :clj 2) @calls) "geometry changes reuse the result")
    (f (page-objects (ctt/update-object-indices moved :page file style)))
    (t/is (= #?(:cljs 2 :clj 3) @calls))))
