;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS SUBSIDIARY SL

(ns common-tests.types-shape-tree-test
  (:require
   [app.common.geom.point :as gpt]
   [app.common.geom.shapes :as gsh]
   [app.common.types.modifiers :as ctm]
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

;; --- Frames index

(def ^:private a-id   (uuid/custom 1 1))
(def ^:private a1-id  (uuid/custom 1 2))
(def ^:private a1a-id (uuid/custom 1 3))
(def ^:private a2-id  (uuid/custom 1 4))
(def ^:private g-id   (uuid/custom 1 5))
(def ^:private ag-id  (uuid/custom 1 6))
(def ^:private b-id   (uuid/custom 1 7))
(def ^:private b1-id  (uuid/custom 1 8))
(def ^:private r-id   (uuid/custom 1 9))
(def ^:private r1-id  (uuid/custom 1 10))
(def ^:private h-id   (uuid/custom 1 11))
(def ^:private k-id   (uuid/custom 1 12))
(def ^:private f-id   (uuid/custom 1 13))
(def ^:private f1-id  (uuid/custom 1 14))
(def ^:private f2-id  (uuid/custom 1 15))
(def ^:private n-id   (uuid/custom 1 16))

(defn- make-board
  [id parent-id frame-id x y width height & {:as attrs}]
  (cts/setup-shape (merge {:id id
                           :type :frame
                           :parent-id parent-id
                           :frame-id frame-id
                           :x x
                           :y y
                           :width width
                           :height height
                           :shapes []}
                          attrs)))

(defn- rotate
  [shape angle]
  (gsh/transform-shape shape (ctm/rotation-modifiers shape (gsh/shape->center shape) angle)))

(def ^:private scene
  "Boards that cover the cases the lookup handles. Children are listed
  bottom to top, as in `:shapes`."
  (let [root (make-board uuid/zero uuid/zero uuid/zero 0 0 0.01 0.01
                         :shapes [a-id b-id r-id h-id k-id f-id n-id])]
    {uuid/zero root
     ;; A clips its content: A2 sticks out of it, and AG sits in a group
     a-id   (make-board a-id uuid/zero uuid/zero 0 0 400 400
                        :show-content false :shapes [a1-id a2-id g-id])
     a1-id  (make-board a1-id a-id a-id 50 50 200 200
                        :show-content true :shapes [a1a-id])
     a1a-id (make-board a1a-id a1-id a1-id 100 100 50 50)
     a2-id  (make-board a2-id a-id a-id 300 300 300 300)
     g-id   (cts/setup-shape {:id g-id :type :group :parent-id a-id :frame-id a-id
                              :x 0 :y 280 :width 100 :height 100 :shapes [ag-id]})
     ag-id  (make-board ag-id g-id a-id 20 300 50 50)
     ;; B overlaps A, above it, and does not clip B1
     b-id   (make-board b-id uuid/zero uuid/zero 200 200 400 400
                        :show-content true :shapes [b1-id])
     b1-id  (make-board b1-id b-id b-id 500 500 200 200)
     ;; R is rotated
     r-id   (rotate (make-board r-id uuid/zero uuid/zero 700 0 200 200
                                :show-content false :shapes [r1-id])
                    30)
     r1-id  (make-board r1-id r-id r-id 775 75 50 50)
     h-id   (make-board h-id uuid/zero uuid/zero 0 700 100 100 :hidden true)
     k-id   (make-board k-id uuid/zero uuid/zero 150 700 100 100 :blocked true)
     ;; F is a flex layout whose bottom child has the higher z-index
     f-id   (make-board f-id uuid/zero uuid/zero 300 700 300 100
                        :layout :flex :show-content true :shapes [f1-id f2-id])
     f1-id  (make-board f1-id f-id f-id 320 710 100 80 :layout-item-z-index 1)
     f2-id  (make-board f2-id f-id f-id 380 710 100 80)
     ;; N has a non-finite corner point
     n-id   (-> (make-board n-id uuid/zero uuid/zero 700 700 100 100)
                (update :points assoc 2 (gpt/point ##Inf 800)))}))

(def ^:private scene-positions
  "A grid over the whole scene. Its step divides every board edge, so
  it also probes the edges themselves."
  (for [x (range -20 950 10)
        y (range -20 850 10)]
    (gpt/point x y)))

(defn- get-frame-ids-by-position
  [objects position]
  (mapv :id (ctt/get-frames-by-position objects position)))

(t/deftest frames-index-same-results-test
  (let [objects (ctt/start-page-index scene)
        frames  (ctt/get-frames objects)
        indexed (ctt/with-frames-index objects frames)]
    (t/testing "the index finds every board of the scene somewhere"
      (t/is (= (set (map :id frames))
               (into #{} (mapcat #(get-frame-ids-by-position indexed %)) scene-positions))))

    (doseq [position scene-positions]
      (t/testing (str "at " position)
        (t/is (= (get-frame-ids-by-position objects position)
                 (get-frame-ids-by-position indexed position)))
        (t/is (= (ctt/top-nested-frame objects position)
                 (ctt/top-nested-frame indexed position)))
        (t/is (= (ctt/top-nested-frame objects position #{a1-id b1-id})
                 (ctt/top-nested-frame indexed position #{a1-id b1-id})))
        (t/is (= (ctt/top-nested-frame objects position nil true)
                 (ctt/top-nested-frame indexed position nil true)))))))

(t/deftest frames-index-excluded-frames-test
  (let [objects  (ctt/start-page-index scene)
        excluded #{a1-id r-id f1-id}
        frames   (into [] (remove #(contains? excluded (:id %))) (ctt/get-frames objects))
        ;; How a drag limited the candidates before `with-frames-index`
        limited  (vary-meta objects assoc ::ctt/index-frames frames)
        indexed  (ctt/with-frames-index objects frames)]
    (doseq [position scene-positions]
      (t/testing (str "at " position)
        (t/is (= (get-frame-ids-by-position limited position)
                 (get-frame-ids-by-position indexed position)))
        (t/is (= (ctt/top-nested-frame limited position)
                 (ctt/top-nested-frame indexed position)))
        (t/is (= (ctt/top-nested-frame limited position nil true)
                 (ctt/top-nested-frame indexed position nil true)))))))

(t/deftest frames-index-expected-boards-test
  (let [objects (ctt/start-page-index scene)
        indexed (ctt/with-frames-index objects (ctt/get-frames objects))
        lookup  #(ctt/top-nested-frame indexed (gpt/point %1 %2))]
    (t/testing "overlapping boards resolve to the one on top"
      (t/is (= b-id (lookup 350 250))))
    (t/testing "nested boards resolve to the deepest one"
      (t/is (= a1a-id (lookup 120 120))))
    (t/testing "a board is not found where an ancestor clips it"
      (t/is (= b-id (lookup 450 450))))
    (t/testing "a board in a group is not reached from its parent board"
      (t/is (= a-id (lookup 40 320))))
    (t/testing "a rotated board is found inside its polygon only"
      (t/is (= r1-id (lookup 800 100)))
      (t/is (= uuid/zero (lookup 702 2))))
    (t/testing "hidden boards are skipped, and blocked ones unless read-only"
      (t/is (= uuid/zero (lookup 50 750)))
      (t/is (= uuid/zero (lookup 200 750)))
      (t/is (= k-id (ctt/top-nested-frame indexed (gpt/point 200 750) nil true))))
    (t/testing "a board with non-finite points is still tested"
      (t/is (= n-id (lookup 750 750))))
    (t/testing "excluded boards are skipped"
      (let [indexed (ctt/with-frames-index objects
                      (remove #(= a1-id (:id %)) (ctt/get-frames objects)))]
        (t/is (= a-id (ctt/top-nested-frame indexed (gpt/point 120 120))))))
    (t/testing "a nil position finds nothing"
      (t/is (empty? (ctt/get-frames-by-position indexed nil)))
      (t/is (= uuid/zero (ctt/top-nested-frame indexed nil))))))

(t/deftest frames-index-replaced-index-frames-test
  (t/testing "replacing `::index-frames` after `with-frames-index` drops the index"
    (let [objects (ctt/start-page-index scene)
          indexed (ctt/with-frames-index objects (ctt/get-frames objects))
          limited (vary-meta indexed assoc ::ctt/index-frames
                             (into [] (remove #(= b-id (:id %))) (ctt/get-frames objects)))]
      (t/is (= b-id (ctt/top-nested-frame indexed (gpt/point 350 250))))
      (t/is (= a-id (ctt/top-nested-frame limited (gpt/point 350 250)))))))
