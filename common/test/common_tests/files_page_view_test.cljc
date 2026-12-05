;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS SUBSIDIARY SL

(ns common-tests.files-page-view-test
  (:require
   [app.common.features :as ffeat]
   [app.common.files.board-space :as cfbs]
   [app.common.files.page-view :as cfpv]
   [app.common.geom.matrix :as gmt]
   [app.common.geom.point :as gpt]
   [app.common.geom.shapes :as gsh]
   [app.common.math :as mth]
   [app.common.test-helpers.shapes :as ths]
   [app.common.transit :as tr]
   [app.common.types.file :as ctf]
   [app.common.types.path :as path]
   [app.common.types.shape :as cts]
   [app.common.uuid :as uuid]
   [clojure.test :as t]))

(def ^:private ids
  {:board (uuid/next) :nested (uuid/next) :in-board (uuid/next) :in-nested (uuid/next)
   :flipped (uuid/next) :in-flipped (uuid/next) :path (uuid/next) :top (uuid/next)})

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

(defn- make-path
  [id frame-id]
  (let [content (path/content [{:command :move-to :params {:x 10 :y 10}}
                               {:command :line-to :params {:x 60 :y 30}}
                               {:command :line-to :params {:x 20 :y 50}}
                               {:command :close-path :params {}}])]
    (cts/setup-shape {:id id :type :path :name "Path"
                      :frame-id frame-id :parent-id frame-id
                      :content content
                      :selrect (path/calc-selrect content)
                      :points (-> content path/calc-selrect gsh/rect->points)})))

(defn- flip-board
  "The board flipped on x around its center, as a resize by -1 does."
  [board]
  (let [center (gsh/shape->center board)
        mtx    (gmt/scale-matrix (gpt/point -1 1) center)]
    (gsh/apply-transform board mtx)))

(defn- page-space-objects
  "Page-space objects: a rotated board holding a rect, a path and a
  rotated nested board with a rect; a flipped board with a rect; and a
  rect on the root. The shapes are made in their boards' spaces, then
  converted to page space."
  []
  (let [{:keys [board nested in-board in-nested flipped in-flipped path top]} ids]
    (cfbs/objects->page-space
     {uuid/zero  {:id uuid/zero :type :frame :frame-id uuid/zero :parent-id uuid/zero
                  :shapes [board flipped top]}
      board      (make-board board uuid/zero 100 100 400 300 30 [in-board nested path])
      nested     (make-board nested board 50 60 120 80 15 [in-nested])
      in-board   (make-rect in-board board 10 20 30 40)
      in-nested  (make-rect in-nested nested 5 5 10 10)
      path       (make-path path board)
      flipped    (flip-board (make-board flipped uuid/zero 900 100 200 100 0 [in-flipped]))
      in-flipped (make-rect in-flipped flipped 20 10 40 30)
      top        (make-rect top uuid/zero 1 2 3 4)})))

(def ^:private geometry-attrs
  [:x :y :selrect :points :transform :transform-inverse :rotation :content])

(defn- page-close?
  "True when the geometry of `a` and `b` agrees within the float error
  of a conversion."
  [a b]
  (every? (fn [attr]
            (cfpv/geometry-close? attr (get a attr) (get b attr) 1000))
          geometry-attrs))

(t/deftest view-of-converted-copy-equals-the-page-space-original
  ;; The gate of the accessor: read through the view, a board-space
  ;; copy gives back the page-space original.
  (let [objects (page-space-objects)
        view    (cfpv/page-objects (cfbs/objects->board-space objects))]
    (t/is (= (count objects) (count view)))
    (t/is (= (set (keys objects)) (set (keys view))))
    (doseq [[id shape] objects]
      (t/is (page-close? shape (get view id)) (str "shape " (:name shape))))
    (t/testing "reduce-kv and seq read page geometry too"
      (t/is (every? (fn [[id shape]] (page-close? (get objects id) shape)) (seq view)))
      (t/is (reduce-kv (fn [ok id shape] (and ok (page-close? (get objects id) shape))) true view)))))

(t/deftest view-keeps-shapes-of-the-root-identical
  (let [stored (cfbs/objects->board-space (page-space-objects))
        view   (cfpv/page-objects stored)]
    (t/is (identical? (get stored (:top ids)) (get view (:top ids))))
    (t/is (identical? (get stored (:board ids)) (get view (:board ids))))))

(t/deftest stored-objects-converts-shapes-assoc-d-on-the-view
  (let [objects (page-space-objects)
        stored  (cfbs/objects->board-space objects)
        view    (cfpv/page-objects stored)]
    (t/testing "without changes, the stored map itself"
      (t/is (identical? stored (cfpv/stored-objects view))))

    (t/testing "a page-space shape moved on the view is stored in its board's space"
      (let [rect    (get view (:in-nested ids))
            moved   (gsh/apply-transform rect (gmt/translate-matrix (gpt/point 10 0)))
            view'   (assoc view (:in-nested ids) moved)
            stored' (cfpv/stored-objects view')]
        (t/is (page-close? moved (get view' (:in-nested ids))))
        (t/is (page-close? moved (get (cfpv/page-objects stored') (:in-nested ids))))
        (t/is (identical? (get stored (:in-board ids)) (get stored' (:in-board ids))))))

    (t/testing "a moved board keeps the contents stored as they were"
      (let [board   (get view (:board ids))
            moved   (gsh/apply-transform board (gmt/translate-matrix (gpt/point 0 25)))
            view'   (assoc view (:board ids) moved)
            stored' (cfpv/stored-objects view')
            rect    (get objects (:in-nested ids))]
        (t/is (identical? (get stored (:in-nested ids)) (get stored' (:in-nested ids))))
        (t/is (page-close? (gsh/apply-transform rect (gmt/translate-matrix (gpt/point 0 25)))
                           (get view' (:in-nested ids))))))))

(t/deftest dissoc-and-count-follow-the-overrides
  (let [view   (cfpv/page-objects (cfbs/objects->board-space (page-space-objects)))
        id     (uuid/next)
        rect   (make-rect id uuid/zero 0 0 5 5)
        view'  (assoc view id rect)]
    (t/is (= (inc (count view)) (count view')))
    (t/is (contains? view' id))
    (t/is (= (count view) (count (dissoc view' id))))
    (t/is (= (dec (count view)) (count (dissoc view (:top ids)))))))

(t/deftest to-stored-shapes-uses-new-boards
  (let [view   (cfpv/page-objects (cfbs/objects->board-space (page-space-objects)))
        bid    (uuid/next)
        rid    (uuid/next)
        board  (make-board bid uuid/zero 300 400 100 100 0 [rid])
        rect   (make-rect rid bid 310 420 10 10)
        [b r]  (cfpv/to-stored-shapes view [board rect])]
    (t/is (= 300.0 (double (-> b :selrect :x))))
    (t/is (= 10.0 (double (-> r :selrect :x))))
    (t/is (= 20.0 (double (-> r :selrect :y))))))

(t/deftest page-data-reads-pages-through-views
  (let [page-id (uuid/next)
        data    (binding [ffeat/*current* #{"components/v2"}]
                  (-> (ctf/make-file-data (uuid/next) page-id)
                      (assoc-in [:pages-index page-id :objects] (page-space-objects))))
        board   (cfbs/data->board-space data)
        view    (cfpv/page-data board)]
    (t/is (identical? data (cfpv/page-data data)))
    (t/is (cfpv/page-objects? (get-in view [:pages-index page-id :objects])))
    (t/is (identical? board (cfpv/stored-data view)))
    (t/is (page-close? (get-in data [:pages-index page-id :objects (:in-nested ids)])
                       (get-in view [:pages-index page-id :objects (:in-nested ids)])))))

(t/deftest stored-data-gives-back-what-changed-through-a-view
  (let [page-id  (uuid/next)
        data     (binding [ffeat/*current* #{"components/v2"}]
                   (-> (ctf/make-file-data (uuid/next) page-id)
                       (assoc-in [:pages-index page-id :objects] (page-space-objects))))
        board    (cfbs/data->board-space data)
        id       (:in-nested ids)
        moved    (-> (get-in (cfpv/page-data board) [:pages-index page-id :objects id])
                     (gsh/apply-transform (gmt/translate-matrix (gpt/point 7 0))))
        new-page (uuid/next)
        view     (-> (cfpv/page-data board)
                     (assoc-in [:pages-index page-id :objects id] moved)
                     (assoc-in [:pages-index new-page] {:id new-page :name "Added"
                                                        :objects (page-space-objects)})
                     (assoc :colors {}))
        stored   (cfpv/stored-data view)]
    (t/is (cfbs/board-space-data? stored))
    (t/is (empty? (:colors stored)))
    (t/testing "a shape moved through the view is stored in board space"
      ;; In the space of its rotated board, not moved 7 on x
      (t/is (page-close? (get (cfbs/objects->board-space (assoc (page-space-objects) id moved)) id)
                         (get-in stored [:pages-index page-id :objects id]))))
    (t/testing "a page added with page geometry is converted"
      (t/is (= (get-in board [:pages-index page-id :objects id :selrect])
               (get-in stored [:pages-index new-page :objects id :selrect]))))
    (t/testing "a view made again reads the changes"
      (t/is (page-close? moved (get-in (cfpv/page-data stored) [:pages-index page-id :objects id]))))))

(t/deftest view-is-written-as-page-space-map
  (let [objects (page-space-objects)
        view    (cfpv/page-objects (cfbs/objects->board-space objects))
        decoded (tr/decode-str (tr/encode-str view))]
    (t/is (map? decoded))
    (t/is (page-close? (get objects (:in-nested ids)) (get decoded (:in-nested ids))))))

(t/deftest geometry-close-allows-conversion-noise-only
  (let [a (gmt/matrix 1 0 0 1 45000 10)
        b (gmt/matrix 1 0 0 1 (+ 45000 1e-9) 10)
        c (gmt/rotate-matrix 1.2)]
    (t/is (cfpv/geometry-close? :transform a b 45000))
    (t/is (not (cfpv/geometry-close? :transform a (gmt/multiply c a) 45000)))
    (t/is (not (cfpv/geometry-close? :x 45000 45000.01 45000)))))

(t/deftest plain-view-reads-every-shape-from-its-stored-objects
  (let [stored (cfbs/objects->board-space (page-space-objects))
        view   (cfpv/page-objects stored)
        rect   (get view (:in-board ids))]
    (t/is (cfpv/plain-view? view))
    (t/is (not (cfpv/plain-view? stored)) "stored objects are no view")
    (t/is (not (cfpv/plain-view? (assoc view (:in-board ids) (assoc rect :name "Other"))))
          "a shape assoc'd on the view")
    (t/is (not (cfpv/plain-view? (with-meta view {:some :meta})))
          "metadata of its own")))

(t/deftest contents-of-a-board-at-the-origin-read-twice
  ;; A board at the origin of the page has the identity as its space.
  ;; The world of its space is cached as such, and a second read of
  ;; its contents gets it back from the cache.
  (let [board   (uuid/next)
        nested  (uuid/next)
        rect    (uuid/next)
        objects (cfbs/objects->page-space
                 {uuid/zero {:id uuid/zero :type :frame :frame-id uuid/zero :parent-id uuid/zero
                             :shapes [board]}
                  board     (make-board board uuid/zero 0 0 400 300 0 [nested])
                  nested    (make-board nested board 50 40 200 150 0 [rect])
                  rect      (make-rect rect nested 10 20 30 40)})
        view    (cfpv/page-objects (cfbs/objects->board-space objects))]
    (t/is (page-close? (get objects nested) (get view nested)))
    (t/is (page-close? (get objects rect) (get view rect)))
    (t/is (mth/close-map? {:x 60 :y 60} (select-keys (get view rect) [:x :y])))))

(t/deftest missing-labels-are-close-to-their-defaults
  (t/is (cfpv/geometry-close? :rotation nil 0 0))
  (t/is (cfpv/geometry-close? :rotation nil 360.0 0))
  (t/is (not (cfpv/geometry-close? :rotation nil 10 0)))
  (t/is (cfpv/geometry-close? :flip-x nil false 0))
  (t/is (not (cfpv/geometry-close? :flip-y nil true 0))))

(t/deftest legacy-path-content-is-read-as-path-data
  (let [legacy [{:command :move-to :params {:x 0.1 :y 0}}
                {:command :line-to :params {:x 20 :y 10}}]
        moved  [{:command :move-to :params {:x 0.1 :y 0}}
                {:command :line-to :params {:x 21 :y 10}}]]
    (t/is (cfpv/geometry-close? :content legacy (path/content legacy) 0))
    (t/is (cfpv/geometry-close? :content (path/content legacy) legacy 0))
    (t/is (not (cfpv/geometry-close? :content legacy (path/content moved) 0)))))

(def ^:private path-segments
  "A move, a line, a curve and a close path, with zeros in the slots
  their types do not read."
  [[1 0 0 0 0 10 10]
   [2 0 0 0 0 60 10]
   [3 70 20 70 40 60 50]
   [4 0 0 0 0 0 0]])

(defn- content-close?
  "True when the content of `path-segments` is close to the content of
  `segments`."
  [segments]
  (cfpv/geometry-close? :content
                        (ths/sample-raw-path-content path-segments)
                        (ths/sample-raw-path-content segments)
                        0))

(t/deftest numbers-left-in-a-close-path-are-close
  ;; render-wasm leaves them in the close paths of the bools it makes
  (t/is (content-close? (assoc path-segments 3 [4 -31.5 412 7 0.25 60 50]))))

(t/deftest numbers-in-the-control-slots-of-a-move-or-a-line-are-close
  (t/is (content-close? (-> path-segments
                            (assoc-in [0 1] 3)
                            (assoc-in [1 4] -8)))))

(t/deftest a-moved-path-point-is-not-close
  (t/is (not (content-close? (assoc-in path-segments [1 5] 61)))))

(t/deftest a-moved-curve-handle-is-not-close
  (t/is (not (content-close? (assoc-in path-segments [2 2] 21)))))

(t/deftest a-close-path-in-place-of-a-line-is-not-close
  (t/is (not (content-close? (assoc path-segments 1 [4 0 0 0 0 60 10])))))

(t/deftest a-path-with-one-more-segment-is-not-close
  (t/is (not (content-close? (conj path-segments [2 0 0 0 0 80 80])))))
