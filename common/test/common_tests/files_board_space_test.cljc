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
   [app.common.geom.shapes :as gsh]
   [app.common.math :as mth]
   [app.common.types.file :as ctf]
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
  [a b]
  (every? true? (map (fn [p q] (and (mth/close? (:x p) (:x q) 1e-6)
                                    (mth/close? (:y p) (:y q) 1e-6)))
                     (:points a) (:points b))))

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
