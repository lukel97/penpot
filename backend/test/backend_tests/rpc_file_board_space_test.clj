;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS SUBSIDIARY SL

(ns backend-tests.rpc-file-board-space-test
  (:require
   [app.common.features :as cfeat]
   [app.common.files.board-space :as cfbs]
   [app.common.geom.board-space :as gbs]
   [app.common.geom.matrix :as gmt]
   [app.common.math :as mth]
   [app.common.time :as ct]
   [app.common.types.file :as ctf]
   [app.common.types.shape :as cts]
   [app.common.uuid :as uuid]
   [app.config :as cf]
   [app.features.board-space :as feat.board-space]
   [app.rpc :as-alias rpc]
   [app.rpc.commands.files :as files]
   [backend-tests.helpers :as th]
   [clojure.test :as t]))

(t/use-fixtures :once th/state-init)
(t/use-fixtures :each th/database-reset)

(def ^:private page-features
  (disj (cfeat/get-enabled-features cf/flags) cfbs/feature))

(def ^:private board-features
  (conj page-features cfbs/feature))

(defn- make-board
  [id x y w h angle]
  (let [tf (gmt/rotate-matrix angle)]
    (cts/setup-shape {:id id :type :frame :name "Board"
                      :frame-id uuid/zero :parent-id uuid/zero
                      :x x :y y :width w :height h :rotation angle
                      :transform tf :transform-inverse (gmt/inverse tf)})))

(defn- add-change
  [page-id shape]
  {:type :add-obj
   :page-id page-id
   :id (:id shape)
   :parent-id (:parent-id shape)
   :frame-id (:frame-id shape)
   :obj shape})

(defn- create-file
  "A file with a rotated board holding a rect, and a second board, all
  stored in page space."
  []
  (let [profile  (th/create-profile* 1)
        file     (th/create-file* 1 {:profile-id (:id profile)
                                     :project-id (:default-project-id profile)
                                     :is-shared false})
        page-id  (-> file :data :pages first)
        board-id (uuid/next)
        other-id (uuid/next)
        rect-id  (uuid/next)
        board    (make-board board-id 100 100 200 100 30)
        other    (make-board other-id 600 100 100 100 0)
        local    (cts/setup-shape {:id rect-id :type :rect :name "Rect"
                                   :frame-id board-id :parent-id board-id
                                   :x 10 :y 20 :width 30 :height 40})
        rect     (gbs/shape->page {board-id board} local)]
    (th/update-file! :profile-id (:id profile)
                     :file-id (:id file)
                     :changes [(add-change page-id board)
                               (add-change page-id other)
                               (add-change page-id rect)])
    {:profile-id (:id profile)
     :file-id    (:id file)
     :page-id    page-id
     :board-id   board-id
     :other-id   other-id
     :rect-id    rect-id}))

(defn- get-data
  [{:keys [profile-id file-id]} features]
  (let [out (th/command! {::th/type :get-file
                          ::rpc/profile-id profile-id
                          :id file-id
                          :features features})]
    (t/is (nil? (:error out)))
    (-> out :result :data)))

(defn- get-objects
  [{:keys [page-id] :as ctx} features]
  (get-in (get-data ctx features) [:pages-index page-id :objects]))

(defn- update-file
  [{:keys [profile-id file-id]} revn changes]
  (let [out (th/command! {::th/type :update-file
                          ::rpc/profile-id profile-id
                          :id file-id
                          :session-id (uuid/next)
                          :revn revn
                          :vern 0
                          :features board-features
                          :changes changes})]
    (t/is (nil? (:error out)))
    (:result out)))

(defn- points-close?
  [a b]
  (every? true? (map (fn [p q]
                       (and (mth/close? (:x p) (:x q) 1e-6)
                            (mth/close? (:y p) (:y q) 1e-6)))
                     (:points a) (:points b))))

(t/deftest get-file-serves-board-space-to-clients-that-ask
  (let [{:keys [rect-id] :as ctx} (create-file)
        page-data  (get-data ctx page-features)
        board-data (get-data ctx board-features)
        page-id    (:page-id ctx)
        rect       (get-in board-data [:pages-index page-id :objects rect-id])]
    (t/is (cfbs/board-space-data? board-data))
    (t/is (not (cfbs/board-space-data? page-data)))
    (t/is (mth/close? 10 (-> rect :selrect :x) 1e-9))
    (t/is (mth/close? 20 (-> rect :selrect :y) 1e-9))
    (t/is (mth/close? 0 (:rotation rect) 1e-9))
    (t/is (mth/close? 30 (get-in page-data [:pages-index page-id :objects rect-id :rotation]) 1e-9))))

(t/deftest get-file-etag-depends-on-the-space
  (let [file {:revn 1 :vern 0 :modified-at (ct/now) :permissions {}}]
    (t/is (not= (files/get-file-etag {:features page-features} file)
                (files/get-file-etag {:features board-features} file)))))

(t/deftest moving-a-board-moves-its-stored-contents
  (let [{:keys [page-id board-id rect-id] :as ctx} (create-file)
        before (get-objects ctx page-features)
        board  (get before board-id)
        moved  (gbs/transform-geometry board (gmt/translate-matrix 50 0))]
    ;; The client changes the board only: the rect does not move in the
    ;; board's space.
    (update-file ctx 1 [{:type :mod-obj :page-id page-id :id board-id
                         :operations (for [attr [:x :y :selrect :points]]
                                       {:type :set :attr attr :val (get moved attr)})}])
    (let [after (get-objects ctx page-features)
          rect  (get before rect-id)
          rect' (get after rect-id)]
      (t/is (mth/close? (+ 50 (-> rect :selrect :x)) (-> rect' :selrect :x) 1e-6))
      (t/is (points-close? (gbs/transform-geometry rect (gmt/translate-matrix 50 0)) rect')))))

(t/deftest attribute-changes-keep-stored-geometry
  (let [{:keys [page-id rect-id] :as ctx} (create-file)
        before (get (get-objects ctx page-features) rect-id)]
    (update-file ctx 1 [{:type :mod-obj :page-id page-id :id rect-id
                         :operations [{:type :set :attr :name :val "Renamed"}]}])
    (let [after (get (get-objects ctx page-features) rect-id)]
      (t/is (= "Renamed" (:name after)))
      (t/is (= (:selrect before) (:selrect after)))
      (t/is (= (:points before) (:points after)))
      (t/is (= (:transform before) (:transform after))))))

(t/deftest moving-a-shape-between-boards-keeps-its-page-position
  (let [{:keys [page-id other-id rect-id] :as ctx} (create-file)
        before (get (get-objects ctx page-features) rect-id)]
    (update-file ctx 1 [{:type :mov-objects :page-id page-id
                         :parent-id other-id :shapes [rect-id]}])
    (let [after (get (get-objects ctx page-features) rect-id)]
      (t/is (= other-id (:frame-id after)))
      (t/is (points-close? before after))
      (t/is (mth/close? (:rotation before) (:rotation after) 1e-9)))))

(t/deftest stored-data-carries-no-board-space-mark
  (let [{:keys [page-id rect-id] :as ctx} (create-file)]
    (update-file ctx 1 [{:type :mod-obj :page-id page-id :id rect-id
                         :operations [{:type :set :attr :name :val "Renamed"}]}])
    (t/is (not (cfbs/board-space-data? (get-data ctx page-features))))))

;; --- Data without options

(defn- make-data-without-options
  [page-id]
  (dissoc (ctf/make-file-data (uuid/next) page-id) :options))

(defn- make-root-rect
  []
  (cts/setup-shape {:id (uuid/next) :type :rect :name "Rect"
                    :frame-id uuid/zero :parent-id uuid/zero
                    :x 10 :y 20 :width 30 :height 40}))

(t/deftest board-space-changes-to-data-without-options-add-none
  (let [page-id (uuid/next)
        rect    (make-root-rect)
        result  (feat.board-space/process-changes (make-data-without-options page-id)
                                                  [(add-change page-id rect)])]
    (t/is (some? (get-in result [:pages-index page-id :objects (:id rect)])))
    (t/is (not (contains? result :options)))))

(t/deftest board-space-changes-keep-empty-options
  (let [page-id (uuid/next)
        rect    (make-root-rect)
        result  (feat.board-space/process-changes (assoc (make-data-without-options page-id) :options {})
                                                  [(add-change page-id rect)])]
    (t/is (some? (get-in result [:pages-index page-id :objects (:id rect)])))
    (t/is (= {} (:options result)))))
