;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS SUBSIDIARY SL

(ns backend-tests.rpc-file-board-space-test
  (:require
   [app.binfile.common :as bfc]
   [app.binfile.v3 :as v3]
   [app.common.features :as cfeat]
   [app.common.files.board-space :as cfbs]
   [app.common.geom.board-space :as gbs]
   [app.common.geom.matrix :as gmt]
   [app.common.math :as mth]
   [app.common.time :as ct]
   [app.common.types.shape :as cts]
   [app.common.uuid :as uuid]
   [app.config :as cf]
   [app.db :as db]
   [app.rpc :as-alias rpc]
   [app.rpc.commands.files :as files]
   [app.storage.tmp :as tmp]
   [backend-tests.helpers :as th]
   [clojure.test :as t]
   [datoteka.io :as io]))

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
  "A file with a rotated board holding a rect, and a second board, added
  by a page-space client. The file is stored in page space unless its
  `features` say otherwise."
  [& {:keys [features]}]
  (let [profile  (th/create-profile* 1)
        file     (th/create-file* 1 (cond-> {:profile-id (:id profile)
                                             :project-id (:default-project-id profile)
                                             :is-shared false}
                                      (some? features)
                                      (assoc :features features)))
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
    {:profile    profile
     :profile-id (:id profile)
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
  ([ctx revn changes]
   (update-file ctx revn changes board-features))
  ([{:keys [profile-id file-id]} revn changes features]
   (let [out (th/command! {::th/type :update-file
                           ::rpc/profile-id profile-id
                           :id file-id
                           :session-id (uuid/next)
                           :revn revn
                           :vern 0
                           :features features
                           :changes changes})]
     (t/is (nil? (:error out)))
     (:result out))))

(defn- stored-data
  "The data of the file as it is stored."
  [{:keys [file-id]}]
  (:data (bfc/get-file th/*system* file-id :realize? true)))

(defn- stored-objects
  [{:keys [page-id] :as ctx}]
  (get-in (stored-data ctx) [:pages-index page-id :objects]))

(defn- move-board-ops
  [board dx dy]
  (let [moved (gbs/transform-geometry board (gmt/translate-matrix dx dy))]
    (for [attr [:x :y :selrect :points]]
      {:type :set :attr attr :val (get moved attr)})))

(defn- identical-geometry?
  [a b]
  (and (= (:selrect a) (:selrect b))
       (= (:points a) (:points b))
       (= (:transform a) (:transform b))))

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

(t/deftest a-client-asking-for-board-space-creates-a-page-space-file
  ;; A client declares the feature to get board-space data. Whether a
  ;; file is stored in board space is for its team to say.
  (let [profile (th/create-profile* 1)
        out     (th/command! {::th/type :create-file
                              ::rpc/profile-id (:id profile)
                              :project-id (:default-project-id profile)
                              :name "foobar"
                              :is-shared false
                              :features board-features})
        file-id (-> out :result :id)
        team    (th/db-get :team {:id (:default-team-id profile)})]
    (t/is (nil? (:error out)))
    (t/is (not (contains? (-> out :result :features) cfbs/feature)))
    (t/is (not (contains? (db/decode-pgarray (:features team) #{}) cfbs/feature)))
    (t/is (not (cfbs/board-space-data? (stored-data {:file-id file-id}))))))

(t/deftest files-with-the-feature-are-stored-in-board-space
  (let [{:keys [page-id rect-id] :as ctx} (create-file :features board-features)
        stored (stored-data ctx)
        rect   (get-in stored [:pages-index page-id :objects rect-id])]
    (t/is (cfbs/board-space-data? stored))
    (t/is (mth/close? 10 (-> rect :selrect :x) 1e-9))
    (t/is (mth/close? 0 (:rotation rect) 1e-9))
    (t/testing "page-space clients read page space"
      (let [page-rect (get (get-objects ctx page-features) rect-id)]
        (t/is (mth/close? 30 (:rotation page-rect) 1e-9))
        (t/is (points-close? (get (cfbs/objects->page-space (stored-objects ctx)) rect-id)
                             page-rect))))
    (t/testing "board-space clients read the stored data"
      (t/is (= (:selrect rect)
               (get-in (get-objects ctx board-features) [rect-id :selrect]))))))

(t/deftest page-space-saves-keep-board-space-storage
  (let [{:keys [page-id board-id rect-id] :as ctx} (create-file :features board-features)
        before (get-objects ctx page-features)
        stored (stored-objects ctx)]
    (t/testing "attribute changes keep the stored geometry"
      (update-file ctx 1 [{:type :mod-obj :page-id page-id :id rect-id
                           :operations [{:type :set :attr :name :val "Renamed"}]}]
                   page-features)
      (let [after (stored-objects ctx)]
        (t/is (= "Renamed" (get-in after [rect-id :name])))
        (t/is (= (get-in stored [rect-id :selrect]) (get-in after [rect-id :selrect])))))
    (t/testing "a board moved alone leaves its contents on the page"
      (update-file ctx 2 [{:type :mod-obj :page-id page-id :id board-id
                           :operations (move-board-ops (get before board-id) 50 0)}]
                   page-features)
      (let [after (get-objects ctx page-features)]
        (t/is (cfbs/board-space-data? (stored-data ctx)))
        (t/is (mth/close? (+ 50 (get-in before [board-id :selrect :x]))
                          (get-in after [board-id :selrect :x])
                          1e-6))
        (t/is (points-close? (get before rect-id) (get after rect-id)))))))

(t/deftest board-space-saves-to-board-space-files-apply-as-they-are
  (let [{:keys [page-id board-id rect-id] :as ctx} (create-file :features board-features)
        before (get-objects ctx page-features)
        stored (stored-objects ctx)]
    (update-file ctx 1 [{:type :mod-obj :page-id page-id :id board-id
                         :operations (move-board-ops (get stored board-id) 50 0)}])
    (t/is (identical-geometry? (get stored rect-id) (get (stored-objects ctx) rect-id)))
    (t/is (points-close? (gbs/transform-geometry (get before rect-id) (gmt/translate-matrix 50 0))
                         (get (get-objects ctx page-features) rect-id)))))

(t/deftest saving-a-file-that-gained-the-feature-converts-it
  (let [{:keys [page-id rect-id] :as ctx} (create-file)
        before (get-objects ctx page-features)]
    (t/is (not (cfbs/board-space-data? (stored-data ctx))))
    ;; The backend enables the feature: the team gains it on the next
    ;; save, and so does the file
    (with-redefs [cfeat/get-enabled-features (constantly board-features)]
      (update-file ctx 1 [{:type :mod-obj :page-id page-id :id rect-id
                           :operations [{:type :set :attr :name :val "Renamed"}]}]
                   page-features))
    (t/is (cfbs/board-space-data? (stored-data ctx)))
    (let [after (get-objects ctx page-features)]
      (t/is (= "Renamed" (get-in after [rect-id :name])))
      (doseq [id (keys before)]
        (t/is (points-close? (get before id) (get after id)))))))

(t/deftest exports-of-board-space-files-are-page-space
  (let [{:keys [profile file-id rect-id] :as ctx} (create-file :features board-features)
        before (get-objects ctx page-features)
        output (tmp/tempfile :suffix ".zip")]
    (v3/export-files!
     (-> th/*system*
         (assoc ::bfc/file-ids #{file-id})
         (assoc ::bfc/export-type :detach-libraries)
         (assoc ::bfc/output (io/output-stream output))))
    (let [result   (-> th/*system*
                       (assoc ::bfc/project-id (:default-project-id profile))
                       (assoc ::bfc/profile-id (:id profile))
                       (assoc ::bfc/team-id (:default-team-id profile))
                       (assoc ::bfc/input output)
                       (v3/import-files!))
          imported (bfc/get-file th/*system* (first (:file-ids result)) :realize? true)
          page-id  (-> imported :data :pages first)
          rect     (get-in imported [:data :pages-index page-id :objects rect-id])]
      (t/is (not (contains? (:features imported) cfbs/feature)))
      (t/is (not (cfbs/board-space-data? (:data imported))))
      (t/is (points-close? (get before rect-id) rect)))))

(t/deftest snapshots-are-served-in-the-client-space
  (let [{:keys [profile-id file-id page-id rect-id] :as ctx} (create-file :features board-features)
        before  (get-objects ctx page-features)
        out     (th/command! {::th/type :create-file-snapshot
                              ::rpc/profile-id profile-id
                              :file-id file-id
                              :label "before"})
        snap-id (-> out :result :id)
        preview (fn [features]
                  (let [out (th/command! {::th/type :get-file-snapshot
                                          ::rpc/profile-id profile-id
                                          :file-id file-id
                                          :id snap-id
                                          :features features})]
                    (t/is (nil? (:error out)))
                    (-> out :result :data)))]
    (t/is (nil? (:error out)))
    (t/is (cfbs/board-space-data? (preview board-features)))
    (let [data (preview page-features)]
      (t/is (not (cfbs/board-space-data? data)))
      (t/is (points-close? (get before rect-id)
                           (get-in data [:pages-index page-id :objects rect-id]))))))
