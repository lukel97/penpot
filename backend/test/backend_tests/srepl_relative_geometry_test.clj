;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS SUBSIDIARY SL

(ns backend-tests.srepl-relative-geometry-test
  (:require
   [app.binfile.common :as bfc]
   [app.binfile.v3 :as v3]
   [app.common.features :as cfeat]
   [app.common.files.board-relative :as cbr]
   [app.common.types.shape :as cts]
   [app.common.uuid :as uuid]
   [app.db :as db]
   [app.rpc :as-alias rpc]
   [app.srepl.helpers :as h]
   [app.srepl.procs.relative-geometry :as rg]
   [app.storage.tmp :as tmp]
   [backend-tests.helpers :as th]
   [clojure.test :as t]
   [datoteka.io :as io]))

(t/use-fixtures :once th/state-init)
(t/use-fixtures :each th/database-reset)

(def ^:private snapshot-label "before relative geometry")

(defn- add-shape
  [page-id shape]
  {:type :add-obj
   :page-id page-id
   :id (:id shape)
   :parent-id (:parent-id shape)
   :frame-id (:frame-id shape)
   :components-v2 true
   :obj shape})

;; A board at (100, 100) holding a rect at (150, 160)
(defn- setup-file
  []
  (let [profile  (th/create-profile* 1 {:is-active true})
        file     (th/create-file* 1 {:profile-id (:id profile)
                                     :project-id (:default-project-id profile)})
        page-id  (first (get-in file [:data :pages]))
        board-id (uuid/next)
        rect-id  (uuid/next)
        board    (cts/setup-shape {:id board-id :type :frame :name "board"
                                   :x 100 :y 100 :width 500 :height 500
                                   :frame-id uuid/zero :parent-id uuid/zero})
        rect     (cts/setup-shape {:id rect-id :type :rect :name "rect"
                                   :x 150 :y 160 :width 10 :height 10
                                   :frame-id board-id :parent-id board-id})
        out      (th/command! {::th/type :update-file
                               ::rpc/profile-id (:id profile)
                               :id (:id file)
                               :session-id (uuid/random)
                               :revn 0
                               :vern 0
                               :features cfeat/supported-features
                               :changes [(add-shape page-id board)
                                         (add-shape page-id rect)]})]
    (t/is (th/success? out))
    {:profile-id (:id profile)
     :project-id (:default-project-id profile)
     :team-id (:default-team-id profile)
     :file-id (:id file)
     :page-id page-id
     :rect-id rect-id}))

(defn- run-proc
  [proc file-id options]
  (db/tx-run! th/*system*
              (fn [system]
                (binding [h/*system* system
                          db/*conn* (db/get-connection system)]
                  (proc system {:id file-id} options)))))

(defn- stored-file
  [file-id]
  (bfc/get-file th/*system* file-id :realize? true))

(defn- stored-rect-x
  [{:keys [file-id page-id rect-id]}]
  (some-> (stored-file file-id)
          (get-in [:data :pages-index page-id :objects rect-id :x])
          (double)))

(defn- snapshot-count
  [file-id]
  (count (th/db-query :file-change {:file-id file-id :label snapshot-label}
                      {::db/remove-deleted false})))

(t/deftest enable-stores-geometry-relative-to-the-board
  (let [{:keys [file-id] :as setup} (setup-file)]
    (t/is (true? (run-proc rg/enable file-id {})))
    (let [file (stored-file file-id)]
      (t/is (cbr/relative-data? (:data file)))
      (t/is (contains? (:features file) cbr/feature)))
    (t/is (= 50.0 (stored-rect-x setup)))))

(t/deftest enable-without-a-profile-takes-no-snapshot
  (let [{:keys [file-id]} (setup-file)]
    (run-proc rg/enable file-id {})
    (t/is (zero? (snapshot-count file-id)))))

(t/deftest enable-with-a-profile-takes-a-snapshot
  (let [{:keys [file-id profile-id]} (setup-file)]
    (run-proc rg/enable file-id {::h/profile-id profile-id})
    (t/is (= 1 (snapshot-count file-id)))))

(t/deftest disable-restores-absolute-geometry
  (let [{:keys [file-id] :as setup} (setup-file)]
    (run-proc rg/enable file-id {})
    (t/is (true? (run-proc rg/disable file-id {})))
    (let [file (stored-file file-id)]
      (t/is (not (cbr/relative-data? (:data file))))
      (t/is (not (contains? (:features file) cbr/feature))))
    (t/is (= 150.0 (stored-rect-x setup)))))

(t/deftest conversion-makes-open-editors-reload
  (let [{:keys [file-id profile-id]} (setup-file)
        vern  (:vern (stored-file file-id))
        _     (run-proc rg/enable file-id {})
        vern' (:vern (stored-file file-id))
        _     (run-proc rg/disable file-id {})
        file  (stored-file file-id)
        ;; An editor that opened the file before the conversions
        out   (th/command! {::th/type :update-file
                            ::rpc/profile-id profile-id
                            :id file-id
                            :session-id (uuid/random)
                            :revn (:revn file)
                            :vern vern
                            :features cfeat/supported-features
                            :changes []})]
    (t/is (not= vern vern'))
    (t/is (not= vern' (:vern file)))
    (t/is (th/ex-of-code? (:error out) :vern-conflict))))

(defn- export-and-import
  "Exports the file with the v3 format and imports it back, returning
  the id of the new file."
  [{:keys [file-id profile-id project-id team-id]}]
  (let [output (tmp/tempfile :suffix ".zip")]
    (v3/export-files!
     (-> th/*system*
         (assoc ::bfc/file-ids #{file-id})
         (assoc ::bfc/export-type :detach-libraries)
         (assoc ::bfc/output (io/output-stream output))))
    (-> th/*system*
        (assoc ::bfc/project-id project-id)
        (assoc ::bfc/profile-id profile-id)
        (assoc ::bfc/team-id team-id)
        (assoc ::bfc/input output)
        (v3/import-files!)
        (:file-ids)
        (first))))

(t/deftest exports-carry-absolute-geometry
  (let [{:keys [file-id] :as setup} (setup-file)
        _       (run-proc rg/enable file-id {})
        file-id (export-and-import setup)
        file    (stored-file file-id)]
    (t/is (not (cbr/relative-data? (:data file))))
    (t/is (not (contains? (:features file) cbr/feature)))
    (t/is (= 150.0 (stored-rect-x (assoc setup :file-id file-id))))))
