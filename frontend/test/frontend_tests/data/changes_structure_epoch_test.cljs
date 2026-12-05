;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS SUBSIDIARY SL

(ns frontend-tests.data.changes-structure-epoch-test
  "A commit that only sets geometry keeps the structure epoch of the
  page objects, so what is derived from the rest of the shapes is not
  derived again; any other commit starts a new epoch."
  (:require
   [app.common.test-helpers.compositions :as ctho]
   [app.common.test-helpers.files :as cthf]
   [app.common.test-helpers.ids-map :as cthi]
   [app.common.types.shape-tree :as ctst]
   [app.main.data.changes :as dch]
   [app.main.data.helpers :as dsh]
   [cljs.test :as t :include-macros true]
   [frontend-tests.helpers.async :as async]
   [frontend-tests.helpers.pages :as thp]
   [frontend-tests.helpers.state :as ths]
   [potok.v2.core :as ptk]))

(t/use-fixtures :each
  {:before thp/reset-idmap!})

(defn- set-attr
  [page-id id attr val]
  {:type :mod-obj
   :id id
   :page-id page-id
   :operations [{:type :set :attr attr :val val}]})

(defn- ^:async commit-and-wait
  "Commits `changes` and resolves with the stored page objects after
  them."
  [store changes]
  (let [before (dsh/lookup-stored-page-objects @store)]
    (ptk/emit! store (dch/commit-changes {:redo-changes changes
                                          :undo-changes []
                                          :save-undo? false}))
    (await (async/wait-for-store
            store
            #(not (identical? before (dsh/lookup-stored-page-objects @store)))
            "the page objects after the commit"))
    (dsh/lookup-stored-page-objects @store)))

(t/deftest ^:async geometry-commits-keep-the-structure-epoch
  (let [file     (-> (cthf/sample-file :file1)
                     (ctho/add-frame :frame1))
        store    (ths/setup-store file)
        page-id  (cthf/current-page-id file)
        frame-id (cthi/id :frame1)
        styled   (await (commit-and-wait store [(set-attr page-id frame-id :opacity 0.5)]))
        epoch    (ctst/structure-epoch styled)]
    (t/is (some? epoch))

    (let [moved (await (commit-and-wait store [(set-attr page-id frame-id :x 10)
                                               {:type :reg-objects
                                                :page-id page-id
                                                :shapes [frame-id]}]))]
      (t/is (= 10 (get-in moved [frame-id :x])))
      (t/is (identical? epoch (ctst/structure-epoch moved))
            "a move keeps the epoch"))

    (let [restyled (await (commit-and-wait store [(set-attr page-id frame-id :opacity 1)]))]
      (t/is (some? (ctst/structure-epoch restyled)))
      (t/is (not (identical? epoch (ctst/structure-epoch restyled)))
            "a style change starts a new epoch"))))
