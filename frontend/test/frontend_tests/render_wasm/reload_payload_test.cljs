;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS SUBSIDIARY SL

(ns frontend-tests.render-wasm.reload-payload-test
  "After a WebGL context restore the renderer loads the page again. It
  must get the objects as the viewport gives them: as stored, with board
  space on for board-space files."
  (:require
   [app.common.files.board-space :as cfbs]
   [app.common.test-helpers.compositions :as ctho]
   [app.common.test-helpers.files :as cthf]
   [app.common.test-helpers.ids-map :as cthi]
   [app.main.store :as st]
   [app.render-wasm.api :as wasm.api]
   [cljs.test :as t :include-macros true]))

(t/use-fixtures :each {:before cthi/reset-idmap!})

(defn- sample-file
  []
  (-> (cthf/sample-file :file1)
      (ctho/add-frame :board :x 10 :y 20 :width 200 :height 100)
      (ctho/add-rect :rect1 :x 30 :y 40 :width 50 :height 20 :parent-label :board)))

(defn- reload-payload
  "The reload payload of a workspace showing the first page of `file`,
  with the page's stored objects."
  [file]
  (let [page-id (-> file :data :pages first)
        state   {:current-file-id (:id file)
                 :current-page-id page-id
                 :files {(:id file) file}
                 :workspace-local {:zoom 1 :vbox {:x 0 :y 0 :width 100 :height 100}}}]
    [(with-redefs [st/state (atom state)]
       (#'wasm.api/build-reload-payload))
     (get-in file [:data :pages-index page-id :objects])]))

(t/deftest a-reload-gives-board-space-files-as-stored
  (let [[payload stored] (reload-payload (update (sample-file) :data cfbs/data->board-space))]
    (t/is (true? (:board-space? payload)))
    (t/is (identical? stored (:base-objects payload)))))

(t/deftest a-reload-gives-page-space-files-as-they-are
  (let [[payload stored] (reload-payload (sample-file))]
    (t/is (false? (:board-space? payload)))
    (t/is (identical? stored (:base-objects payload)))))
