;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS SUBSIDIARY SL

(ns frontend-tests.render-wasm.fonts-test
  "font-stored? must not call into WASM while the GL context is not live
  (page-switch teardown), otherwise `_is_font_uploaded` aborts on a null
  resource pool (#13205). A fetched face settles as stored only when WASM
  registers it, and as failed otherwise."
  (:require
   [app.common.render-wasm.api.fonts :as font-api]
   [app.common.render-wasm.wasm :as wasm]
   [app.common.uuid :as uuid]
   [app.render-wasm.api.fonts :as fonts]
   [app.util.http :as http]
   [beicon.v2.core :as rx]
   [cljs.test :as t :include-macros true]
   [frontend-tests.helpers.async :as async]
   [frontend-tests.helpers.mock :as mock]))

(defn- font-data
  []
  {:wasm-id (uuid/next)
   :weight 400
   :style 0})

(defn- module-with-is-font-uploaded
  [on-call]
  #js {"_is_font_uploaded" (fn [& args]
                             (on-call args)
                             1)})

(t/deftest font-stored-skips-wasm-when-not-live
  (let [called? (atom false)
        module (module-with-is-font-uploaded
                (fn [_] (reset! called? true)))]
    (with-redefs [wasm/live? (constantly false)
                  wasm/internal-module module]
      (t/is (nil? (fonts/font-stored? (font-data) false)))
      (t/is (false? @called?)))))

(t/deftest font-stored-queries-wasm-when-live
  (let [called? (atom false)
        module (module-with-is-font-uploaded
                (fn [_] (reset! called? true)))]
    (with-redefs [wasm/live? (constantly true)
                  wasm/internal-module module]
      (t/is (true? (fonts/font-stored? (font-data) false)))
      (t/is (true? @called?)))))

(defn- fetched-face
  [font-id]
  {:font-id          font-id
   :weight           400
   :style            0
   :emoji?           false
   :family-id-buffer (uuid/get-u32 (uuid/next))})

(defn- url-module
  "A WASM module that takes font URLs."
  []
  #js {"_alloc_bytes"    (constantly 0)
       "_store_font_url" (constantly nil)
       "HEAPU8"          (js/Uint8Array. 256)})

(defn- fetch-face
  "Runs the request of `face` to the end."
  [face]
  (let [request (#'fonts/fetch-font face (str "https://example.test/" (:font-id face) ".ttf")
                                    false false)]
    ;; Completes with or without stored faces
    (async/->promise (rx/reduce conj [] ((:callback request))))))

(t/deftest ^:async wasm-font-error-response-settles-through-fallback
  (let [face   (fetched-face "gfont-error-response")
        stores (atom 0)]
    (await
     (mock/with-mocks*
       {http/send!     (fn [_] (rx/of {:status 404 :body (js/ArrayBuffer. 8)}))
        wasm/live?     (constantly true)
        font-api/store (fn [_ _] (swap! stores inc))}
       (await (fetch-face face))))
    (t/is (zero? @stores) "an error body is not handed to WASM as a font")
    (t/is (fonts/font-failed? (fonts/font-data-key face))
          "the face settled through fallback")))

(t/deftest ^:async wasm-font-rejected-by-wasm-settles-through-fallback
  (let [face (fetched-face "gfont-rejected-bytes")]
    (await
     (mock/with-mocks*
       {http/send!           (fn [_] (rx/of {:status 200 :body (js/ArrayBuffer. 8)}))
        wasm/live?           (constantly true)
        wasm/internal-module (url-module)
        font-api/store       (fn [_ _] nil)
        font-api/registered? (constantly false)}
       (await (fetch-face face))))
    (t/is (fonts/font-failed? (fonts/font-data-key face))
          "a face WASM did not register settled through fallback")))

(t/deftest ^:async wasm-font-registered-by-wasm-is-stored
  (let [face   (fetched-face "gfont-registered")
        stored (atom [])
        sub    (rx/sub! fonts/font-stored-stream #(swap! stored conj %))]
    (try
      (await
       (mock/with-mocks*
         {http/send!           (fn [_] (rx/of {:status 200 :body (js/ArrayBuffer. 8)}))
          wasm/live?           (constantly true)
          wasm/internal-module (url-module)
          font-api/store       (fn [_ _] nil)
          font-api/registered? (constantly true)}
         (await (fetch-face face))))
      (finally
        (rx/dispose! sub)))
    (t/is (= [(fonts/font-data-key face)] @stored) "the face was reported stored")
    (t/is (not (fonts/font-failed? (fonts/font-data-key face)))
          "a registered face is not a failure")))
