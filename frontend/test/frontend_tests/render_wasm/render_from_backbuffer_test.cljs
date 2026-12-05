;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS SUBSIDIARY SL

(ns frontend-tests.render-wasm.render-from-backbuffer-test
  "A UI-only update re-presents the last frame, unless a render is
  pending: that render presents the UI overlay itself."
  (:require
   [app.common.render-wasm.wasm :as wasm]
   [app.render-wasm.api :as wasm.api]
   [cljs.test :as t :include-macros true]))

(defn- fake-module
  [calls]
  #js {"_render_from_backbuffer" (fn [] (swap! calls conj :render-from-backbuffer))
       "_read_error_code"        (fn [] 0)})

(defn- with-live-module
  "Runs `f` with a live fake renderer that records its calls, and
  `pending?` as the pending render flag. Returns the calls."
  [pending? f]
  (let [module      wasm/internal-module
        initialized wasm/context-initialized?
        lost        @wasm/context-lost?
        pending     @wasm.api/pending-render
        calls       (atom [])]
    (set! wasm/internal-module (fake-module calls))
    (set! wasm/context-initialized? true)
    (reset! wasm/context-lost? false)
    (reset! wasm.api/pending-render pending?)
    (try
      (f)
      @calls
      (finally
        (set! wasm/internal-module module)
        (set! wasm/context-initialized? initialized)
        (reset! wasm/context-lost? lost)
        (reset! wasm.api/pending-render pending)))))

(t/deftest presents-the-last-frame-without-a-pending-render
  (t/is (= [:render-from-backbuffer]
           (with-live-module false wasm.api/render-from-backbuffer!))))

(t/deftest leaves-the-frame-to-a-pending-render
  (t/is (= [] (with-live-module true wasm.api/render-from-backbuffer!))))
