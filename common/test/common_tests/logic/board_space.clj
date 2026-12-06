;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS SUBSIDIARY SL

(ns common-tests.logic.board-space
  "Macros of `common-tests.logic.board-space-test`."
  (:require
   [cljs.analyzer.api :as ana]))

(defmacro logic-test-vars
  "The test vars of the `common-tests.logic.*-test` namespaces the
  namespace that expands it requires, ordered by namespace and line."
  []
  (let [namespaces (->> (get-in &env [:ns :requires])
                        (vals)
                        (filter #(re-matches #"common-tests\.logic\..+-test" (name %)))
                        (distinct)
                        (sort))]
    (into []
          (for [ns-sym     namespaces
                [sym info] (sort-by (comp :line val) (ana/ns-interns ns-sym))
                :when      (:test info)]
            `(var ~(symbol (name ns-sym) (name sym)))))))
