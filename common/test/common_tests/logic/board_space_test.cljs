;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS SUBSIDIARY SL

(ns common-tests.logic.board-space-test
  "Runs the logic tests, which build, change and sync components, again
  on files stored in board space and read through page views, as the
  workspace reads them (see `app.common.test-helpers.files/*board-space*`).
  They run in ClojureScript, as the workspace does: on the JVM the
  doubles a page view computes do not equal the longs of the test data."
  (:require
   [app.common.test-helpers.files :as thf]
   [app.common.test-helpers.ids-map :as thi]
   [cljs.test :as t]
   [common-tests.logic.chained-propagation-test]
   [common-tests.logic.collapsed-layout-test]
   [common-tests.logic.comp-creation-test]
   [common-tests.logic.comp-detach-with-nested-test]
   [common-tests.logic.comp-flex-interactions-test]
   [common-tests.logic.comp-main-edit-breaks-copy-slots-test]
   [common-tests.logic.comp-remove-swap-slots-test]
   [common-tests.logic.comp-reset-test]
   [common-tests.logic.comp-sync-layout-items-test]
   [common-tests.logic.comp-sync-test]
   [common-tests.logic.comp-touched-test]
   [common-tests.logic.copying-and-duplicating-test]
   [common-tests.logic.duplicated-pages-test]
   [common-tests.logic.move-shapes-test]
   [common-tests.logic.multiple-nesting-levels-test]
   [common-tests.logic.swap-and-reset-test]
   [common-tests.logic.swap-as-override-test]
   [common-tests.logic.swap-keeps-id-test]
   [common-tests.logic.swap-missing-library-test]
   [common-tests.logic.text-sync-test]
   [common-tests.logic.text-touched-test]
   [common-tests.logic.token-apply-test]
   [common-tests.logic.token-test]
   [common-tests.logic.variants-paste-test]
   [common-tests.logic.variants-reparent-test]
   [common-tests.logic.variants-switch-test]
   [common-tests.logic.variants-test])
  (:require-macros
   [common-tests.logic.board-space :refer [logic-test-vars]]))

(def ^:private test-vars
  (logic-test-vars))

(t/deftest logic-tests-pass-in-board-space
  (t/is (< 100 (count test-vars)) "the logic tests are listed")
  (binding [thf/*board-space* true]
    (doseq [test-var test-vars]
      ;; Each one with a clean ids map, as their own fixtures give them
      (thi/test-fixture #(t/test-var test-var)))))
