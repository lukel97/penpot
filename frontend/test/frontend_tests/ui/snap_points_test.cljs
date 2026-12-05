;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS SUBSIDIARY SL

(ns frontend-tests.ui.snap-points-test
  "While shapes move, the snap points of the moving shapes and of what
  they hold are left out. Membership is asked per snap point, on the
  tree, instead of listing the contents of the selection up front."
  (:require
   [app.common.uuid :as uuid]
   [app.main.snap :as snap]
   [app.main.ui.workspace.viewport.snap-points :as snap-points]
   [cljs.test :as t :include-macros true]))

(def ^:private selection-member-fn
  @#'snap-points/selection-member-fn)

(defn- tree
  "A board holding a group that holds a rect, and a rect outside it."
  []
  (let [board   (uuid/next)
        group   (uuid/next)
        inner   (uuid/next)
        outside (uuid/next)]
    {:ids     {:board board :group group :inner inner :outside outside}
     :objects {uuid/zero {:id uuid/zero :type :frame :parent-id uuid/zero :shapes [board outside]}
               board     {:id board :type :frame :parent-id uuid/zero :shapes [group]}
               group     {:id group :type :group :parent-id board :shapes [inner]}
               inner     {:id inner :type :rect :parent-id group}
               outside   {:id outside :type :rect :parent-id uuid/zero}}}))

(t/deftest members-are-the-selection-and-what-it-holds
  (let [{:keys [ids objects]} (tree)
        member? (selection-member-fn objects #{(:board ids)})]
    (t/is (true? (member? (:board ids))))
    (t/is (true? (member? (:group ids))))
    (t/is (true? (member? (:inner ids))))
    (t/is (false? (member? (:outside ids))))
    (t/testing "a second answer comes from the cache and agrees"
      (t/is (true? (member? (:inner ids))))
      (t/is (false? (member? (:outside ids)))))))

(t/deftest snap-points-of-members-are-removed
  (let [{:keys [ids objects]} (tree)
        member?  (selection-member-fn objects #{(:board ids)})
        remove?  (snap/make-remove-snap #{:dynamic-alignment} member? objects #{})]
    (t/is (true? (boolean (remove? {:type :shape :id (:inner ids)}))))
    (t/is (false? (boolean (remove? {:type :shape :id (:outside ids)}))))
    (t/testing "a set of ids still works"
      (let [remove? (snap/make-remove-snap #{:dynamic-alignment} #{(:outside ids)} objects #{})]
        (t/is (true? (boolean (remove? {:type :shape :id (:outside ids)}))))
        (t/is (false? (boolean (remove? {:type :shape :id (:inner ids)}))))))))
