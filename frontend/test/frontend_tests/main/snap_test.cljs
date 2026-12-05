;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS SUBSIDIARY SL

(ns frontend-tests.main.snap-test
  "The snap feedback asks the worker once for all the points of an axis
  and gives each point the snaps within its range."
  (:require
   [app.common.geom.point :as gpt]
   [app.main.snap :as snap]
   [app.main.worker :as mw]
   [beicon.v2.core :as rx]
   [cljs.test :as t :include-macros true]
   [frontend-tests.helpers.async :as thasync]
   [frontend-tests.helpers.mock :as mock]))

(defn- snap-at
  [id x]
  {:type :shape :id id :pt (gpt/point x 0)})

(t/deftest ^:async one-query-answers-every-point
  (let [queries (atom [])
        ;; What the worker finds in the ranges of both points.
        found   [[10 [(snap-at :a 10)]]
                 [10.2 [(snap-at :b 10.2) (snap-at :hidden 10.2)]]
                 [50 [(snap-at :c 50)]]]
        hidden? #(= :hidden (:id %))
        points  [(gpt/point 10 0) (gpt/point 50 0)]]
    (await
     (mock/with-mocks*
       {mw/ask! (mock/stub (fn [message]
                             (swap! queries conj message)
                             (rx/of found)))}
       (let [result (await (thasync/->promise
                            (snap/get-snap-points :page :frame hidden? 2 points :x)))]
         (t/is (= 1 (count @queries)))
         (t/is (= [[9.75 10.25] [49.75 50.25]] (:ranges (first @queries))))
         (t/is (= [[(first points) [[10 [(snap-at :a 10)]]
                                    [10.2 [(snap-at :b 10.2)]]]]
                   [(second points) [[50 [(snap-at :c 50)]]]]]
                  result)))))))

(t/deftest ^:async no-points-ask-nothing
  (let [queries (atom [])]
    (await
     (mock/with-mocks*
       {mw/ask! (mock/stub (fn [message]
                             (swap! queries conj message)
                             (rx/of [])))}
       (let [result (await (thasync/->promise
                            (snap/get-snap-points :page :frame (constantly false) 1 nil :x)))]
         (t/is (= [] result))
         (t/is (= [] @queries)))))))
