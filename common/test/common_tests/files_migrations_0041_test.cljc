;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS SUBSIDIARY SL

(ns common-tests.files-migrations-0041-test
  (:require
   [app.common.files.migrations :as cfm]
   [app.common.types.shape :as cts]
   [app.common.uuid :as uuid]
   [clojure.test :as t]))

;; ======================================================================
;; 0041-repair-stale-frame-ids
;; Board-space geometry is stored in the space of the board named by
;; `:frame-id`, so every shape must name the nearest board among its
;; ancestors. The migration fixes the stale values.
;; ======================================================================

(def ^:private migration "0041-repair-stale-frame-ids")

(defn- make-shape
  [id type parent-id frame-id children]
  (-> (cts/setup-shape {:id id :type type :name (name type)
                        :parent-id parent-id :frame-id frame-id})
      (cond-> (some? children) (assoc :shapes children))))

(defn- objects
  "A board holding a group with a rect, and a rect on the root. The
  values of `frame-ids` replace the right ones."
  [{:keys [board group rect top]} frame-ids]
  {uuid/zero (make-shape uuid/zero :frame uuid/zero uuid/zero [board top])
   board     (make-shape board :frame uuid/zero (get frame-ids board uuid/zero) [group])
   group     (make-shape group :group board (get frame-ids group board) [rect])
   rect      (make-shape rect :rect group (get frame-ids rect board) nil)
   top       (make-shape top :rect uuid/zero (get frame-ids top uuid/zero) nil)})

(def ^:private ids
  {:board (uuid/next) :group (uuid/next) :rect (uuid/next) :top (uuid/next)})

(t/deftest fixes-stale-frame-ids-of-pages-and-components
  (let [{:keys [board group rect top]} ids
        page-id (uuid/next)
        comp-id (uuid/next)
        stale   (objects ids {rect uuid/zero group (uuid/next) top board})
        data    {:pages-index {page-id {:id page-id :objects stale}}
                 :components  {comp-id {:id comp-id :objects stale}}}
        result  (cfm/migrate-data data migration)]
    (doseq [path [[:pages-index page-id :objects] [:components comp-id :objects]]]
      (let [objects (get-in result path)]
        (t/is (= board (get-in objects [rect :frame-id])))
        (t/is (= board (get-in objects [group :frame-id])))
        (t/is (= uuid/zero (get-in objects [top :frame-id])))
        (t/is (= uuid/zero (get-in objects [board :frame-id])))))))

(t/deftest keeps-healthy-objects-identical
  (let [page-id (uuid/next)
        healthy (objects ids {})
        data    {:pages-index {page-id {:id page-id :objects healthy}}}
        result  (cfm/migrate-data data migration)]
    (t/is (identical? healthy (get-in result [:pages-index page-id :objects])))))
