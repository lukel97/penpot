;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS SUBSIDIARY SL

(ns frontend-tests.data.workspace-comments-test
  (:require
   [app.common.files.board-space :as cfbs]
   [app.common.geom.matrix :as gmt]
   [app.common.geom.point :as gpt]
   [app.common.test-helpers.compositions :as ctho]
   [app.common.test-helpers.files :as cthf]
   [app.common.test-helpers.ids-map :as cthi]
   [app.common.test-helpers.shapes :as cths]
   [app.main.data.comments :as dcmt]
   [app.main.data.workspace.comments :as dwcm]
   [app.main.data.workspace.edition :as dwe]
   [beicon.v2.core :as rx]
   [cljs.test :as t :include-macros true]
   [potok.v2.core :as ptk]))

(t/deftest test-handle-interrupt-draft
  (t/async
    done
    (let [event  (dwcm/handle-interrupt)
          state  {:comments-local {:draft {:id "draft-id"}}}
          result (ptk/watch event state (rx/empty))]
      (->> result
           (rx/subs!
            (fn [evt]
              (t/is (= ::dcmt/close-comment-thread (ptk/type evt))))
            (fn [err]
              (done)
              (js/console.error err)
              (t/do-report {:type :error :message "Stream error" :actual err}))
            (fn [_]
              (done)))))))

(t/deftest test-handle-interrupt-open
  (t/async
    done
    (let [event  (dwcm/handle-interrupt)
          state  {:comments-local {:open {:id "thread-id"}}}
          result (ptk/watch event state (rx/empty))]
      (->> result
           (rx/subs!
            (fn [evt]
              (t/is (= ::dcmt/close-comment-thread (ptk/type evt))))
            (fn [err]
              (done)
              (js/console.error err)
              (t/do-report {:type :error :message "Stream error" :actual err}))
            (fn [_]
              (done)))))))

(t/deftest test-handle-interrupt-comments-mode
  (t/async
    done
    (let [event  (dwcm/handle-interrupt)
          state  {:workspace-drawing {:tool :comments}}
          result (ptk/watch event state (rx/empty))]
      (->> result
           (rx/subs!
            (fn [evt]
              (t/is (= ::dwe/clear-edition-mode (ptk/type evt))))
            (fn [err]
              (done)
              (js/console.error err)
              (t/do-report {:type :error :message "Stream error" :actual err}))
            (fn [_]
              (done)))))))

(t/deftest test-handle-interrupt-noop
  (t/async
    done
    (let [event    (dwcm/handle-interrupt)
          state    {}
          result   (ptk/watch event state (rx/empty))
          emitted? (atom false)]
      (->> result
           (rx/subs!
            (fn [_]
              (reset! emitted? true))
            (fn [err]
              (done)
              (js/console.error err)
              (t/do-report {:type :error :message "Stream error" :actual err}))
            (fn [_]
              (t/is (false? @emitted?) "should not emit any events")
              (done)))))))

(t/deftest a-thread-on-a-nested-board-follows-the-board-that-moves
  ;; A move of board-space data lists the moved board only: the board
  ;; inside it follows without a transform of its own.
  (cthi/reset-idmap!)
  (let [file     (-> (cthf/sample-file :file1)
                     (ctho/add-frame :outer :x 10 :y 20 :width 200 :height 100)
                     (ctho/add-frame :inner :x 30 :y 40 :width 50 :height 50
                                     :parent-label :outer)
                     (update :data cfbs/data->board-space))
        outer-id (:id (cths/get-shape file :outer))
        inner-id (:id (cths/get-shape file :inner))
        page-id  (-> file :data :pages first)
        objects  (get-in file [:data :pages-index page-id :objects])
        thread   {:id (random-uuid) :frame-id inner-id :position (gpt/point 35 45)}
        moves    (#'dwcm/moved-thread-positions objects [thread] [outer-id]
                                                {outer-id (gmt/translate-matrix (gpt/point 5 3))}
                                                nil)]
    (t/is (= 1 (count moves)))
    (t/is (gpt/close? (gpt/point 40 48) (second (first moves))))))

(t/deftest a-thread-on-a-board-that-does-not-move-stays
  (cthi/reset-idmap!)
  (let [file     (-> (cthf/sample-file :file1)
                     (ctho/add-frame :board :x 10 :y 20 :width 200 :height 100)
                     (ctho/add-frame :other :x 300 :y 20 :width 50 :height 50))
        board-id (:id (cths/get-shape file :board))
        other-id (:id (cths/get-shape file :other))
        page-id  (-> file :data :pages first)
        objects  (get-in file [:data :pages-index page-id :objects])
        thread   {:id (random-uuid) :frame-id other-id :position (gpt/point 310 30)}]
    (t/is (empty? (#'dwcm/moved-thread-positions objects [thread] [board-id]
                                                 {board-id (gmt/translate-matrix (gpt/point 5 3))}
                                                 nil)))))
