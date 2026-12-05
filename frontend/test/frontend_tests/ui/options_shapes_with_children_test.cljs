;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS SUBSIDIARY SL

(ns frontend-tests.ui.options-shapes-with-children-test
  "The design panel reads the styles of the selection and its descendants
  from the stored shapes, and keeps the previous shapes when only their
  geometry changed, so moving a board recomputes no menu."
  (:require
   [app.common.data :as d]
   [app.common.geom.rect :as grc]
   [app.common.uuid :as uuid]
   [app.main.ui.workspace.sidebar.options :as options]
   [cljs.test :as t :include-macros true]))

(def ^:private get-shapes-with-children
  @#'options/get-shapes-with-children)

(def ^:private same-styles?
  @#'options/same-styles?)

(defn- shape
  [id type & {:as attrs}]
  (merge {:id id :type type :selrect (grc/make-rect 0 0 10 10)} attrs))

(t/deftest shapes-with-children-lists-the-selection-then-its-descendants
  (let [board  (uuid/next)
        group  (uuid/next)
        rect-a (uuid/next)
        rect-b (uuid/next)
        rect-c (uuid/next)
        objects {board  (shape board :frame :shapes [group rect-a])
                 group  (shape group :group :shapes [rect-b])
                 rect-a (shape rect-a :rect)
                 rect-b (shape rect-b :rect)
                 rect-c (shape rect-c :rect)}]
    (t/is (= [board rect-c group rect-a rect-b]
             (mapv :id (get-shapes-with-children objects (d/ordered-set board rect-c)))))))

(t/deftest shapes-with-children-skips-missing-shapes
  (let [board   (uuid/next)
        missing (uuid/next)
        objects {board (shape board :frame :shapes [missing])}]
    (t/is (= [board] (mapv :id (get-shapes-with-children objects [board]))))))

(t/deftest shapes-that-only-moved-keep-their-styles
  (let [id    (uuid/next)
        a     (shape id :rect :fills [{:fill-color "#000000"}])
        moved (assoc a :x 50 :y 60 :selrect (grc/make-rect 50 60 10 10))]
    (t/is (true? (same-styles? [a] [moved])))))

(t/deftest shapes-with-another-fill-change-their-styles
  (let [id      (uuid/next)
        a       (shape id :rect :fills [{:fill-color "#000000"}])
        recolor (assoc a :fills [{:fill-color "#ffffff"}])]
    (t/is (false? (same-styles? [a] [recolor])))))

(t/deftest another-selection-changes-the-styles
  (let [a (shape (uuid/next) :rect)
        b (shape (uuid/next) :rect)]
    (t/is (false? (same-styles? [a] [a b])))
    (t/is (false? (same-styles? [a] [b])))))

(t/deftest no-previous-shapes-change-the-styles
  (t/is (false? (same-styles? nil []))))
