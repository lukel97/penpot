;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS SUBSIDIARY SL

(ns app.features.board-space
  "Backend boundary for clients that work with board-space geometry.

  Storage stays in page space. A client that declares the
  `fdata/board-space` feature gets its file converted to board space
  where it is served, and its changes are applied to a board-space copy
  of the pages and components they touch, then written back as page
  space."
  (:require
   [app.common.files.board-space :as cfbs]
   [app.common.files.changes :as cpc]))

(set! *warn-on-reflection* true)

(defn requested?
  "True when the client features of `params` ask for board space."
  [params]
  (contains? (:features params) cfbs/feature))

(defn file->board-space
  "Converts the inline pages and components of `file` to board space.
  Pages that are still pointers are left as they are: the caller
  realizes them first."
  [file]
  (update file :data cfbs/data->board-space))

(defn- touched-containers
  "Paths of the containers `changes` touch: pages by `:page-id` or by the
  page an `:add-page` carries, components by `:component-id` or by the
  component a component change names."
  [changes]
  (reduce (fn [paths {:keys [type page-id component-id id page]}]
            (cond-> paths
              (some? page-id)
              (conj [:pages-index page-id])

              (and (= type :add-page) (some? (:id page)))
              (conj [:pages-index (:id page)])

              (some? component-id)
              (conj [:components component-id])

              (contains? #{:add-component :mod-component :del-component
                           :restore-component :purge-component}
                         type)
              (conj [:components id])))
          #{}
          changes))

(defn- decode-objects
  "Reads every shape of `objects`, so maps derived from it share the
  decoded shapes and identity tells changed shapes from unchanged ones."
  [objects]
  (run! (partial get objects) (keys objects))
  objects)

(defn- container-objects
  [data path]
  (let [container (get-in data path)]
    (when (contains? container :objects)
      (:objects container))))

(defn- clear-mark
  "Page-space `data` without the board-space mark it carried while
  changes applied to it. `options` are its options from before it was
  marked: with none, `:options` goes too unless the changes set one."
  [data options]
  (if (some? options)
    (update data :options dissoc :board-space)
    (cfbs/unmark data)))

(defn process-changes
  "Applies board-space `changes` to page-space file `data`. The touched
  containers are converted to board space, the changes are applied
  there and the result is written back as page space: shapes the
  changes did not touch, and that no changed board moves, keep their
  stored values."
  [data changes]
  (let [paths   (touched-containers changes)
        options (:options data)
        stored  (reduce (fn [result path]
                          (if-let [objects (container-objects data path)]
                            (assoc result path (decode-objects objects))
                            result))
                        {}
                        paths)
        local   (update-vals stored cfbs/objects->board-space)

        data    (-> (reduce-kv (fn [data path objects]
                                 (assoc-in data (conj path :objects) objects))
                               data
                               local)
                    (assoc-in [:options :board-space] true)
                    (cpc/process-changes changes))]

    (-> (reduce (fn [data path]
                  (if-let [objects (container-objects data path)]
                    (assoc-in data (conj path :objects)
                              (if (contains? stored path)
                                (cfbs/write-back-objects (get stored path)
                                                         (get local path)
                                                         objects)
                                (cfbs/objects->page-space objects)))
                    data))
                data
                paths)
        (clear-mark options))))
