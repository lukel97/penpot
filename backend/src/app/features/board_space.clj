;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS SUBSIDIARY SL

(ns app.features.board-space
  "Backend boundary for board-space geometry.

  `fdata/board-space` names both a way to store a file and a way for a
  client to work. A file with the feature stores its geometry in board
  space, and its data carries `[:options :board-space]`; a client that
  declares the feature works in board space. When the two differ, the
  backend converts: it serves the file in the client's space, and
  applies the client's changes to a copy of the pages and components
  they touch in the client's space, written back in the file's.

  The data of a file follows its features when it is stored
  (`sync-storage`): a file that gains the feature, such as a new file of
  a team that has it or a file being migrated, is converted to board
  space once.

  Storing converts the live file only, to new fragments: its saved
  versions keep the space they were saved in, and the fragments they
  shared with it. A migration
  (`app.features.file-snapshots/migrate-to-board-space`) gives each
  version its own board-space copy too. A version in the other space is
  served in the client's space (`for-client`); restoring one keeps the
  live file in its own space (`keep-file-space`), and the restored data
  is converted when it is stored."
  (:require
   [app.common.files.board-space :as cfbs]
   [app.common.files.changes :as cpc]
   [app.features.fdata :as fdata]))

(set! *warn-on-reflection* true)

(defn requested?
  "True when the client features of `params` ask for board space."
  [params]
  (contains? (:features params) cfbs/feature))

(defn stored?
  "True when the data of `file` is stored in board space."
  [file]
  (cfbs/board-space-data? (:data file)))

(defn for-client
  "`file` as the client of `params` reads it: in board space when the
  client works in board space, in page space otherwise. A file already
  stored in that space is served as it is; otherwise its pointers are
  realized and every page and component is converted."
  [cfg file params]
  (let [client? (requested? params)]
    (if (= client? (stored? file))
      file
      (-> (fdata/realize-pointers cfg file)
          (update :data (if client? cfbs/data->board-space cfbs/data->page-space))))))

(defn needs-conversion?
  "True when the data of `file` is in another space than its features
  name, so storing it converts the data (`sync-storage`)."
  [{:keys [features data] :as file}]
  (and (some? data)
       (not= (contains? features cfbs/feature) (stored? file))))

(defn sync-storage
  "Keeps the data of `file` in the space its features name: converted to
  board space when the file has `fdata/board-space`, to page space when
  it has not. A no-op unless the feature was just added or removed."
  [cfg {:keys [features] :as file}]
  (if (needs-conversion? file)
    (-> (fdata/realize-pointers cfg file)
        (update :data (if (contains? features cfbs/feature)
                        cfbs/data->board-space
                        cfbs/data->page-space)))
    file))

(defn keep-file-space
  "`features` of data that replaces the data of `file`, such as a saved
  version being restored, with `fdata/board-space` as `file` has it. The
  file stays in the space it is stored in: storing it converts the new
  data to that space (`sync-storage`), so the caller brings that data to
  the current format first (`needs-conversion?`)."
  [features file]
  (if (contains? (:features file) cfbs/feature)
    (conj (set features) cfbs/feature)
    (disj (set features) cfbs/feature)))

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

(defn- apply-board-changes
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

(defn- apply-page-changes
  "Applies page-space `changes` to board-space file `data`, the other way
  round from `apply-board-changes`: shapes the changes did not touch,
  and that no changed board leaves in place on the page, keep their
  stored values."
  [data changes]
  (let [paths   (touched-containers changes)
        stored  (reduce (fn [result path]
                          (if-let [objects (container-objects data path)]
                            (assoc result path (decode-objects objects))
                            result))
                        {}
                        paths)
        local   (update-vals stored cfbs/objects->page-space)

        data    (-> (reduce-kv (fn [data path objects]
                                 (assoc-in data (conj path :objects) objects))
                               data
                               local)
                    (cfbs/unmark)
                    (cpc/process-changes changes))]

    (-> (reduce (fn [data path]
                  (if-let [objects (container-objects data path)]
                    (assoc-in data (conj path :objects)
                              (if (contains? stored path)
                                (cfbs/write-back-board (get stored path)
                                                       (get local path)
                                                       objects)
                                (cfbs/objects->board-space objects)))
                    data))
                data
                paths)
        (assoc-in [:options :board-space] true))))

(defn process-changes
  "Applies the `changes` of a client to file `data`. With `client?` the
  client works in board space. Changes in the space the data is stored
  in apply as they are; otherwise the touched containers are converted
  for them."
  [data changes client?]
  (let [stored? (cfbs/board-space-data? data)]
    (cond
      (= client? stored?) (cpc/process-changes data changes)
      client?             (apply-board-changes data changes)
      :else               (apply-page-changes data changes))))
