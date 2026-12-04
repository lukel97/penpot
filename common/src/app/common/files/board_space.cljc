;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS SUBSIDIARY SL

(ns app.common.files.board-space
  "Conversion of whole containers and file data between page space and
  board space (see `app.common.geom.board-space`).

  Data held in board space carries `[:options :board-space]`, so code
  that applies changes, such as the rebase of moved shapes in
  `:mov-objects`, knows which space it works in."
  (:require
   [app.common.data.macros :as dm]
   [app.common.geom.board-space :as gbs]
   [app.common.uuid :as uuid]))

#?(:clj (set! *warn-on-reflection* true))

(defn board-space-data?
  "True when the file data holds board-space geometry."
  [data]
  (true? (dm/get-in data [:options :board-space])))

(def ^:private none
  "Stands for a cached nil."
  #?(:cljs #js {} :clj (Object.)))

(defn- frame-cache
  "A mutable map frame id => matrix for one conversion. CLJS keys it by
  the id's string, which is cheaper to hash than the id."
  []
  #?(:cljs (js/Map.) :clj (java.util.HashMap.)))

(defn- cached-for-frame
  "The value `(compute frame-id)` kept in `cache`."
  [cache frame-id compute]
  #?(:cljs
     (let [key   (str frame-id)
           found (.get ^js cache key)]
       (if (some? found)
         (when-not (identical? found none) found)
         (let [result (compute frame-id)]
           (.set ^js cache key (if (nil? result) none result))
           result)))
     :clj
     (let [^java.util.HashMap cache cache
           found (.get cache frame-id)]
       (if (some? found)
         (when-not (identical? found none) found)
         (let [result (compute frame-id)]
           (.put cache frame-id (if (nil? result) none result))
           result)))))

(defn- frame-page-space
  "Space of the frame of `shape` in page-space `objects`: the board's
  own space matrix, since its stored geometry is already in page
  space. `cache` comes from `frame-cache`."
  [objects shape cache]
  (let [frame-id (dm/get-prop shape :frame-id)]
    (when-not (or (nil? frame-id)
                  (= frame-id uuid/zero)
                  (= frame-id (dm/get-prop shape :id)))
      (cached-for-frame cache frame-id
                        (fn [frame-id]
                          (let [frame (get objects frame-id)]
                            (when (gbs/board? frame)
                              (gbs/inverse (gbs/space-matrix frame)))))))))

(defn- editable?
  [objects]
  #?(:cljs (implements? IEditableCollection objects)
     :clj (instance? clojure.lang.IEditableCollection objects)))

(defn- update-shapes
  "Applies `f` to every shape of `objects`, keeping the shapes `f`
  returns unchanged as they are, so lazily decoded maps keep them
  encoded. Returns `objects` itself when `f` changes no shape."
  [objects f]
  (if (editable? objects)
    (let [result (reduce-kv (fn [result id shape]
                              (let [shape' (f shape)]
                                (if (identical? shape shape')
                                  result
                                  (assoc! (if (nil? result) (transient objects) result) id shape'))))
                            nil
                            objects)]
      (if (nil? result) objects (persistent! result)))
    (reduce-kv (fn [result id shape]
                 (let [shape' (f shape)]
                   (if (identical? shape shape')
                     result
                     (assoc result id shape'))))
               objects
               objects)))

(defn objects->board-space
  "Converts page-space `objects` to board space."
  [objects]
  (let [cache (frame-cache)]
    (update-shapes objects
                   (fn [shape]
                     (gbs/transform-geometry shape (frame-page-space objects shape cache))))))

(def ^:private max-depth
  "Frame chains deeper than this are broken data (see
  `gbs/get-frame-world-matrix`)."
  256)

(defn- frame-world
  "World matrix of the space of board `frame-id` in board-space
  `objects`, as `gbs/get-frame-world-matrix` gives it, kept in `cache`
  (see `frame-cache`) along the frame chain."
  [objects cache frame-id depth]
  (when-not (or (nil? frame-id) (= frame-id uuid/zero) (> depth max-depth))
    (cached-for-frame cache frame-id
                      (fn [frame-id]
                        (let [frame (get objects frame-id)]
                          (when (gbs/board? frame)
                            (let [parent (dm/get-prop frame :frame-id)]
                              (gbs/multiply (when-not (= parent frame-id)
                                              (frame-world objects cache parent (inc depth)))
                                            (gbs/space-matrix frame)))))))))

(defn objects->page-space
  "Converts board-space `objects` to page space. A broken board that
  names itself as its frame stays as it is, as `objects->board-space`
  leaves it."
  [objects]
  (let [cache (frame-cache)]
    (update-shapes objects
                   (fn [shape]
                     (let [frame-id (dm/get-prop shape :frame-id)]
                       (if (or (nil? frame-id)
                               (= frame-id uuid/zero)
                               (= frame-id (dm/get-prop shape :id)))
                         shape
                         (gbs/transform-geometry shape (frame-world objects cache frame-id 0))))))))

(defn shape->page-space
  "Page-space version of the board-space `shape`, using the frame chain
  in board-space `objects`. `cache` is an optional volatile map that
  keeps world matrices by frame id."
  ([objects shape]
   (gbs/shape->page objects shape))
  ([objects shape cache]
   (gbs/shape->page objects shape cache)))

(defn- update-containers
  [data f]
  (cond-> data
    (contains? data :pages-index)
    (update :pages-index
            (fn [pages-index]
              (reduce-kv (fn [result id page]
                           (if (contains? page :objects)
                             (assoc result id (update page :objects f))
                             result))
                         pages-index
                         pages-index)))

    (contains? data :components)
    (update :components
            (fn [components]
              (reduce-kv (fn [result id component]
                           (if (contains? component :objects)
                             (assoc result id (update component :objects f))
                             result))
                         components
                         components)))))

(defn data->board-space
  "Converts page-space file data to board space and marks it."
  [data]
  (if (board-space-data? data)
    data
    (-> data
        (update-containers objects->board-space)
        (assoc-in [:options :board-space] true))))

(defn unmark
  "`data` without the board-space mark. `:options` goes too when the
  mark was all it held, as in data that had no options before it was
  marked."
  [data]
  (let [options (dissoc (:options data) :board-space)]
    (if (empty? options)
      (dissoc data :options)
      (assoc data :options options))))

(defn data->page-space
  "Converts board-space file data to page space and clears the mark."
  [data]
  (if (board-space-data? data)
    (-> data
        (update-containers objects->page-space)
        (unmark))
    data))

(defn get-rebase-matrix
  "Matrix that moves a shape stored in the space of board `from-id` to
  the space of board `to-id`, keeping its page position. Both frames
  are read from board-space `objects`. nil when it is the identity."
  [objects from-id to-id cache]
  (when-not (= from-id to-id)
    (gbs/multiply (gbs/inverse (gbs/get-frame-world-matrix objects to-id cache))
                  (gbs/get-frame-world-matrix objects from-id cache))))
