;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS SUBSIDIARY SL

(ns app.common.files.page-view
  "Page-geometry accessor for board-space objects.

  `page-objects` wraps board-space objects in a lazy map whose shapes
  read with page-space geometry: a shape is converted with the world
  matrix of its board the first time it is read, and the result is kept
  while neither the stored shape nor that matrix change. Moving,
  rotating or flipping a board changes the matrix of its contents, so
  they convert again the next time something reads them.

  Readers that need page geometry (hit tests, snapping, rulers, the
  design tab, the SVG renderer) take the view; code that works on the
  stored values (render-wasm, the worker, the code that applies
  changes) takes `stored-objects`. A shape assoc'd on the view is a
  page-space shape: `stored-objects` converts it back with the world
  matrices the view sees.

  `page-data`, `page-file` and `page-files` give file data whose pages
  and components read through views. Data without board-space geometry
  is returned as is."
  (:require
   [app.common.data :as d]
   [app.common.data.macros :as dm]
   [app.common.files.board-space :as cfbs]
   [app.common.files.helpers :as cfh]
   [app.common.geom.board-space :as gbs]
   [app.common.geom.shapes :as gsh]
   [app.common.math :as mth]
   [app.common.transit :as t]
   [app.common.types.modifiers :as ctm]
   [app.common.types.path :as path]
   [app.common.types.path.impl :as path.impl]
   [app.common.uuid :as uuid]
   [clojure.core :as c])
  #?(:clj
     (:import
      java.util.concurrent.ConcurrentHashMap)))

#?(:clj (set! *warn-on-reflection* true))

(def ^:private max-depth 256)

(def ^:private index-frames-key
  :app.common.types.shape-tree/index-frames)

(defn same-matrix?
  "True when both matrices are nil (the identity) or have the same
  entries."
  [m1 m2]
  (cond
    (identical? m1 m2) true
    (or (nil? m1) (nil? m2)) false
    :else
    (and (== (dm/get-prop m1 :a) (dm/get-prop m2 :a))
         (== (dm/get-prop m1 :b) (dm/get-prop m2 :b))
         (== (dm/get-prop m1 :c) (dm/get-prop m2 :c))
         (== (dm/get-prop m1 :d) (dm/get-prop m2 :d))
         (== (dm/get-prop m1 :e) (dm/get-prop m2 :e))
         (== (dm/get-prop m1 :f) (dm/get-prop m2 :f)))))

(declare ^:private view-world)

#?(:cljs
   (def ^:private shape-cache
     "Stored shape => #js [world page-shape]. Keeps converted shapes
     identical while neither the stored shape nor its world matrix
     change, so memoized UI and `identical?` checks keep working."
     (js/WeakMap.)))

#?(:cljs
   (def ^:private view-cache
     "Stored objects => view"
     (js/WeakMap.)))

#?(:cljs
   (defn- page-shape
     [shape world]
     (if (nil? world)
       shape
       (let [entry (.get ^js shape-cache shape)]
         (if (and (some? entry) (same-matrix? world (aget entry 0)))
           (aget entry 1)
           (let [result (gbs/transform-geometry shape world)]
             (.set ^js shape-cache shape #js [world result])
             result)))))

   :clj
   (defn- page-shape
     [shape world]
     (gbs/transform-geometry shape world)))

(defn- frames-unchanged?
  "True when replacing `old` with `new` changes no world matrix."
  [old new]
  (and (not (gbs/board? old))
       (not (gbs/board? new))))

#?(:cljs
   (deftype PageObjectsEntry [key view]
     c/IMapEntry
     (-key [_] key)
     (-val [_] (c/-lookup view key))

     c/IHash
     (-hash [this]
       (hash [key (c/-val this)]))

     c/IEquiv
     (-equiv [this other]
       (and (c/map-entry? other)
            (= key (c/key other))
            (= (c/-val this) (c/val other))))

     c/ISequential
     c/ISeqable
     (-seq [this]
       (cons key (lazy-seq (cons (c/-val this) nil))))

     c/ICounted
     (-count [_] 2)

     c/IIndexed
     (-nth [node n]
       (cond (== n 0) key
             (== n 1) (c/-val node)
             :else    (throw (js/Error. "Index out of bounds"))))

     (-nth [node n not-found]
       (cond (== n 0) key
             (== n 1) (c/-val node)
             :else    not-found))

     c/ILookup
     (-lookup [node k]
       (c/-nth node k nil))
     (-lookup [node k not-found]
       (c/-nth node k not-found))

     c/IFn
     (-invoke [node k]
       (c/-nth node k))
     (-invoke [node k not-found]
       (c/-nth node k not-found))

     c/IPrintWithWriter
     (-pr-writer [this writer opts]
       (c/pr-sequential-writer
        writer
        (fn [item w _]
          (c/-write w (pr-str item)))
        "[" ", " "]"
        opts
        this))))

#?(:cljs
   (deftype PageObjects [stored overrides extra
                         ^:mutable worlds
                         ^:mutable derived-meta
                         explicit-meta]
     ;; `stored`: the board-space objects (any map).
     ;; `overrides`: id => page-space shape, for shapes assoc'd on the view.
     ;; `extra`: how many override keys are not in `stored`.
     ;; `worlds`: js/Map frame-id string => world matrix, filled
     ;; lazily. Each shape holds its own instance of its frame id, so
     ;; the key is the id's string.
     ;; `explicit-meta`: metadata set with `with-meta`, or ::none.

     Object
     (toString [this]
       (pr-str* this))
     (equiv [this other]
       (c/-equiv this other))

     c/IWithMeta
     (-with-meta [_ new-meta]
       (PageObjects. stored overrides extra worlds nil new-meta))

     c/IMeta
     (-meta [this]
       ;; CLJS keywords are not interned: compare by name
       (if (keyword-identical? explicit-meta ::none)
         (or derived-meta
             (let [m (meta stored)
                   m (if-let [frames (get m index-frames-key)]
                       (assoc m index-frames-key
                              (lazy-seq (keep #(c/-lookup this (get % :id)) frames)))
                       m)]
               (set! (.-derived-meta this) m)
               m))
         explicit-meta))

     c/IIterable
     (-iterator [this]
       (c/seq-iter this))

     c/ICollection
     (-conj [this entry]
       (cond
         (map-entry? entry)
         (c/-assoc this (c/-key entry) (c/-val entry))

         (vector? entry)
         (c/-assoc this (c/-nth entry 0) (c/-nth entry 1))

         :else
         (loop [ret this es (seq entry)]
           (if (nil? es)
             ret
             (let [e (first es)]
               (if (vector? e)
                 (recur (c/-assoc ret (c/-nth e 0) (c/-nth e 1))
                        (next es))
                 (throw (js/Error. "conj on a map takes map entries or seqables of map entries"))))))))

     c/IEmptyableCollection
     (-empty [_] {})

     c/IEquiv
     (-equiv [this other]
       (equiv-map this other))

     c/IHash
     (-hash [this]
       (hash-unordered-coll this))

     c/ISeqable
     (-seq [this]
       (let [extra-keys (when (pos? extra)
                          (remove #(contains? stored %) (keys overrides)))]
         (seq (concat (map #(PageObjectsEntry. % this) (keys stored))
                      (map #(PageObjectsEntry. % this) extra-keys)))))

     c/ICounted
     (-count [_]
       (+ (count stored) extra))

     c/ILookup
     (-lookup [this k]
       (if (and (some? overrides) (c/-contains-key? overrides k))
         (c/-lookup overrides k)
         (when-let [shape (get stored k)]
           (page-shape shape (view-world this (get shape :frame-id) 0)))))

     (-lookup [this k not-found]
       (if (c/-contains-key? this k)
         (c/-lookup this k)
         not-found))

     c/IAssociative
     (-assoc [this k v]
       (let [old (c/-lookup this k)]
         (if (identical? old v)
           this
           (PageObjects. stored
                         (assoc overrides k v)
                         (if (or (contains? stored k) (contains? overrides k)) extra (inc extra))
                         (if (frames-unchanged? old v) worlds (js/Map.))
                         nil
                         explicit-meta))))

     (-contains-key? [_ k]
       (or (contains? stored k)
           (contains? overrides k)))

     c/IFind
     (-find [this k]
       (when (c/-contains-key? this k)
         (PageObjectsEntry. k this)))

     c/IMap
     (-dissoc [this k]
       (if (c/-contains-key? this k)
         (let [old (c/-lookup this k)]
           (PageObjects. (dissoc stored k)
                         (dissoc overrides k)
                         (if (and (contains? overrides k) (not (contains? stored k))) (dec extra) extra)
                         (if (gbs/board? old) (js/Map.) worlds)
                         nil
                         explicit-meta))
         this))

     c/IKVReduce
     (-kv-reduce [this f init]
       (let [stop?  (volatile! false)
             step   (fn [acc k v]
                      (let [r (f acc k v)]
                        (if (reduced? r)
                          (do (vreset! stop? true) r)
                          r)))
             acc    (reduce-kv (fn [acc k shape]
                                 (if (contains? overrides k)
                                   (step acc k (get overrides k))
                                   (step acc k (page-shape shape (view-world this (get shape :frame-id) 0)))))
                               init
                               stored)]
         (if (or @stop? (zero? extra))
           acc
           (reduce-kv (fn [acc k v]
                        (if (contains? stored k)
                          acc
                          (f acc k v)))
                      acc
                      overrides))))

     c/IFn
     (-invoke [this k]
       (c/-lookup this k))
     (-invoke [this k not-found]
       (c/-lookup this k not-found))

     c/IPrintWithWriter
     (-pr-writer [this writer opts]
       (c/pr-sequential-writer
        writer
        (fn [item w _]
          (c/-write w (pr-str (c/-key item)))
          (c/-write w \space)
          (c/-write w (pr-str (c/-val item))))
        "#penpot/page-objects {" ", " "}"
        opts
        (seq this))))

   :clj
   (deftype PageObjects [stored overrides extra
                         ^ConcurrentHashMap worlds
                         ^ConcurrentHashMap shapes
                         explicit-meta]
     clojure.lang.IHashEq
     (hasheq [this]
       (clojure.lang.Murmur3/hashUnordered this))

     clojure.lang.Seqable
     (seq [this]
       (let [extra-keys (when (pos? extra)
                          (remove #(contains? stored %) (keys overrides)))]
         (seq (map (fn [k] (clojure.lang.MapEntry/create k (.valAt this k)))
                   (concat (keys stored) extra-keys)))))

     java.lang.Iterable
     (iterator [this]
       (let [^java.util.List entries (vec (seq this))]
         (.iterator entries)))

     clojure.lang.IPersistentCollection
     (equiv [this other]
       (and (map? other)
            (= (count this) (count other))
            (every? (fn [[k v]] (= v (get other k ::none))) this)))

     clojure.lang.IPersistentMap
     (cons [this o]
       (if (map-entry? o)
         (.assoc this (key o) (val o))
         (if (vector? o)
           (.assoc this (nth o 0) (nth o 1))
           (reduce (fn [m e] (.cons ^clojure.lang.IPersistentMap m e)) this (seq o)))))

     (empty [_] {})

     (containsKey [_ k]
       (or (contains? stored k)
           (contains? overrides k)))

     (entryAt [this k]
       (when (.containsKey this k)
         (clojure.lang.MapEntry/create k (.valAt this k))))

     (valAt [this k]
       (if (contains? overrides k)
         (get overrides k)
         (when-let [shape (get stored k)]
           (let [cached (.get shapes k)]
             (if (some? cached)
               cached
               (let [result (page-shape shape (view-world this (get shape :frame-id) 0))]
                 (.put shapes k result)
                 result))))))

     (valAt [this k not-found]
       (if (.containsKey this k)
         (.valAt this k)
         not-found))

     (assoc [this k v]
       (let [old (.valAt this k)]
         (if (identical? old v)
           this
           (PageObjects. stored
                         (assoc overrides k v)
                         (if (or (contains? stored k) (contains? overrides k)) extra (inc extra))
                         (if (frames-unchanged? old v) worlds (ConcurrentHashMap.))
                         (ConcurrentHashMap.)
                         explicit-meta))))

     (assocEx [_ _ _]
       (throw (UnsupportedOperationException. "method not implemented")))

     (without [this k]
       (if (.containsKey this k)
         (PageObjects. (dissoc stored k)
                       (dissoc overrides k)
                       (if (and (contains? overrides k) (not (contains? stored k))) (dec extra) extra)
                       (if (gbs/board? (.valAt this k)) (ConcurrentHashMap.) worlds)
                       (ConcurrentHashMap.)
                       explicit-meta)
         this))

     clojure.lang.IKVReduce
     (kvreduce [this f init]
       (reduce (fn [acc k]
                 (let [r (f acc k (.valAt this k))]
                   (if (reduced? r) (reduced @r) r)))
               init
               (concat (keys stored)
                       (when (pos? extra)
                         (remove #(contains? stored %) (keys overrides))))))

     clojure.lang.IFn
     (invoke [this k]
       (.valAt this k))
     (invoke [this k not-found]
       (.valAt this k not-found))

     clojure.lang.IObj
     (withMeta [_ new-meta]
       (PageObjects. stored overrides extra worlds shapes new-meta))

     clojure.lang.IMeta
     (meta [this]
       (if (identical? explicit-meta ::none)
         (let [m (meta stored)]
           (if-let [frames (get m index-frames-key)]
             (assoc m index-frames-key (keep #(.valAt this (get % :id)) frames))
             m))
         explicit-meta))

     clojure.lang.Counted
     (count [_]
       (+ (count stored) extra))))

#?(:cljs (es6-iterable PageObjects))

#?(:clj
   (defmethod print-method PageObjects
     [o ^java.io.Writer w]
     (.write w "#penpot/page-objects ")
     (print-method (into {} o) w)))

(defn- view-world
  "World matrix of the space of board `frame-id` as seen through `view`.
  A board assoc'd on the view is in page space, so its own space is its
  world matrix."
  [view frame-id depth]
  (if (or (nil? frame-id) (= frame-id uuid/zero) (> depth max-depth))
    nil
    (let [^PageObjects view view
          worlds (.-worlds view)
          cached #?(:cljs (.get ^js worlds (str frame-id))
                    :clj (.get ^ConcurrentHashMap worlds frame-id))]
      (if (some? cached)
        ;; CLJS keywords are not interned: compare by name
        (if (#?(:cljs keyword-identical? :clj identical?) cached ::identity) nil cached)
        (let [overrides (.-overrides view)
              result
              (if (contains? overrides frame-id)
                (let [frame (get overrides frame-id)]
                  (when (gbs/board? frame)
                    (gbs/space-matrix frame)))
                (let [frame (get (.-stored view) frame-id)]
                  (when (gbs/board? frame)
                    (let [parent (get frame :frame-id)]
                      (gbs/multiply (when-not (= parent frame-id)
                                      (view-world view parent (inc depth)))
                                    (gbs/space-matrix frame))))))]
          #?(:cljs (.set ^js worlds (str frame-id) (d/nilv result ::identity))
             :clj (.put ^ConcurrentHashMap worlds frame-id (d/nilv result ::identity)))
          result)))))

(defn page-objects?
  [o]
  (instance? PageObjects o))

(defn plain-view?
  "True when `objects` is a view that reads every shape from its stored
  objects: no shape was assoc'd on it and it has no metadata of its
  own."
  [objects]
  (and (page-objects? objects)
       (let [^PageObjects view objects]
         (and (empty? (.-overrides view))
              (= ::none (.-explicit-meta view))))))

(defn page-objects
  "A lazy map over board-space `objects` whose shapes read with
  page-space geometry. The same stored map always gives the same view
  (CLJS)."
  [objects]
  (cond
    (nil? objects) nil
    (page-objects? objects) objects
    :else
    #?(:cljs
       (or (.get ^js view-cache objects)
           (let [view (PageObjects. objects {} 0 (js/Map.) nil ::none)]
             (.set ^js view-cache objects view)
             view))
       :clj
       (PageObjects. objects {} 0 (ConcurrentHashMap.) (ConcurrentHashMap.) ::none))))

(defn frame-world
  "World matrix of the space of board `frame-id`. Works with views and
  with plain board-space objects; nil is the identity."
  [objects frame-id]
  (if (page-objects? objects)
    (view-world objects frame-id 0)
    (gbs/get-frame-world-matrix objects frame-id)))

(defn get-page-shape
  "The shape `id` of board-space `objects` with page-space geometry."
  [objects id]
  (if (page-objects? objects)
    (get objects id)
    (when-let [shape (get objects id)]
      (gbs/shape->page objects shape))))

(defn stored-content->page
  "Path `content` computed in the space of board `frame-id`, as
  render-wasm computes it for the shapes it holds, moved to page space
  as seen through `objects`."
  [objects frame-id content]
  (let [world (frame-world objects frame-id)]
    (if (or (nil? world) (nil? content))
      content
      (path/transform-content content world))))

(defn to-stored
  "Converts a page-space `shape` to the space of board `frame-id` (its
  own `:frame-id` by default) as seen through the view `objects`. Plain
  objects hold page-space shapes, so `shape` stays."
  ([objects shape]
   (to-stored objects shape (get shape :frame-id)))
  ([objects shape frame-id]
   (if (page-objects? objects)
     (gbs/transform-geometry shape (gbs/inverse (view-world objects frame-id 0)))
     shape)))

(defn to-stored-shapes
  "Converts page-space `shapes` about to be added to the view `objects`
  to the space of their boards. A shape's board may be one of `shapes`."
  [objects shapes]
  (if (page-objects? objects)
    (let [new-boards (into {}
                           (comp (filter gbs/board?)
                                 (map (juxt :id identity)))
                           shapes)
          world-of   (fn world-of [frame-id depth]
                       (if-let [board (get new-boards frame-id)]
                         ;; A page-space board: its space is its world
                         (when (< depth max-depth)
                           (gbs/space-matrix board))
                         (view-world objects frame-id 0)))]
      (mapv (fn [shape]
              (gbs/transform-geometry shape (gbs/inverse (world-of (get shape :frame-id) 0))))
            shapes))
    shapes))

(defn stored-objects
  "The board-space objects behind `objects`. Shapes assoc'd on a view
  are in page space; they are converted with the world matrices the
  view gives."
  [objects]
  (if (page-objects? objects)
    (let [^PageObjects view objects
          stored    (.-stored view)
          overrides (.-overrides view)]
      (if (empty? overrides)
        stored
        (reduce-kv (fn [result id shape]
                     (assoc result id (to-stored view shape)))
                   stored
                   overrides)))
    objects))

(defn move-subtree
  "Moves shape `id` of `objects` and everything inside it by `delta` (a
  point), as code that draws a board on its own does (the viewer,
  exports and thumbnails). Through a page view only the shape and what
  shares its space move: the contents of a board follow it, so they are
  neither moved twice nor converted. Plain objects move every shape."
  [objects id delta]
  (let [ids  (if (page-objects? objects)
               (gbs/space-members (stored-objects objects) id)
               (cons id (cfh/get-children-ids objects id)))
        move (fn [objects id]
               (d/update-when objects id gsh/transform-shape (ctm/move-modifiers delta)))]
    (reduce move objects ids)))

;; A view crosses to the worker or the clipboard as a plain map of
;; page-space shapes.
(t/add-handlers!
 {:id "map"
  :class PageObjects
  :wfn #(into {} %)})

;; --- Pages and file data

#?(:cljs (def ^:private container-cache (js/WeakMap.)))
#?(:cljs (def ^:private data-cache (js/WeakMap.)))

(defn- memoize-by-identity
  [#?(:cljs cache :clj _) key f]
  #?(:cljs (or (.get ^js cache key)
               (let [result (f key)]
                 (.set ^js cache key result)
                 result))
     :clj (f key)))

(defn page-container
  "A page or component whose `:objects` read with page geometry."
  [container]
  (if (and (some? container) (some? (get container :objects)))
    (memoize-by-identity #?(:cljs container-cache :clj nil) container
                         #(update % :objects page-objects))
    container))

(defn stored-container
  [container]
  (if (page-objects? (get container :objects))
    (update container :objects stored-objects)
    container))

(defn page-data
  "File data whose pages and components read with page geometry.
  Returns `data` as is for files without board-space geometry."
  [data]
  (if (and (some? data)
           (cfbs/board-space-data? data)
           (not (::stored (meta data))))
    (memoize-by-identity
     #?(:cljs data-cache :clj nil) data
     (fn [data]
       (let [view (-> data
                      (d/update-when :pages-index
                                     (fn [pages]
                                       (memoize-by-identity #?(:cljs data-cache :clj nil) pages
                                                            #(d/update-vals % page-container))))
                      (d/update-when :components
                                     (fn [components]
                                       (memoize-by-identity #?(:cljs data-cache :clj nil) components
                                                            #(d/update-vals % page-container)))))]
         (vary-meta view assoc
                    ::stored data
                    ::containers (select-keys view [:pages-index :components])))))
    data))

(defn- stored-containers
  "The board-space form of `containers` of a page view: the shapes
  changed through their views are converted, and so are the objects of
  a container added with page geometry."
  [containers]
  (d/update-vals containers
                 (fn [container]
                   (let [objects (get container :objects)]
                     (cond
                       (nil? objects)
                       container

                       (page-objects? objects)
                       (assoc container :objects (stored-objects objects))

                       :else
                       (assoc container :objects (cfbs/objects->board-space objects)))))))

(defn stored-data
  "The stored file data behind `data`. A page view changed since
  `page-data` made it gives back its changes, in board space."
  [data]
  (let [mdata  (meta data)
        stored (get mdata ::stored)]
    (if (nil? stored)
      data
      (let [containers (get mdata ::containers)
            kept?      (fn [k v]
                         (identical? v (get containers k (get stored k))))]
        (if (and (= (count data) (count stored))
                 (every? (fn [[k v]] (kept? k v)) data))
          stored
          (with-meta
            (reduce-kv (fn [result k v]
                         (assoc result k
                                (cond
                                  (kept? k v)
                                  (get stored k)

                                  (contains? containers k)
                                  (stored-containers v)

                                  :else
                                  v)))
                       {}
                       data)
            (meta stored)))))))

(defn page-file
  "A file whose data reads with page geometry."
  [file]
  (let [data (get file :data)]
    (if (and (some? data) (cfbs/board-space-data? data))
      (memoize-by-identity #?(:cljs data-cache :clj nil) file
                           #(assoc % :data (page-data data)))
      file)))

(defn page-files
  "A map of files whose data reads with page geometry."
  [files]
  (if (some (fn [[_ file]] (cfbs/board-space-data? (get file :data))) files)
    (memoize-by-identity #?(:cljs data-cache :clj nil) files
                         #(d/update-vals % page-file))
    files))

;; --- Comparison with float tolerance

;; Moving a double between spaces errs by a few ulps of the largest
;; magnitude involved, about 1e-16 of it: far below any real edit.
(def ^:private precision 1e-9)

;; Path coordinates are float32: one ulp is about 6e-8 of the value, and
;; a round trip between spaces rounds twice.
(def ^:private float32-precision 2.5e-7)

(defn- close-num*
  [precision a b scale]
  (if (and (number? a) (number? b))
    (<= (mth/abs (- a b))
        (* precision (+ 1 (mth/abs a) scale)))
    (= a b)))

(defn- close-num?
  [a b scale]
  (close-num* precision a b scale))

(defn- close-point?
  [a b scale]
  (and (close-num? (get a :x) (get b :x) scale)
       (close-num? (get a :y) (get b :y) scale)))

(defn- close-rect?
  [a b scale]
  (and (close-num? (get a :x) (get b :x) scale)
       (close-num? (get a :y) (get b :y) scale)
       (close-num? (get a :width) (get b :width) scale)
       (close-num? (get a :height) (get b :height) scale)))

(defn- close-matrix?
  "Linear entries against a fixed tolerance, translation against one
  that grows with the coordinates."
  [a b scale]
  (and (close-num? (dm/get-prop a :a) (dm/get-prop b :a) 0)
       (close-num? (dm/get-prop a :b) (dm/get-prop b :b) 0)
       (close-num? (dm/get-prop a :c) (dm/get-prop b :c) 0)
       (close-num? (dm/get-prop a :d) (dm/get-prop b :d) 0)
       (close-num? (dm/get-prop a :e) (dm/get-prop b :e) scale)
       (close-num? (dm/get-prop a :f) (dm/get-prop b :f) scale)))

(defn- close-angle?
  [a b]
  (if (and (number? a) (number? b))
    (let [diff (mth/abs (- (mod a 360) (mod b 360)))]
      (or (<= diff 1e-7) (<= (- 360 diff) 1e-7)))
    (= a b)))

(defn- read-slots
  "The type of a path segment and the slots it reads."
  [type c1x c1y c2x c2y x y]
  (case type
    (:move-to :line-to) [type x y]
    :curve-to           [type c1x c1y c2x c2y x y]
    :close-path         [type]))

(defn same-segments?
  "True when the PathData contents `a` and `b` have the same segment
  types and `close-num?` holds for each pair of the slots each type
  reads: x and y for a move or a line, the control points too for a
  curve, none for a close path. The other slots can hold numbers that
  no transform moves: render-wasm leaves them in every close path it
  writes, so a bool made again with the same geometry can differ
  there. `get-handlers` reads x and y of a close path that a curve
  follows directly, but render-wasm starts each subpath with a move."
  [a b close-num?]
  (let [size (count a)]
    (and (= size (count b))
         (loop [index 0]
           (if (< index size)
             (let [sa (path.impl/-lookup a index read-slots)
                   sb (path.impl/-lookup b index read-slots)]
               (if (and (= (nth sa 0) (nth sb 0))
                        (every? true? (map close-num? (rest sa) (rest sb))))
                 (recur (inc index))
                 false))
             true)))))

(defn- close-content?
  [a b scale]
  (cond
    (identical? a b) true
    ;; Legacy path content is read as PathData
    (and (or (path.impl/path-data? a) (path.impl/path-data? b))
         (not (and (path.impl/path-data? a) (path.impl/path-data? b)))
         (sequential? (if (path.impl/path-data? a) b a)))
    (close-content? (path/content a) (path/content b) scale)

    (and (path.impl/path-data? a) (path.impl/path-data? b))
    (same-segments? a b #(close-num* float32-precision %1 %2 scale))

    :else (= a b)))

(defn- close-position-data?
  [a b scale]
  (and (= (count a) (count b))
       (every? true?
               (map (fn [ea eb]
                      (and (close-num? (get ea :x) (get eb :x) scale)
                           (close-num? (get ea :y) (get eb :y) scale)
                           (= (dissoc ea :x :y) (dissoc eb :x :y))))
                    a b))))

(defn geometry-close?
  "Compares two values of a geometry `attr`, allowing for the float
  error of moving a value between spaces. `scale` is the largest
  coordinate magnitude involved in the conversion."
  [attr a b scale]
  (cond
    (identical? a b) true
    ;; Missing labels read as their defaults
    (= attr :rotation) (close-angle? (d/nilv a 0) (d/nilv b 0))
    (contains? #{:flip-x :flip-y} attr) (= (true? a) (true? b))
    (or (nil? a) (nil? b)) (= a b)
    :else
    (case attr
      (:x :y :width :height)
      (close-num? a b scale)
      :selrect       (close-rect? a b scale)
      :points        (and (= (count a) (count b))
                          (every? true? (map #(close-point? %1 %2 scale) a b)))
      (:transform :transform-inverse)
      (close-matrix? a b scale)
      :position-data (close-position-data? a b scale)
      :content       (close-content? a b scale)
      :svg-viewbox   (close-rect? a b scale)
      (= a b))))

(defn matrix-scale
  "Magnitude used to size the tolerance of `geometry-close?` for values
  moved by the given world matrices."
  [& matrices]
  (reduce (fn [acc mtx]
            (if (nil? mtx)
              acc
              (max acc
                   (mth/abs (d/check-num (dm/get-prop mtx :e) 0))
                   (mth/abs (d/check-num (dm/get-prop mtx :f) 0)))))
          0
          matrices))
