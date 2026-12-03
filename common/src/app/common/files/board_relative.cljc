;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS SUBSIDIARY SL

(ns app.common.files.board-relative
  "Board-relative shape geometry.

  In a file with the `fdata/relative-geometry` feature, the position
  attrs of a shape (`:x`, `:y`, `:selrect`, `:points`, path and bool
  `:content` and text `:position-data`) are stored relative to the
  absolute origin of its board (`:frame-id`). A board is stored
  relative to its own parent board; root shapes and shapes whose board
  is missing from the container use offset 0. Axes stay page-aligned,
  so the offset is a translation: `:transform`, `:rotation`, sizes and
  every other attr are the same in both spaces.

  Readers see absolute (page) geometry through `absolute-objects`, a
  lazy map that translates each stored shape when it is read and
  caches the result per stored shape and offset. Writers keep working
  in absolute space; the changes builder converts their output to the
  stored space (`app.common.files.changes-builder`).

  A board move then changes the stored attrs of the board alone."
  (:require
   [app.common.data :as d]
   [app.common.data.macros :as dm]
   [app.common.geom.point :as gpt]
   [app.common.geom.rect :as grc]
   [app.common.math :as mth]
   [app.common.transit :as t]
   [app.common.types.path :as path]
   [app.common.types.path.impl :as path.impl]
   [app.common.types.shape :as cts]
   [app.common.uuid :as uuid]
   [clojure.core :as c])
  #?(:clj
     (:import
      java.util.concurrent.ConcurrentHashMap)))

#?(:clj (set! *warn-on-reflection* true))

(def feature
  "The file feature that marks files with board-relative geometry."
  "fdata/relative-geometry")

(def geometry-attrs
  "Shape attrs whose stored value depends on the board offset. `:content`
  only counts for paths and bools."
  #{:x :y :selrect :points :content :position-data})

(def ^:private index-frames-key
  :app.common.types.shape-tree/index-frames)

(defn relative-data?
  "True when the file data stores board-relative geometry."
  [data]
  (true? (dm/get-in data [:options :relative-geometry])))

(defn mark-relative
  "Marks the data as storing board-relative geometry."
  [data]
  (assoc-in data [:options :relative-geometry] true))

(defn sync-file-feature
  "Makes the file feature follow the file data: present only when the
  data stores board-relative geometry."
  [file]
  (update file :features
          (fn [features]
            (if (relative-data? (:data file))
              (conj (or features #{}) feature)
              (disj (or features #{}) feature)))))

;; --- Translation

(def zero-offset (gpt/point 0 0))

(defn zero-offset?
  [offset]
  (and (== 0 (dm/get-prop offset :x))
       (== 0 (dm/get-prop offset :y))))

(defn- translate-rect
  [rect dx dy]
  (if (grc/rect? rect)
    (grc/pos->Rect (d/safe+ (dm/get-prop rect :x) dx)
                   (d/safe+ (dm/get-prop rect :y) dy)
                   (dm/get-prop rect :width)
                   (dm/get-prop rect :height)
                   (d/safe+ (dm/get-prop rect :x1) dx)
                   (d/safe+ (dm/get-prop rect :y1) dy)
                   (d/safe+ (dm/get-prop rect :x2) dx)
                   (d/safe+ (dm/get-prop rect :y2) dy))
    (if (map? rect)
      (-> rect
          (d/update-when :x d/safe+ dx)
          (d/update-when :y d/safe+ dy)
          (d/update-when :x1 d/safe+ dx)
          (d/update-when :y1 d/safe+ dy)
          (d/update-when :x2 d/safe+ dx)
          (d/update-when :y2 d/safe+ dy))
      rect)))

(defn- translate-point
  [point dx dy]
  (if (gpt/point? point)
    (gpt/pos->Point (d/safe+ (dm/get-prop point :x) dx)
                    (d/safe+ (dm/get-prop point :y) dy))
    (if (map? point)
      (-> point
          (d/update-when :x d/safe+ dx)
          (d/update-when :y d/safe+ dy))
      point)))

(defn- translate-points
  [points dx dy]
  (if (sequential? points)
    (mapv #(translate-point % dx dy) points)
    points))

(defn- translate-position-data
  [position-data dx dy]
  (if (sequential? position-data)
    (mapv (fn [entry]
            (-> entry
                (d/update-when :x d/safe+ dx)
                (d/update-when :y d/safe+ dy)))
          position-data)
    position-data))

(defn- path-like?
  [shape]
  (let [type (dm/get-prop shape :type)]
    (or (= :path type) (= :bool type))))

(defn translate-attr
  "Translates the value of a single geometry attr of `shape`."
  [shape attr value dx dy]
  (case attr
    (:x :y)         (d/safe+ value (if (= attr :x) dx dy))
    :selrect        (translate-rect value dx dy)
    :points         (translate-points value dx dy)
    :position-data  (translate-position-data value dx dy)
    :content        (if (and (path-like? shape) (some? value))
                      (path/move-content value (gpt/point dx dy))
                      value)
    value))

(defn translate-shape
  "Moves the geometry attrs of `shape` by (dx, dy). Unlike `gsh/move`, it
  keeps degenerate rects as they are and never touches other attrs."
  [shape dx dy]
  (if (or (nil? shape) (and (== 0 dx) (== 0 dy)))
    shape
    ;; Shapes may be wasm proxies that record every assoc; a translated
    ;; copy is not a change of the stored shape.
    (binding [cts/*shape-changes* nil]
      (cond-> shape
        (contains? shape :x)             (assoc :x (d/safe+ (get shape :x) dx))
        (contains? shape :y)             (assoc :y (d/safe+ (get shape :y) dy))
        (contains? shape :selrect)       (assoc :selrect (translate-rect (get shape :selrect) dx dy))
        (contains? shape :points)        (assoc :points (translate-points (get shape :points) dx dy))
        (some? (get shape :position-data))
        (assoc :position-data (translate-position-data (get shape :position-data) dx dy))
        (and (path-like? shape) (some? (get shape :content)))
        (assoc :content (path/move-content (get shape :content) (gpt/point dx dy)))))))

(defn translate-by-offset
  "Moves `shape` by `offset`."
  [shape offset]
  (translate-shape shape (dm/get-prop offset :x) (dm/get-prop offset :y)))

(defn untranslate-by-offset
  "Moves `shape` by minus `offset`."
  [shape offset]
  (translate-shape shape (- (dm/get-prop offset :x)) (- (dm/get-prop offset :y))))

(defn shape-origin
  "The point a board's offset is measured from: the origin of its selrect."
  [shape]
  (let [selrect (get shape :selrect)
        x       (or (get selrect :x) (get shape :x))
        y       (or (get selrect :y) (get shape :y))]
    (gpt/point (d/check-num x 0) (d/check-num y 0))))

(defn- board?
  [shape]
  (and (some? shape) (= :frame (dm/get-prop shape :type))))

(def ^:private max-depth 256)

(defn stored-frame-offset
  "Absolute origin of board `frame-id` given stored (relative) `objects`.
  A missing board, or a `frame-id` that is not a board, gives offset 0."
  [objects frame-id]
  (loop [frame-id frame-id
         x        0.0
         y        0.0
         depth    0]
    (if (or (nil? frame-id) (= frame-id uuid/zero) (> depth max-depth))
      (gpt/point x y)
      (let [frame (get objects frame-id)]
        (if (board? frame)
          (let [origin (shape-origin frame)
                parent (get frame :frame-id)]
            (recur (when-not (= parent frame-id) parent)
                   (double (+ x (dm/get-prop origin :x)))
                   (double (+ y (dm/get-prop origin :y)))
                   (inc depth)))
          (gpt/point x y))))))

(defn absolute-frame-offset
  "Absolute origin of board `frame-id` given absolute `objects`."
  [objects frame-id]
  (if (or (nil? frame-id) (= frame-id uuid/zero))
    zero-offset
    (let [frame (get objects frame-id)]
      (if (board? frame)
        (shape-origin frame)
        zero-offset))))

;; --- Absolute view over stored objects

(declare absolute-objects?)
(declare ^:private view-frame-offset)
(declare ^:private view-shape)

#?(:cljs
   (def ^:private shape-cache
     "Stored shape => #js [dx dy absolute-shape]. Keeps translated shapes
     identical while neither the stored shape nor its board offset
     change, so memoized UI and `identical?` checks keep working."
     (js/WeakMap.)))

#?(:cljs
   (def ^:private view-cache
     "Stored objects => view"
     (js/WeakMap.)))

#?(:cljs
   (defn- absolute-shape
     [shape offset]
     (if (zero-offset? offset)
       shape
       (let [dx    (dm/get-prop offset :x)
             dy    (dm/get-prop offset :y)
             entry (.get ^js shape-cache shape)]
         (if (and (some? entry)
                  (== dx (aget entry 0))
                  (== dy (aget entry 1)))
           (aget entry 2)
           (let [result (translate-shape shape dx dy)]
             (.set ^js shape-cache shape #js [dx dy result])
             result)))))

   :clj
   (defn- absolute-shape
     [shape offset]
     (translate-by-offset shape offset)))

#?(:cljs
   (deftype AbsoluteObjectsEntry [key view]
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

(defn- shares-frames?
  "True when replacing `old` with `new` cannot change any board offset."
  [old new]
  (and (not (board? old))
       (not (board? new))))

#?(:cljs
   (deftype AbsoluteObjects [stored overrides extra
                             ^:mutable offsets
                             ^:mutable derived-meta
                             explicit-meta]
     ;; `stored`: the stored objects (any map).
     ;; `overrides`: id => absolute shape, for shapes assoc'd on the view.
     ;; `extra`: how many override keys are not in `stored`.
     ;; `offsets`: js/Map frame-id => absolute origin, filled lazily.
     ;; `explicit-meta`: metadata set with `with-meta`, or ::none.

     Object
     (toString [this]
       (pr-str* this))
     (equiv [this other]
       (c/-equiv this other))

     c/IWithMeta
     (-with-meta [_ new-meta]
       (AbsoluteObjects. stored overrides extra offsets nil new-meta))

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
         (seq (concat (map #(AbsoluteObjectsEntry. % this) (keys stored))
                      (map #(AbsoluteObjectsEntry. % this) extra-keys)))))

     c/ICounted
     (-count [_]
       (+ (count stored) extra))

     c/ILookup
     (-lookup [this k]
       (if (and (some? overrides) (c/-contains-key? overrides k))
         (c/-lookup overrides k)
         (when-let [shape (get stored k)]
           (absolute-shape shape (view-frame-offset this (get shape :frame-id) 0)))))

     (-lookup [this k not-found]
       (if (c/-contains-key? this k)
         (c/-lookup this k)
         not-found))

     c/IAssociative
     (-assoc [this k v]
       (let [old (c/-lookup this k)]
         (if (identical? old v)
           this
           (AbsoluteObjects. stored
                             (assoc overrides k v)
                             (if (or (contains? stored k) (contains? overrides k)) extra (inc extra))
                             (if (shares-frames? old v) offsets (js/Map.))
                             nil
                             explicit-meta))))

     (-contains-key? [_ k]
       (or (contains? stored k)
           (contains? overrides k)))

     c/IFind
     (-find [this k]
       (when (c/-contains-key? this k)
         (AbsoluteObjectsEntry. k this)))

     c/IMap
     (-dissoc [this k]
       (if (c/-contains-key? this k)
         (let [old (c/-lookup this k)]
           (AbsoluteObjects. (dissoc stored k)
                             (dissoc overrides k)
                             (if (and (contains? overrides k) (not (contains? stored k))) (dec extra) extra)
                             (if (board? old) (js/Map.) offsets)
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
                                   (step acc k (absolute-shape shape (view-frame-offset this (get shape :frame-id) 0)))))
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
        "#penpot/absolute-objects {" ", " "}"
        opts
        (seq this))))

   :clj
   (deftype AbsoluteObjects [stored overrides extra
                             ^ConcurrentHashMap offsets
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
               (let [result (absolute-shape shape (view-frame-offset this (get shape :frame-id) 0))]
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
           (AbsoluteObjects. stored
                             (assoc overrides k v)
                             (if (or (contains? stored k) (contains? overrides k)) extra (inc extra))
                             (if (shares-frames? old v) offsets (ConcurrentHashMap.))
                             (ConcurrentHashMap.)
                             explicit-meta))))

     (assocEx [_ _ _]
       (throw (UnsupportedOperationException. "method not implemented")))

     (without [this k]
       (if (.containsKey this k)
         (AbsoluteObjects. (dissoc stored k)
                           (dissoc overrides k)
                           (if (and (contains? overrides k) (not (contains? stored k))) (dec extra) extra)
                           (if (board? (.valAt this k)) (ConcurrentHashMap.) offsets)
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
       (AbsoluteObjects. stored overrides extra offsets shapes new-meta))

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

#?(:cljs (es6-iterable AbsoluteObjects))

#?(:clj
   (defmethod print-method AbsoluteObjects
     [o ^java.io.Writer w]
     (.write w "#penpot/absolute-objects ")
     (print-method (into {} o) w)))

(defn- view-frame-offset
  "Absolute origin of board `frame-id` as seen through `view`."
  [view frame-id depth]
  (if (or (nil? frame-id) (= frame-id uuid/zero) (> depth max-depth))
    zero-offset
    (let [^AbsoluteObjects view view
          offsets (.-offsets view)
          cached  #?(:cljs (.get ^js offsets frame-id)
                     :clj (.get ^ConcurrentHashMap offsets frame-id))]
      (if (some? cached)
        cached
        (let [overrides (.-overrides view)
              result
              (if (contains? overrides frame-id)
                (let [frame (get overrides frame-id)]
                  (if (board? frame)
                    (shape-origin frame)
                    zero-offset))
                (let [frame (get (.-stored view) frame-id)]
                  (if (board? frame)
                    (let [parent (get frame :frame-id)]
                      (gpt/add (shape-origin frame)
                               (if (= parent frame-id)
                                 zero-offset
                                 (view-frame-offset view parent (inc depth)))))
                    zero-offset)))]
          #?(:cljs (.set ^js offsets frame-id result)
             :clj (.put ^ConcurrentHashMap offsets frame-id result))
          result)))))

(defn absolute-objects?
  [o]
  (instance? AbsoluteObjects o))

(defn absolute-objects
  "A lazy map over stored `objects` that returns shapes with absolute
  geometry. The same stored map always gives the same view (CLJS)."
  [objects]
  (cond
    (nil? objects) nil
    (absolute-objects? objects) objects
    :else
    #?(:cljs
       (or (.get ^js view-cache objects)
           (let [view (AbsoluteObjects. objects {} 0 (js/Map.) nil ::none)]
             (.set ^js view-cache objects view)
             view))
       :clj
       (AbsoluteObjects. objects {} 0 (ConcurrentHashMap.) (ConcurrentHashMap.) ::none))))

(defn frame-offset
  "Absolute origin of board `frame-id` in `objects`. Works with views
  and with plain absolute objects."
  [objects frame-id]
  (if (absolute-objects? objects)
    (view-frame-offset objects frame-id 0)
    (absolute-frame-offset objects frame-id)))

(defn to-stored
  "Converts an absolute `shape` to the stored space of its board, as seen
  through the absolute `objects`."
  ([objects shape]
   (to-stored objects shape (get shape :frame-id)))
  ([objects shape frame-id]
   (untranslate-by-offset shape (frame-offset objects frame-id))))

(defn to-stored-shapes
  "Converts absolute `shapes` about to be added to `objects` to the stored
  space. A shape's board may be one of `shapes`. Plain objects are
  absolute, so `shapes` stay."
  [objects shapes]
  (if (absolute-objects? objects)
    (let [new-boards (into {}
                           (comp (filter board?)
                                 (map (juxt :id shape-origin)))
                           shapes)
          offset-of  (fn [frame-id]
                       (or (get new-boards frame-id)
                           (frame-offset objects frame-id)))]
      (mapv #(untranslate-by-offset % (offset-of (get % :frame-id))) shapes))
    shapes))

(defn to-stored-attr
  "The stored value of an absolute `value` of `attr` for `shape`, as seen
  through `objects`. Plain objects are absolute, so `value` stays."
  [objects shape attr value]
  (if (and (some? value) (absolute-objects? objects))
    (let [offset (frame-offset objects (get shape :frame-id))]
      (translate-attr shape attr value
                      (- (dm/get-prop offset :x))
                      (- (dm/get-prop offset :y))))
    value))

(defn stored-objects
  "The stored objects behind `objects`. Shapes assoc'd on a view are
  absolute; they are converted with the offsets the view gives."
  [objects]
  (if (absolute-objects? objects)
    (let [^AbsoluteObjects view objects
          stored    (.-stored view)
          overrides (.-overrides view)]
      (if (empty? overrides)
        stored
        (reduce-kv (fn [result id shape]
                     (assoc result id (to-stored view shape)))
                   stored
                   overrides)))
    objects))

;; A view crosses to the worker or the clipboard as a plain map of
;; absolute shapes.
(t/add-handlers!
 {:id "map"
  :class AbsoluteObjects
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

(defn absolute-container
  "A page or component whose `:objects` read as absolute."
  [container]
  (if (and (some? container) (some? (get container :objects)))
    (memoize-by-identity #?(:cljs container-cache :clj nil) container
                         #(update % :objects absolute-objects))
    container))

(defn stored-container
  [container]
  (if (absolute-objects? (get container :objects))
    (update container :objects stored-objects)
    container))

(defn absolute-data
  "File data whose pages and components read as absolute. Returns `data`
  as is for files without board-relative geometry."
  [data]
  (if (and (some? data) (relative-data? data) (not (::stored (meta data))))
    (memoize-by-identity
     #?(:cljs data-cache :clj nil) data
     (fn [data]
       (-> data
           (d/update-when :pages-index
                          (fn [pages]
                            (memoize-by-identity #?(:cljs data-cache :clj nil) pages
                                                 #(d/update-vals % absolute-container))))
           (d/update-when :components
                          (fn [components]
                            (memoize-by-identity #?(:cljs data-cache :clj nil) components
                                                 #(d/update-vals % absolute-container))))
           (vary-meta assoc ::stored data))))
    data))

(defn stored-data
  "The stored file data behind `data`."
  [data]
  (or (::stored (meta data)) data))

(defn absolute-file
  "A file whose data reads as absolute."
  [file]
  (let [data (get file :data)]
    (if (and (some? data) (relative-data? data))
      (memoize-by-identity #?(:cljs data-cache :clj nil) file
                           #(assoc % :data (absolute-data data)))
      file)))

(defn absolute-files
  "A map of files whose data reads as absolute."
  [files]
  (if (some (fn [[_ file]] (relative-data? (get file :data))) files)
    (memoize-by-identity #?(:cljs data-cache :clj nil) files
                         #(d/update-vals % absolute-file))
    files))

;; --- Conversion between formats

(defn- convert-objects
  [objects f]
  (d/update-vals objects f))

(defn relativize-objects
  "Converts absolute `objects` to the stored, board-relative space."
  [objects]
  (convert-objects objects
                   (fn [shape]
                     (let [offset (absolute-frame-offset objects (get shape :frame-id))]
                       (untranslate-by-offset shape offset)))))

(defn absolutize-objects
  "Converts stored, board-relative `objects` to absolute ones."
  [objects]
  (let [view (absolute-objects objects)]
    (convert-objects objects (fn [shape] (get view (get shape :id))))))

(defn- update-containers
  [data f]
  (-> data
      (d/update-when :pages-index d/update-vals #(d/update-when % :objects f))
      (d/update-when :components d/update-vals #(d/update-when % :objects f))))

(defn relativize-data
  "Converts absolute file data to board-relative file data."
  [data]
  (if (relative-data? data)
    data
    (-> data
        (update-containers relativize-objects)
        (mark-relative))))

(defn absolutize-data
  "Converts board-relative file data back to absolute file data."
  [data]
  (if (relative-data? data)
    (-> data
        (update-containers absolutize-objects)
        (update :options dissoc :relative-geometry))
    data))

(defn absolutize-file
  "Converts a file to absolute geometry and drops the file feature, for
  readers that may not know the board-relative form, such as exports."
  [file]
  (-> file
      (update :data absolutize-data)
      (sync-file-feature)))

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

(defn- close-content?
  [a b scale]
  (cond
    (identical? a b) true
    (and (path.impl/path-data? a) (path.impl/path-data? b))
    (let [size (count a)]
      (and (= size (count b))
           (let [seg (fn [type c1x c1y c2x c2y x y] [type c1x c1y c2x c2y x y])]
             (loop [i 0]
               (if (< i size)
                 (let [sa (path.impl/-lookup a i seg)
                       sb (path.impl/-lookup b i seg)]
                   (if (and (= (nth sa 0) (nth sb 0))
                            (every? true? (map #(close-num* float32-precision %1 %2 scale)
                                               (rest sa) (rest sb))))
                     (recur (inc i))
                     false))
                 true)))))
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
  "Compares two stored values of a geometry `attr`, allowing for the float
  error of moving a value between spaces. `scale` is the largest offset
  magnitude involved in the conversion."
  [attr a b scale]
  (cond
    (identical? a b) true
    (or (nil? a) (nil? b)) (= a b)
    :else
    (case attr
      (:x :y)        (close-num? a b scale)
      :selrect       (close-rect? a b scale)
      :points        (and (= (count a) (count b))
                          (every? true? (map #(close-point? %1 %2 scale) a b)))
      :position-data (close-position-data? a b scale)
      :content       (close-content? a b scale)
      (= a b))))

(defn offset-scale
  "Magnitude used to size the tolerance of `geometry-close?`."
  [& offsets]
  (reduce (fn [acc offset]
            (max acc
                 (mth/abs (d/check-num (get offset :x) 0))
                 (mth/abs (d/check-num (get offset :y) 0))))
          0
          offsets))
