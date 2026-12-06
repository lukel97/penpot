;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS SUBSIDIARY SL

(ns app.common.files.page-shadow
  "A page-space shadow of board-space objects, for the check that both
  forms of a page stay equal after every change (the frontend debug
  option `:board-space-check`).

  The shadow is a plain map of page-space shapes kept next to the
  board-space objects of a page. `replay-changes` applies the changes
  of a commit to it as a page-space file applies them:

  - The changes that an edit of a builder wrote carry its page replay
    (see `pcb/*record-page-replay*`), which makes the edit again with a
    builder working in page space over the shadow: the caller's edit
    runs on the shadow's own shapes and writes page-space values. An
    edit that wrote nothing in board space still runs its replay.
  - The undo changes of such an edit carry its replay too: undoing it
    applies the page-space undo changes its replay wrote, which the
    shadow keeps (in its metadata) for the replays run on it. Redo
    reuses the redo changes, so it runs the replay again.
  - Any other change is applied as it is, when it means the same in
    both spaces: it writes no geometry, or writes it for a shape on
    the page root that holds no board contents. `:mov-objects` keeps
    page positions in both, since only board-space data rebases.

  The shadow never comes from the board-space result, so a wrong
  conversion to board space, a wrong rebase of moved shapes or a wrong
  page view shows up in `diff-objects` as a mismatch.

  Both forms keep the `:position-data` of a text, the layout of its
  lines, until the text is laid out again, but each one carries it
  along a change differently: a page-space file leaves it as it is when
  the text turns or changes size, and the page view moves it with the
  text. The shadow tracks those texts (in its metadata) and the
  comparison skips their `:position-data` until a change writes it."
  (:require
   [app.common.data.macros :as dm]
   [app.common.files.board-space :as cfbs]
   [app.common.files.changes-builder :as pcb]
   [app.common.files.helpers :as cfh]
   [app.common.files.page-view :as cfpv]
   [app.common.geom.matrix :as gmt]
   [app.common.math :as mth]
   [app.common.types.path.impl :as path.impl]
   [app.common.uuid :as uuid]))

#?(:clj (set! *warn-on-reflection* true))

(defn make-shadow
  "A page-space copy of the board-space `objects`."
  [objects]
  (with-meta (cfbs/objects->page-space objects) nil))

(defn- get-stale-texts
  "Ids of the texts whose `:position-data` the page-space file of
  `shadow` left as it was when they turned or changed size."
  [shadow]
  (get (meta shadow) ::stale-texts #{}))

(defn- mark-stale-texts
  "`after`, the shadow `before` went to, with the stale texts of
  `before` updated: a text whose box changed and whose position-data
  did not is stale, and one whose position-data changed is not."
  [before after]
  (let [stale (reduce-kv (fn [stale id shape]
                           (let [old (get before id)]
                             (cond
                               (or (identical? old shape)
                                   (not (cfh/text-shape? shape)))
                               stale

                               (not= (:position-data old) (:position-data shape))
                               (disj stale id)

                               (not= (:points old) (:points shape))
                               (conj stale id)

                               :else
                               stale)))
                         (get-stale-texts before)
                         after)]
    (vary-meta after assoc ::stale-texts stale)))

;; --- Replay

(defn- writes-geometry?
  [shape change]
  (some (fn [op]
          (case (:type op)
            :set    (pcb/geometry-attr? shape (:attr op))
            :assign (some #(pcb/geometry-attr? shape %) (keys (:value op)))
            false))
        (:operations change)))

(defn- root-frame?
  [frame-id]
  (or (nil? frame-id) (= frame-id uuid/zero)))

(defn- same-in-page-space?
  "True when `change`, which carries no page replay, gives the same page
  geometry applied to page-space `objects` as to board-space ones. A
  shape stored in a board, or a board whose contents follow it, has
  other geometry in each space."
  [objects change]
  (case (:type change)
    :add-obj
    (root-frame? (:frame-id change))

    :mod-obj
    (let [shape (get objects (:id change))]
      (or (not (writes-geometry? shape change))
          (and (some? shape)
               (root-frame? (:frame-id shape))
               (not (cfh/frame-shape? shape)))))

    true))

(defn- current-page-change?
  [page-id change]
  (and (= page-id (:page-id change))
       (nil? (:component-id change))))

(defn- make-builder
  "A builder working in page space over the plain `objects`."
  [objects]
  (-> (pcb/empty-changes nil uuid/zero)
      (pcb/with-objects objects)))

(defn- apply-change
  [objects change]
  (-> (make-builder objects)
      (update :redo-changes conj change)
      (pcb/apply-changes-local)
      (pcb/lookup-stored-objects)))

(defn- apply-changes
  "Applies the page-space `changes` to `objects`, in order."
  [objects changes]
  (-> (make-builder objects)
      (assoc :redo-changes (vec changes))
      (pcb/apply-changes-local)
      (pcb/lookup-stored-objects)))

(def ^:private max-page-undos
  "Page undos a shadow keeps; past it, it keeps those of its last
  commit only. The undo history holds 50 entries."
  1000)

(defn- get-page-undos
  "The page-space undo changes of the replays run on `shadow`, by
  replay."
  [shadow]
  (get (meta shadow) ::page-undos {}))

(defn- run-replay
  "Runs `replay` on the objects of `state`, a triple of the objects, the
  replays already run and the page-space undo changes of each replay
  run, unless it ran already: the changes of one edit share their
  replay."
  [[objects done undos :as state] replay]
  (if (contains? done replay)
    state
    (let [builder (replay (make-builder objects))]
      [(pcb/lookup-stored-objects builder)
       (conj done replay)
       (assoc undos replay (vec (:undo-changes builder)))])))

(defn- run-page-undo
  "Undoes on the objects of `state` (see `run-replay`) what `replay` did
  there, unless it was undone already: the undo changes of one edit
  share their replay. Nil when the replay did not run on this shadow,
  which then can not follow the undo."
  [[objects done undos :as state] replay]
  (cond
    (contains? done replay)
    state

    (contains? undos replay)
    [(apply-changes objects (get undos replay)) (conj done replay) undos]

    :else
    nil))

(defn- with-page-undos
  "`shadow` keeping the page undos of `state` (see `run-replay`)."
  [shadow [_ done undos]]
  (vary-meta shadow assoc ::page-undos
             (if (> (count undos) max-page-undos)
               (select-keys undos done)
               undos)))

(defn replay-changes
  "Applies `changes` to `shadow`, the page-space copy of page `page-id`,
  as a page-space file applies them (see the namespace docstring).
  `replays-before` are the page replays of the edits that wrote nothing
  before the first change (see `pcb/get-page-replays-before`). Changes
  and replays of other pages and changes to components are left out.
  Returns the new shadow, or nil when a change carries no page replay
  and writes geometry that differs between the spaces: the shadow can
  not follow it."
  ([shadow page-id changes]
   (replay-changes shadow page-id nil changes))
  ([shadow page-id replays-before changes]
   (loop [state   (transduce (comp (filter #(= page-id (:page-id %)))
                                   (map :replay))
                             (completing run-replay)
                             [shadow #{} (get-page-undos shadow)]
                             replays-before)
          changes (seq changes)]
     (if-let [change (first changes)]
       (if (current-page-change? page-id change)
         (let [replay (pcb/get-page-replay change)
               undo   (pcb/get-page-undo change)
               state  (cond
                        (some? replay)
                        (run-replay state replay)

                        (some? undo)
                        (run-page-undo state undo)

                        (same-in-page-space? (first state) change)
                        (update state 0 apply-change change)

                        :else
                        nil)]
           (when (some? state)
             (recur (reduce run-replay state (pcb/get-page-replays-after change))
                    (rest changes))))
         (recur state (rest changes)))
       (-> (mark-stale-texts shadow (first state))
           (with-page-undos state))))))

;; --- Comparison

(def ^:private tolerance
  "Page coordinates closer than this are equal: far above the float
  error of moving a value between spaces, far below a visible
  difference."
  1e-3)

(def ^:private relative-tolerance
  "Path coordinates are float32 and round once in each space: one ulp is
  about 1.2e-7 of the value."
  5e-7)

(defn- close-num?
  [a b]
  (if (and (number? a) (number? b))
    (<= (mth/abs (- a b))
        (max tolerance (* relative-tolerance (max (mth/abs a) (mth/abs b)))))
    (= a b)))

(defn- close-rect?
  [a b]
  (if (or (nil? a) (nil? b))
    (= a b)
    (and (close-num? (:x a) (:x b))
         (close-num? (:y a) (:y b))
         (close-num? (:width a) (:width b))
         (close-num? (:height a) (:height b)))))

(defn- close-points?
  [a b]
  (and (= (count a) (count b))
       (every? true? (map (fn [pa pb]
                            (and (close-num? (:x pa) (:x pb))
                                 (close-num? (:y pa) (:y pb))))
                          a b))))

(defn- close-matrix?
  "A missing matrix is the identity."
  [a b]
  (let [a (or a gmt/base)
        b (or b gmt/base)]
    (and (<= (mth/abs (- (dm/get-prop a :a) (dm/get-prop b :a))) 1e-6)
         (<= (mth/abs (- (dm/get-prop a :b) (dm/get-prop b :b))) 1e-6)
         (<= (mth/abs (- (dm/get-prop a :c) (dm/get-prop b :c))) 1e-6)
         (<= (mth/abs (- (dm/get-prop a :d) (dm/get-prop b :d))) 1e-6)
         (close-num? (dm/get-prop a :e) (dm/get-prop b :e))
         (close-num? (dm/get-prop a :f) (dm/get-prop b :f)))))

(defn- close-angle?
  "A missing angle is zero."
  [a b]
  (let [diff (mth/abs (- (mod (or a 0) 360) (mod (or b 0) 360)))]
    (or (<= diff tolerance) (<= (- 360 diff) tolerance))))

(defn- close-content?
  [a b]
  (if (and (path.impl/path-data? a) (path.impl/path-data? b))
    (let [size    (count a)
          segment (fn [type c1x c1y c2x c2y x y] [type c1x c1y c2x c2y x y])]
      (and (= size (count b))
           (loop [index 0]
             (if (< index size)
               (let [sa (path.impl/-lookup a index segment)
                     sb (path.impl/-lookup b index segment)]
                 (if (and (= (nth sa 0) (nth sb 0))
                          (every? true? (map close-num? (rest sa) (rest sb))))
                   (recur (inc index))
                   false))
               true))))
    (= a b)))

(defn- close-position-data?
  [a b]
  (and (= (count a) (count b))
       (every? true? (map (fn [ea eb]
                            (and (close-num? (:x ea) (:x eb))
                                 (close-num? (:y ea) (:y eb))
                                 (= (dissoc ea :x :y) (dissoc eb :x :y))))
                          a b))))

(defn- same-orientation?
  "True when the labels of shapes `a` and `b` (`:rotation`, `:flip-x`
  and `:flip-y`) turn a shape the same way: the same flips and
  rotation, or both flips toggled and the rotation turned by 180
  degrees, since flipping both axes is a half turn. Each form splits a
  flip into rotation and flips its own way."
  [a b]
  (let [flip-x? (= (true? (:flip-x a)) (true? (:flip-x b)))
        flip-y? (= (true? (:flip-y a)) (true? (:flip-y b)))]
    (cond
      (and flip-x? flip-y?)
      (close-angle? (:rotation a) (:rotation b))

      (or flip-x? flip-y?)
      false

      :else
      (close-angle? (:rotation a) (+ 180 (or (:rotation b) 0))))))

(def ^:private label-attrs
  #{:rotation :flip-x :flip-y})

(def ^:private compared-attrs
  "The tree and the geometry: what the two forms store differently, or
  could break when the geometry moves between spaces. The labels are
  compared together, by `same-orientation?`."
  (into [:parent-id :frame-id :shapes :touched]
        (remove label-attrs)
        pcb/geometry-attrs))

(defn- same-value?
  [shape attr a b]
  (or (identical? a b)
      (case attr
        (:x :y :width :height)          (close-num? a b)
        (:selrect :svg-viewbox)         (close-rect? a b)
        :points                         (close-points? a b)
        (:transform :transform-inverse) (close-matrix? a b)
        :rotation                       (close-angle? a b)
        (:flip-x :flip-y)               (= (true? a) (true? b))
        :content                        (if (pcb/geometry-attr? shape :content) (close-content? a b) (= a b))
        :position-data                  (close-position-data? a b)
        (= a b))))

(defn- diff-attrs
  [result id expected actual attrs]
  (reduce (fn [result attr]
            (let [a (get expected attr)
                  b (get actual attr)]
              (if (same-value? expected attr a b)
                result
                (conj result {:id id :attr attr :expected a :actual b}))))
          result
          attrs))

(defn- diff-shape
  "Adds to `result` the mismatches of shape `id`. `stale?` tells that
  its `:position-data` is stale in the shadow."
  [result id expected actual stale?]
  (cond-> (diff-attrs result id expected actual
                      (cond->> compared-attrs
                        stale? (remove #{:position-data})))
    (not (same-orientation? expected actual))
    (diff-attrs id expected actual [:rotation :flip-x :flip-y])))

(defn diff-objects
  "Compares the page-space `shadow` with the page view of the
  board-space `objects`, attr by attr, within a float tolerance.
  Returns the mismatches, each `{:id :attr :expected :actual}` with the
  shadow's value expected; a shape on one side only gives `:attr
  :shape`."
  [shadow objects]
  (let [view   (cfpv/page-objects objects)
        stale  (get-stale-texts shadow)
        result (reduce-kv (fn [result id expected]
                            (let [actual (get view id)]
                              (cond
                                (nil? actual)
                                (conj result {:id id :attr :shape :expected :present :actual :missing})

                                (identical? expected actual)
                                result

                                :else
                                (diff-shape result id expected actual (contains? stale id)))))
                          []
                          shadow)]
    (reduce (fn [result id]
              (if (contains? shadow id)
                result
                (conj result {:id id :attr :shape :expected :missing :actual :present})))
            result
            (keys objects))))
