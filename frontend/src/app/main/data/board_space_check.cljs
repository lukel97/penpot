;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS SUBSIDIARY SL

(ns app.main.data.board-space-check
  "Debug check that a file stored in board space stays equal to its
  page-space form after every commit (debug option `:board-space-check`,
  which sets `pcb/*record-page-replay*`).

  The state keeps, under `:board-space-check`, a page-space shadow of
  the current page next to the board-space objects (see
  `app.common.files.page-shadow`). Each local commit is replayed on the
  shadow with page-space semantics, and the shadow is compared with the
  page view of the new objects: every mismatch is logged and counted.

  Undo and redo are compared too: the shadow undoes an edit with the
  page-space undo changes its replay wrote, and redo runs the replay
  again. Changes from other clients, an undo of an edit replayed on an
  older shadow and changes that carry no page replay but write
  board-space geometry can not be replayed: the shadow is dropped, the
  commit counts as a resync and is not compared.
  The next commit builds the shadow again from the objects it starts
  from, and so does a commit on another page or after the objects
  changed outside commits, as a rebase changes them."
  (:require
   [app.common.data.macros :as dm]
   [app.common.files.board-space :as cfbs]
   [app.common.files.page-shadow :as cfps]
   [app.common.logging :as log]
   [potok.v2.core :as ptk]))

(def ^:private max-logged
  "Mismatches logged per commit. A broken board can move thousands of
  shapes; the count includes them all."
  50)

(defn- log-mismatches
  [file-id page-id mismatches]
  (doseq [{:keys [id attr expected actual]} (take max-logged mismatches)]
    (log/wrn :hint "board-space check mismatch"
             :file-id (str file-id)
             :page-id (str page-id)
             :id (str id)
             :attr attr
             :expected (pr-str expected)
             :actual (pr-str actual)))
  (when (> (count mismatches) max-logged)
    (log/wrn :hint "board-space check mismatches not logged"
             :count (- (count mismatches) max-logged))))

(defn- get-shadow
  "The shadow of `objects`, the page objects before a commit: the one
  kept when it still matches them, otherwise a new copy."
  [check objects]
  (if (and (some? (:shadow check))
           (identical? objects (:objects check)))
    (:shadow check)
    (cfps/make-shadow objects)))

(defn- update-check
  "Runs the board-space check on `commit`, which took the state from
  `previous` to `state`, with the `pending` local commits it undid and
  redid around remote changes. Returns `state` with the shadow and the
  counters updated."
  [state previous commit pending]
  (let [file-id (:current-file-id state)
        page-id (:current-page-id state)
        data    (dm/get-in state [:files file-id :data])
        objects (dm/get-in data [:pages-index page-id :objects])
        before  (dm/get-in previous [:files file-id :data :pages-index page-id :objects])
        check   (get state :board-space-check)]
    (cond
      (or (not= file-id (:file-id commit))
          (nil? objects)
          (nil? before)
          (not (cfbs/board-space-data? data)))
      state

      ;; The changes of other clients carry no page replays
      (or (not= :local (:source commit))
          (some? pending))
      (assoc state :board-space-check
             (-> check
                 (dissoc :shadow :objects)
                 (update :resyncs (fnil inc 0))))

      ;; The commit left the page alone
      (and (identical? before objects)
           (identical? before (:objects check)))
      state

      :else
      (let [shadow (cfps/replay-changes (get-shadow check before) page-id
                                        (:page-replays-before commit)
                                        (:redo-changes commit))]
        (assoc state :board-space-check
               (if (nil? shadow)
                 (-> check
                     (dissoc :shadow :objects)
                     (update :resyncs (fnil inc 0)))
                 (let [mismatches (cfps/diff-objects shadow objects)]
                   (when (seq mismatches)
                     (log-mismatches file-id page-id mismatches))
                   (-> check
                       (assoc :shadow shadow :objects objects)
                       (update :checks (fnil inc 0))
                       (update :mismatches (fnil + 0) (count mismatches))))))))))

(defn check-commit
  "Event that runs the board-space check once `commit` has been applied
  to `previous`, the state before it."
  [commit pending previous]
  (ptk/reify ::check-commit
    ptk/UpdateEvent
    (update [_ state]
      (update-check state previous commit pending))))

(defn get-counters
  "The counters of the check in `state`: commits compared, commits
  resynced instead, and mismatches found."
  [state]
  (let [check (get state :board-space-check)]
    {:checks     (get check :checks 0)
     :resyncs    (get check :resyncs 0)
     :mismatches (get check :mismatches 0)}))
