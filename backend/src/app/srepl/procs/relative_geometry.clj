;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS SUBSIDIARY SL

(ns app.srepl.procs.relative-geometry
  "Converts files between absolute and board-relative shape geometry
  (`fdata/relative-geometry`, see `app.common.files.board-relative`).

  Turn the `feature-relative-geometry` flag on for the backend and the
  frontend together: with the backend flag on, clients must declare the
  feature to open any file. Run `disable` on converted files before
  turning the backend flag off."
  (:require
   [app.binfile.common :as bfc]
   [app.common.files.board-relative :as cbr]
   [app.common.logging :as l]
   [app.srepl.helpers :as h]))

(def ^:private sql:get-relative-files
  "SELECT id FROM file WHERE features @> '{fdata/relative-geometry}'")

(defn- new-vern
  "A new version number makes editors that still hold the old geometry
  fail their next save with `:vern-conflict` and reload the file."
  [file]
  (assoc file :vern (rand-int Integer/MAX_VALUE)))

(defn enable
  "Converts a file to board-relative geometry. With `::h/profile-id` in
  the options, takes a snapshot first on behalf of that profile."
  [cfg {:keys [id]} & {:as options}]
  (l/inf :hint "enabling relative geometry" :file-id (str id))
  (let [update-file
        (fn [file & _opts]
          (-> file
              (update :data cbr/relativize-data)
              (update :features (fnil conj #{}) cbr/feature)
              (new-vern)))

        options
        (cond-> (assoc options ::bfc/reset-migrations? false)
          ;; A snapshot needs the profile that owns it
          (some? (::h/profile-id options))
          (assoc ::h/snapshot-label "before relative geometry"))]

    (h/process-file! cfg id update-file options)))

(defn disable
  "Converts a file back to absolute geometry, so older Penpot versions
  can open it."
  {:query sql:get-relative-files}
  [cfg {:keys [id]} & {:as options}]
  (l/inf :hint "disabling relative geometry" :file-id (str id))
  (let [update-file
        (fn [file & _opts]
          (-> file
              (cbr/absolutize-file)
              (new-vern)))]
    (h/process-file! cfg id update-file options)))
