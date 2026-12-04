;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS SUBSIDIARY SL

(ns app.common.geom.snap
  (:require
   [app.common.data :as d]
   [app.common.data.macros :as dm]
   [app.common.files.helpers :as cfh]
   [app.common.geom.point :as gpt]
   [app.common.geom.rect :as grc]
   [app.common.geom.shapes :as gsh]
   [app.common.math :as mth]
   [app.common.types.shape-tree :as ctst]))

(defn rect->snap-points
  [rect]
  (when (some? rect)
    (let [x (dm/get-prop rect :x)
          y (dm/get-prop rect :y)
          w (dm/get-prop rect :width)
          h (dm/get-prop rect :height)]
      #{(gpt/point x y)
        (gpt/point (+ x w) y)
        (gpt/point (+ x w) (+ y h))
        (gpt/point x (+ y h))
        (grc/rect->center rect)})))

(defn- frame-rect->snap-points
  "The snap points of a board whose points have `rect` as bounds."
  [rect]
  (let [x      (dm/get-prop rect :x)
        y      (dm/get-prop rect :y)
        w      (dm/get-prop rect :width)
        h      (dm/get-prop rect :height)]
    (into (rect->snap-points rect)
          #{(gpt/point (+ x (/ w 2)) y)
            (gpt/point (+ x w) (+ y (/ h 2)))
            (gpt/point (+ x (/ w 2)) (+ y h))
            (gpt/point x (+ y (/ h 2)))})))

(defn- move-point
  [point dx dy]
  (gpt/point (+ (dm/get-prop point :x) dx)
             (+ (dm/get-prop point :y) dy)))

(defn- moved-points->rect
  "`grc/points->rect` of `points` moved by (`dx`, `dy`), as `move-point`
  moves them, without making the moved points."
  [points dx dy]
  (when-let [points (seq points)]
    (loop [minx ##Inf
           miny ##Inf
           maxx ##-Inf
           maxy ##-Inf
           pts  points]
      (if pts
        (let [pt (first pts)
              x  (+ (dm/get-prop pt :x) dx)
              y  (+ (dm/get-prop pt :y) dy)]
          (recur (double (mth/min minx x))
                 (double (mth/min miny y))
                 (double (mth/max maxx x))
                 (double (mth/max maxy y))
                 (next pts)))
        (when (d/num? minx miny maxx maxy)
          (grc/make-rect minx miny (- maxx minx) (- maxy miny)))))))

(defn shape->snap-points
  "The points other shapes snap to on `shape`. With (`dx`, `dy`), the
  points of `shape` moved by that offset, which equal the points of the
  moved shape without moving the rest of it."
  ([shape]
   (if ^boolean (cfh/frame-shape? shape)
     (frame-rect->snap-points (grc/points->rect (dm/get-prop shape :points)))
     (->> (dm/get-prop shape :points)
          (into #{(gsh/shape->center shape)}))))

  ([shape dx dy]
   (let [points (dm/get-prop shape :points)]
     (if ^boolean (cfh/frame-shape? shape)
       (frame-rect->snap-points (moved-points->rect points dx dy))
       (let [selrect (dm/get-prop shape :selrect)
             x       (dm/get-prop selrect :x)
             y       (dm/get-prop selrect :y)
             w       (dm/get-prop selrect :width)
             h       (dm/get-prop selrect :height)
             ;; As `grc/rect->center` of the moved selrect computes it
             center  (when (d/num? x y w h)
                       (gpt/point (+ (+ x dx) (/ w 2.0))
                                  (+ (+ y dy) (/ h 2.0))))]
         (persistent!
          (reduce (fn [result point]
                    (conj! result (move-point point dx dy)))
                  (transient #{center})
                  points)))))))

(defn guide->snap-points
  [guide frame]
  (cond
    (and (some? frame)
         (not ^boolean (ctst/rotated-frame? frame))
         (not ^boolean (cfh/is-direct-child-of-root? frame)))
    #{}

    (= :x (:axis guide))
    #{(gpt/point (:position guide) 0)}

    :else
    #{(gpt/point 0 (:position guide))}))
