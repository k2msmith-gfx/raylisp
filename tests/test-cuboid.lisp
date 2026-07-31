;;;; tests/test-cuboid.lisp — unit tests for the unit-cuboid geometry.
;;;;
;;;; Ports ~/devel/ray/src/geometry/cuboid.rs's tests: face hits with the right
;;;; outward normal, misses, rays starting inside, the axis-parallel NaN-graze
;;;; trap, t-as-parameter scaling, occlusion windows, and local bounds.

(in-package #:raylisp/test)

(def-suite cuboid
  :description "ray-vs-unit-cuboid intersection (slab method)."
  :in raylisp)

(in-suite cuboid)

;; The cuboid slab test relies on 1/0 = inf and 0*inf = NaN, so its callers must
;; mask float traps.  In production RENDER does that once per frame; these direct
;; unit-test calls wrap themselves via these helpers.
(defun cuboid-hit (origin dir)
  "INTERSECT-LOCAL of +CUBOID+ against the ray (ORIGIN, DIR)."
  (sb-int:with-float-traps-masked (:invalid :divide-by-zero :overflow)
    (intersect-local +cuboid+ (ray origin dir))))

(defun cuboid-occluded (ray t-min t-max)
  "OCCLUDED-LOCAL of +CUBOID+ over (T-MIN, T-MAX), with float traps masked."
  (sb-int:with-float-traps-masked (:invalid :divide-by-zero :overflow)
    (occluded-local +cuboid+ ray t-min t-max)))

;;; --- face hits: t, point, and outward normal for each face ----------------

(test hits-plus-z-face-with-plus-z-normal
  "From +Z looking toward -Z: enters the +1 z-plane at t = 4, normal +Z."
  (let ((hit (cuboid-hit (vec3 0.0 0.0 5.0) (vec3 0.0 0.0 -1.0))))
    (is (~= 4.0 (local-hit-tt hit)))
    (is (vec~= (vec3 0.0 0.0 1.0) (local-hit-point hit)))
    (is (vec~= (vec3 0.0 0.0 1.0) (local-hit-normal hit)))))

(test hits-minus-z-face-with-minus-z-normal
  (let ((hit (cuboid-hit (vec3 0.0 0.0 -5.0) (vec3 0.0 0.0 1.0))))
    (is (~= 4.0 (local-hit-tt hit)))
    (is (vec~= (vec3 0.0 0.0 -1.0) (local-hit-point hit)))
    (is (vec~= (vec3 0.0 0.0 -1.0) (local-hit-normal hit)))))

(test hits-plus-x-face-with-plus-x-normal
  (let ((hit (cuboid-hit (vec3 5.0 0.0 0.0) (vec3 -1.0 0.0 0.0))))
    (is (~= 4.0 (local-hit-tt hit)))
    (is (vec~= (vec3 1.0 0.0 0.0) (local-hit-normal hit)))))

(test hits-plus-y-face-with-plus-y-normal
  (let ((hit (cuboid-hit (vec3 0.0 5.0 0.0) (vec3 0.0 -1.0 0.0))))
    (is (~= 4.0 (local-hit-tt hit)))
    (is (vec~= (vec3 0.0 1.0 0.0) (local-hit-normal hit)))))

;;; --- misses ---------------------------------------------------------------

(test ray-offset-to-the-side-misses
  (is (null (cuboid-hit (vec3 5.0 0.0 5.0) (vec3 0.0 0.0 -1.0)))))

(test ray-pointing-away-misses
  (is (null (cuboid-hit (vec3 0.0 0.0 5.0) (vec3 0.0 0.0 1.0)))))

;;; --- ray starting inside the box ------------------------------------------

(test ray-from-inside-hits-exit-face
  "From the center heading -Z: the first surface forward is the exit through
   the -1 z-face, whose outward normal is -Z."
  (let ((hit (cuboid-hit (vec3 0.0 0.0 0.0) (vec3 0.0 0.0 -1.0))))
    (is (~= 1.0 (local-hit-tt hit)))
    (is (vec~= (vec3 0.0 0.0 -1.0) (local-hit-point hit)))
    (is (vec~= (vec3 0.0 0.0 -1.0) (local-hit-normal hit)))))

;;; --- t is a ray parameter, not a distance ---------------------------------

(test non-unit-direction-scales-t-consistently
  "Doubling the direction halves t for the same point."
  (let ((u (cuboid-hit (vec3 0.0 0.0 5.0) (vec3 0.0 0.0 -1.0)))
        (s (cuboid-hit (vec3 0.0 0.0 5.0) (vec3 0.0 0.0 -2.0))))
    (is (~= 4.0 (local-hit-tt u)))
    (is (~= 2.0 (local-hit-tt s)))
    (is (vec~= (local-hit-point u) (local-hit-point s)))))

;;; --- axis-parallel ray grazing exactly on a face plane (NaN trap) ---------

(test axis-parallel-ray-on-exact-face-plane-does-not-misfire-on-nan
  "Origin exactly on the +X face plane (x = 1) with zero x-direction: the
   x-slab computes (1-1)*inf = NaN; the strict comparisons must discard it and
   let the z-slab drive the hit (box spans t in [4, 6] here)."
  (let ((hit (cuboid-hit (vec3 1.0 0.0 5.0) (vec3 0.0 0.0 -1.0))))
    (is (not (null hit)))
    (is (~= 4.0 (local-hit-tt hit)))))

;;; --- occlusion ------------------------------------------------------------

(test occluded-respects-t-range
  "Box chord along this ray is t in [4, 6]."
  (let ((ray (ray (vec3 0.0 0.0 5.0) (vec3 0.0 0.0 -1.0))))
    (is (cuboid-occluded ray 0.0 10.0))
    (is (cuboid-occluded ray 0.0 +inf+))
    (is (not (cuboid-occluded ray 0.0 3.0)))    ; window ends before box
    (is (not (cuboid-occluded ray 7.0 10.0)))))  ; window starts after box

(test occluded-miss-to-the-side-is-false
  (is (not (cuboid-occluded (ray (vec3 5.0 0.0 5.0) (vec3 0.0 0.0 -1.0))
                            0.0 +inf+))))

(test occluded-window-fully-inside-box-still-true
  "Both window endpoints lie between the faces (no crossing inside the window),
   yet the box still blocks — box chord is [4, 6]."
  (is (cuboid-occluded (ray (vec3 0.0 0.0 5.0) (vec3 0.0 0.0 -1.0))
                       4.5 5.5)))

;;; --- bounds ---------------------------------------------------------------

(test local-bounds-is-the-unit-box
  (let ((b (local-bounds +cuboid+)))
    (is (vec~= (vec3 -1.0 -1.0 -1.0) (aabb-min b)))
    (is (vec~= (vec3 1.0 1.0 1.0) (aabb-max b)))))
