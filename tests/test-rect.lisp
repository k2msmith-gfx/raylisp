;;;; tests/test-rect.lisp — unit tests for the bounded-rectangle geometry.
;;;;
;;;; Ports ~/devel/ray/src/geometry/rect.rs's tests: center hit with +Y normal,
;;;; the x/z edge bounds, parallel/away misses, one-sidedness, occlusion, finite
;;;; bounds, and t-as-parameter scaling.

(in-package #:raylisp/test)

(def-suite rect
  :description "ray-vs-unit-square intersection (bounded plane)."
  :in raylisp)

(in-suite rect)

(defun rect-hit (origin dir)
  "INTERSECT-LOCAL of +RECT+ against the ray (ORIGIN, DIR)."
  (intersect-local +rect+ (ray origin dir)))

(test ray-from-above-hits-center-with-up-normal
  (let ((hit (rect-hit (vec3 0.0 1.0 0.0) (vec3 0.0 -1.0 0.0))))
    (is (~= 1.0 (local-hit-tt hit)))
    (is (vec~= (vec3 0.0 0.0 0.0) (local-hit-point hit)))
    (is (vec~= (vec3 0.0 1.0 0.0) (local-hit-normal hit)))))

(test ray-just-inside-x-edge-hits
  (is (not (null (rect-hit (vec3 0.99 1.0 0.0) (vec3 0.0 -1.0 0.0))))))

(test ray-just-outside-x-edge-misses
  (is (null (rect-hit (vec3 1.01 1.0 0.0) (vec3 0.0 -1.0 0.0)))))

(test ray-just-outside-z-edge-misses
  (is (null (rect-hit (vec3 0.0 1.0 1.01) (vec3 0.0 -1.0 0.0)))))

(test ray-parallel-to-rect-misses
  (is (null (rect-hit (vec3 0.0 1.0 0.0) (vec3 1.0 0.0 0.0)))))

(test ray-pointing-away-from-rect-misses
  (is (null (rect-hit (vec3 0.0 1.0 0.0) (vec3 0.0 1.0 0.0)))))

(test ray-from-below-hits-with-same-up-normal
  "One-sided like PLANE: the normal is always +Y regardless of approach side."
  (let ((hit (rect-hit (vec3 0.0 -1.0 0.0) (vec3 0.0 1.0 0.0))))
    (is (~= 1.0 (local-hit-tt hit)))
    (is (vec~= (vec3 0.0 1.0 0.0) (local-hit-normal hit)))))

(test occluded-respects-bounds-and-t-range
  (let ((in-bounds (ray (vec3 0.0 1.0 0.0) (vec3 0.0 -1.0 0.0)))
        (out-of-bounds (ray (vec3 2.0 1.0 0.0) (vec3 0.0 -1.0 0.0))))
    (is (occluded-local +rect+ in-bounds 0.0 2.0))
    (is (not (occluded-local +rect+ in-bounds 2.0 5.0)))       ; t = 1 outside window
    (is (not (occluded-local +rect+ out-of-bounds 0.0 2.0))))) ; outside the square

(test local-bounds-is-finite
  (let ((b (local-bounds +rect+)))
    ;; Flat on y but given a tiny thickness so a BVH slab test can't reject it.
    (is (~= -1.0 (vec3-x (aabb-min b))))
    (is (~= 1.0 (vec3-x (aabb-max b))))
    (is (< (abs (vec3-y (aabb-min b))) 0.01))
    (is (< (abs (vec3-y (aabb-max b))) 0.01))))

(test non-unit-direction-scales-t-consistently
  "t is a parameter along the (un-normalized) direction, not a distance."
  (let ((u (rect-hit (vec3 0.0 2.0 0.0) (vec3 0.0 -1.0 0.0)))
        (s (rect-hit (vec3 0.0 2.0 0.0) (vec3 0.0 -2.0 0.0))))
    (is (~= 2.0 (local-hit-tt u)))
    (is (~= 1.0 (local-hit-tt s)))
    (is (vec~= (local-hit-point u) (local-hit-point s)))))
