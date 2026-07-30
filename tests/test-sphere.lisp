;;;; tests/test-sphere.lisp — unit tests for the sphere primitive.
;;;;
;;;; Mirrors the `#[cfg(test)] mod tests` in ~/devel/ray/src/geometry/sphere.rs.
;;;; All intersection is done in the sphere's LOCAL frame (the unit +SPHERE+);
;;;; world placement is exercised in test-shape.

(in-package #:raylisp/test)

(def-suite sphere
  :description "ray-vs-unit-sphere intersection and occlusion."
  :in raylisp)

(in-suite sphere)

(test direct-hit-returns-near-intersection
  "A ray down -Z at the sphere hits the +Z pole (near root) at t=2."
  (let* ((r (ray (vec3 0.0 0.0 3.0) (vec3 0.0 0.0 -1.0)))
         (h (intersect-local +sphere+ r)))
    (is (not (null h)))
    (is (~= 2.0 (local-hit-tt h)))
    (is (vec~= (vec3 0.0 0.0 1.0) (local-hit-point h)))
    (is (vec~= (vec3 0.0 0.0 1.0) (local-hit-normal h)))
    (is (~= 1.0 (vec-length (local-hit-normal h))))))   ; unit normal

(test ray-offset-to-the-side-misses
  "Parallel to -Z but offset 2 in +X — outside the unit sphere."
  (is (null (intersect-local +sphere+
                             (ray (vec3 2.0 0.0 3.0) (vec3 0.0 0.0 -1.0))))))

(test ray-pointing-away-returns-none
  "Sphere is entirely behind the ray origin."
  (is (null (intersect-local +sphere+
                             (ray (vec3 0.0 0.0 3.0) (vec3 0.0 0.0 1.0))))))

(test ray-starting-inside-sphere-returns-far-intersection
  "Origin at the center heading -Z: near root behind us (t=-1), so the only
   forward hit is the far root at t=1, the -Z pole, outward normal -Z."
  (let* ((r (ray (vec3 0.0 0.0 0.0) (vec3 0.0 0.0 -1.0)))
         (h (intersect-local +sphere+ r)))
    (is (not (null h)))
    (is (~= 1.0 (local-hit-tt h)))
    (is (vec~= (vec3 0.0 0.0 -1.0) (local-hit-point h)))
    (is (vec~= (vec3 0.0 0.0 -1.0) (local-hit-normal h)))))

(test occluded-misses-when-ray-misses
  (is (not (occluded-local +sphere+
                           (ray (vec3 2.0 0.0 3.0) (vec3 0.0 0.0 -1.0))
                           0.0 +inf+))))

(test occluded-reports-hit-in-range
  "Roots at t=2 (near) and t=4 (far); occlusion tracks the requested range."
  (let ((r (ray (vec3 0.0 0.0 3.0) (vec3 0.0 0.0 -1.0))))
    (is (occluded-local +sphere+ r 0.0 10.0))       ; both roots
    (is (occluded-local +sphere+ r 1.5 2.5))        ; near root only
    (is (occluded-local +sphere+ r 2.5 5.0))        ; far root only
    (is (not (occluded-local +sphere+ r 0.0 1.5)))  ; before both
    (is (not (occluded-local +sphere+ r 4.5 10.0))))) ; after both

(test occluded-uses-far-root-when-near-root-is-below-t-min
  "Origin on the +Z pole: near root at t=0 (excluded by t_min), far root at
   t=2 IS in range — a naive near-root-only check would miss this occlusion."
  (is (occluded-local +sphere+
                      (ray (vec3 0.0 0.0 1.0) (vec3 0.0 0.0 -1.0))
                      1e-3 10.0)))

(test non-unit-direction-scales-t-consistently
  "Doubling the direction halves t at the same point — t is a parameter, not a
   distance.  This is the invariant that lets SHAPE work under non-uniform scale."
  (let* ((unit-hit   (intersect-local +sphere+
                                      (ray (vec3 0.0 0.0 3.0) (vec3 0.0 0.0 -1.0))))
         (scaled-hit (intersect-local +sphere+
                                      (ray (vec3 0.0 0.0 3.0) (vec3 0.0 0.0 -2.0)))))
    (is (~= 2.0 (local-hit-tt unit-hit)))
    (is (~= 1.0 (local-hit-tt scaled-hit)))
    (is (vec~= (local-hit-point unit-hit) (local-hit-point scaled-hit)))))
