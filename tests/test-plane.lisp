;;;; tests/test-plane.lisp — unit tests for the plane primitive.
;;;;
;;;; Mirrors the `#[cfg(test)] mod tests` in ~/devel/ray/src/geometry/plane.rs,
;;;; plus a few SHAPE-level checks covering the infinite-geometry path (the
;;;; bounds guard in shape.lisp) that the sphere couldn't exercise.

(in-package #:raylisp/test)

(def-suite plane
  :description "ray-vs-infinite-plane intersection, occlusion, placement."
  :in raylisp)

(in-suite plane)

;;; --- local intersection (mirrors plane.rs) ---------------------------------

(test ray-from-above-hits-at-origin-with-up-normal
  "Straight down from (0,1,0) hits the plane at the origin at t=1, normal +Y."
  (let* ((r (ray (vec3 0.0 1.0 0.0) (vec3 0.0 -1.0 0.0)))
         (h (intersect-local +plane+ r)))
    (is (not (null h)))
    (is (~= 1.0 (local-hit-tt h)))
    (is (vec~= (vec3 0.0 0.0 0.0) (local-hit-point h)))
    (is (vec~= (vec3 0.0 1.0 0.0) (local-hit-normal h)))))

(test ray-parallel-to-plane-misses
  "Zero y-direction never reaches y=0 (and t couldn't be positive if it did)."
  (is (null (intersect-local +plane+
                             (ray (vec3 0.0 1.0 0.0) (vec3 1.0 0.0 0.0))))))

(test ray-pointing-away-from-plane-misses
  "Origin above the plane, direction also pointing up."
  (is (null (intersect-local +plane+
                             (ray (vec3 0.0 1.0 0.0) (vec3 0.0 1.0 0.0))))))

(test ray-from-below-hits-with-same-up-normal
  "One-sided convention: the normal is always +Y, even from below."
  (let* ((r (ray (vec3 0.0 -1.0 0.0) (vec3 0.0 1.0 0.0)))
         (h (intersect-local +plane+ r)))
    (is (not (null h)))
    (is (~= 1.0 (local-hit-tt h)))
    (is (vec~= (vec3 0.0 0.0 0.0) (local-hit-point h)))
    (is (vec~= (vec3 0.0 1.0 0.0) (local-hit-normal h)))))

(test occluded-misses-parallel-ray
  (is (not (occluded-local +plane+
                           (ray (vec3 0.0 1.0 0.0) (vec3 1.0 0.0 0.0))
                           0.0 +inf+))))

(test occluded-respects-t-range
  "Same ray as the from-above hit — t=1; occlusion tracks the range."
  (let ((r (ray (vec3 0.0 1.0 0.0) (vec3 0.0 -1.0 0.0))))
    (is (occluded-local +plane+ r 0.0 2.0))
    (is (not (occluded-local +plane+ r 2.0 5.0)))
    (is (not (occluded-local +plane+ r 0.0 0.5)))))

;; Name is suite-prefixed because FiveAM registers tests in a single global
;; table keyed by symbol; the sphere suite already owns the unqualified name.
(test plane-non-unit-direction-scales-t-consistently
  "t is a parameter along the (un-normalized) direction, not a distance:
   doubling D halves t but the hit point in space is unchanged."
  (let ((u (intersect-local +plane+ (ray (vec3 0.0 2.0 0.0) (vec3 0.0 -1.0 0.0))))
        (s (intersect-local +plane+ (ray (vec3 0.0 2.0 0.0) (vec3 0.0 -2.0 0.0)))))
    (is (~= 2.0 (local-hit-tt u)))
    (is (~= 1.0 (local-hit-tt s)))
    (is (vec~= (local-hit-point u) (local-hit-point s)))))

;;; --- infinite-geometry protocol --------------------------------------------

(test plane-is-infinite
  "PLANE reports itself infinite (unlike SPHERE), so SHAPE keeps it out of a BVH."
  (is (is-infinite-p +plane+))
  (is (not (is-infinite-p +sphere+))))

(test local-bounds-are-unbounded
  "The plane's local bounds are infinite on every axis."
  (let ((b (local-bounds +plane+)))
    (is (sb-ext:float-infinity-p (vec3-y (aabb-min b))))
    (is (sb-ext:float-infinity-p (vec3-y (aabb-max b))))))

;;; --- placement via SHAPE ---------------------------------------------------

(test shape-plane-hits-at-world-height
  "A ground plane at y=2: a downward ray from (0,5,0) hits (0,2,0) at t=3, +Y."
  (let* ((s (shape-plane 2.0))
         (h (shape-intersect s (ray (vec3 0.0 5.0 0.0) (vec3 0.0 -1.0 0.0)))))
    (is (not (null h)))
    (is (~= 3.0 (hit-tt h)))
    (is (vec~= (vec3 0.0 2.0 0.0) (hit-point h)))
    (is (vec~= (vec3 0.0 1.0 0.0) (hit-normal h)))))

(test shape-plane-construction-is-trap-safe-and-infinite
  "Placing an infinite plane must not trap while computing bounds (0*inf=NaN):
   the shape constructs cleanly, reports infinite, and keeps unbounded bounds."
  (let ((s (shape-plane 0.0)))
    (is (shape-infinite-p s))
    (is (sb-ext:float-infinity-p (vec3-y (aabb-min (shape-bounds s)))))
    (is (sb-ext:float-infinity-p (vec3-y (aabb-max (shape-bounds s)))))))
