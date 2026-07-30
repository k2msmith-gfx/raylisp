;;;; tests/test-aabb.lisp — unit tests for the aabb module.
;;;;
;;;; Mirrors the `#[cfg(test)] mod tests` in ~/devel/ray/src/geometry/aabb.rs.

(in-package #:raylisp/test)

(def-suite aabb
  :description "axis-aligned bounding box: contains, corners, transform, hit."
  :in raylisp)

(in-suite aabb)

(defun unit-box ()
  "The [-1,1]^3 box shared by several tests (Rust: unit_box)."
  (aabb (vec3 -1.0 -1.0 -1.0) (vec3 1.0 1.0 1.0)))

;;; --- contains --------------------------------------------------------------

(test contains-interior-and-exterior-points
  "CONTAINS is true inside, false outside."
  (let ((b (unit-box)))
    (is (aabb-contains b (vec3 0.0 0.0 0.0)))
    (is (not (aabb-contains b (vec3 2.0 0.0 0.0))))
    (is (not (aabb-contains b (vec3 0.0 -2.0 0.0))))))

(test contains-boundary-is-inclusive
  "Points exactly on a face count as inside (>=/<=)."
  (let ((b (unit-box)))
    (is (aabb-contains b (vec3 1.0 0.0 0.0)))
    (is (aabb-contains b (vec3 -1.0 -1.0 -1.0)))))

;;; --- corners ---------------------------------------------------------------

(test corners-returns-all-eight-unique-corners
  "CORNERS yields the 8 distinct {min,max}-per-axis combinations."
  (let* ((b (aabb (vec3 0.0 0.0 0.0) (vec3 1.0 2.0 3.0)))
         (corners (aabb-corners b)))
    (is (= 8 (length corners)))
    (dolist (x '(0.0 1.0))
      (dolist (y '(0.0 2.0))
        (dolist (z '(0.0 3.0))
          (let ((expected (vec3 x y z)))
            (is (some (lambda (c) (vec~= c expected)) corners)
                "missing corner (~a ~a ~a)" x y z)))))))

;;; --- from-points -----------------------------------------------------------

(test from-points-computes-bounding-box
  "FROM-POINTS spans the component-wise extremes of the points."
  (let ((b (aabb-from-points (list (vec3 1.0 -2.0 0.5)
                                   (vec3 -3.0 4.0 0.0)
                                   (vec3 2.0 1.0 -5.0)))))
    (is (vec~= (vec3 -3.0 -2.0 -5.0) (aabb-min b)))
    (is (vec~= (vec3 2.0 4.0 0.5) (aabb-max b)))))

(test from-points-single-point-is-degenerate
  "A single point yields a zero-sized box at that point."
  (let* ((p (vec3 1.0 2.0 3.0))
         (b (aabb-from-points (list p))))
    (is (vec~= p (aabb-min b)))
    (is (vec~= p (aabb-max b)))))

;;; --- transformed -----------------------------------------------------------

(test transformed-translation-shifts-bounds
  "Translating a box shifts both corners."
  (let* ((b (unit-box))
         (moved (aabb-transformed b (mat4-from-translation (vec3 5.0 0.0 0.0)))))
    (is (vec~= (vec3 4.0 -1.0 -1.0) (aabb-min moved)))
    (is (vec~= (vec3 6.0 1.0 1.0) (aabb-max moved)))))

(test transformed-rotation-recomputes-bounds-from-all-corners
  "Rotating 45 deg about Z grows the XY half-extent to sqrt(2): the new
   extremes come from corners the original min/max didn't touch.
   (Rust: transformed_rotation_recomputes_bounds_from_all_corners.)"
  (let* ((b (unit-box))
         (r (mat4-from-quat (quat-from-axis-angle (vec3 0.0 0.0 1.0) (deg 45.0))))
         (rotated (aabb-transformed b r))
         (half (sqrt 2.0)))
    (is (~= half (vec3-x (aabb-max rotated)) 1e-4))
    (is (~= half (vec3-y (aabb-max rotated)) 1e-4))
    (is (~= 1.0 (vec3-z (aabb-max rotated))))          ; Z is the axis, untouched
    (is (~= 0.0 (vec-length (v+ (aabb-min rotated)     ; stays origin-centered
                                (aabb-max rotated)))
            1e-4))))

;;; --- hit: basic hit / miss -------------------------------------------------

(test hit-ray-straight-through-box
  (is (aabb-hit (unit-box)
                (ray (vec3 0.0 0.0 5.0) (vec3 0.0 0.0 -1.0)) 0.0 +inf+)))

(test hit-ray-offset-to-the-side-misses
  (is (not (aabb-hit (unit-box)
                     (ray (vec3 5.0 0.0 5.0) (vec3 0.0 0.0 -1.0)) 0.0 +inf+))))

(test hit-ray-pointing-away-misses
  (is (not (aabb-hit (unit-box)
                     (ray (vec3 0.0 0.0 5.0) (vec3 0.0 0.0 1.0)) 0.0 +inf+))))

(test hit-ray-origin-inside-box-hits
  (is (aabb-hit (unit-box)
                (ray (vec3 0.0 0.0 0.0) (vec3 0.0 0.0 -1.0)) 0.0 +inf+)))

(test hit-respects-t-max
  "Box spans t in [4,6]; a t_max of 3 cuts it off."
  (let ((b (unit-box))
        (r (ray (vec3 0.0 0.0 5.0) (vec3 0.0 0.0 -1.0))))
    (is (aabb-hit b r 0.0 10.0))
    (is (not (aabb-hit b r 0.0 3.0)))))

(test hit-respects-t-min
  "Box spans t in [4,6]; a t_min of 7 excludes it."
  (let ((b (unit-box))
        (r (ray (vec3 0.0 0.0 5.0) (vec3 0.0 0.0 -1.0))))
    (is (aabb-hit b r 0.0 +inf+))
    (is (not (aabb-hit b r 7.0 +inf+)))))

;;; --- hit: axis-parallel rays (the NaN trap) --------------------------------

(test hit-axis-parallel-ray-through-box
  (is (aabb-hit (unit-box)
                (ray (vec3 0.0 0.0 5.0) (vec3 0.0 0.0 -1.0)) 0.0 +inf+)))

(test hit-axis-parallel-ray-outside-box-misses
  (is (not (aabb-hit (unit-box)
                     (ray (vec3 5.0 0.0 5.0) (vec3 0.0 0.0 -1.0)) 0.0 +inf+))))

(test hit-axis-parallel-ray-on-exact-boundary-does-not-misfire-on-nan
  "Origin exactly on the min-x slab (x=-1) with zero x-direction makes the
   x-slab test compute 0 * inf = NaN; NaN-discarding max/min must keep this a
   clean hit driven by the z-axis constraint.
   (Rust: hit_axis_parallel_ray_on_exact_boundary_does_not_misfire_on_nan.)"
  (is (aabb-hit (unit-box)
                (ray (vec3 -1.0 0.0 5.0) (vec3 0.0 0.0 -1.0)) 0.0 +inf+)))

;;; --- hit: unbounded box never rejects --------------------------------------

(test hit-infinite-box-always-hits
  "An unbounded AABB must never reject a ray, whatever its direction."
  (let ((infinite (aabb (vec3 +ninf+ +ninf+ +ninf+)
                        (vec3 +inf+ +inf+ +inf+))))
    (is (aabb-hit infinite (ray (vec3 0.0 0.0 5.0) (vec3 0.0 0.0 -1.0)) 0.0 +inf+))
    (is (aabb-hit infinite (ray (vec3 100.0 -50.0 30.0) (vec3 1.0 2.0 -3.0)) 0.0 +inf+))
    (is (aabb-hit infinite (ray (vec3 0.0 0.0 0.0) (vec3 0.0 0.0 -1.0)) 0.0 +inf+))))

;;; --- surface-area ----------------------------------------------------------

(test surface-area-of-unit-cube
  "Side length 2 -> 6 faces * (2*2) = 24."
  (is (~= 24.0 (aabb-surface-area (unit-box)))))

(test surface-area-of-non-cube-box
  "2*(1*2 + 1*3 + 2*3) = 22."
  (is (~= 22.0 (aabb-surface-area (aabb (vec3 0.0 0.0 0.0) (vec3 1.0 2.0 3.0))))))
