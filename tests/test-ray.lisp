;;;; tests/test-ray.lisp — unit tests for the ray module.
;;;;
;;;; Mirrors ~/devel/ray/src/ray.rs.

(in-package #:raylisp/test)

(def-suite ray
  :description "ray construction, accessors, and evaluation."
  :in raylisp)

(in-suite ray)

(test accessors
  "ORIGIN and DIRECTION read back what was constructed."
  (let ((r (ray (vec3 1.0 2.0 3.0) (vec3 4.0 5.0 6.0))))
    (is (vec~= (vec3 1.0 2.0 3.0) (ray-origin r)))
    (is (vec~= (vec3 4.0 5.0 6.0) (ray-direction r)))))

(test eval-at-zero-returns-origin
  "P(0) = origin.  (Rust: eval_at_zero_returns_origin.)"
  (let ((r (ray (vec3 0.0 0.0 0.0) (vec3 1.0 0.0 0.0))))
    (is (vec~= (vec3 0.0 0.0 0.0) (ray-at r 0.0)))))

(test check-midpoint
  "With a unit direction, P(0.5) is half a unit from the origin.
   (Rust: check_midpoint.)"
  (let* ((r (ray (vec3 -1.0 -1.0 0.0) (vec3 0.0 0.0 1.0)))
         (start (ray-at r 0.0))
         (mid   (ray-at r 0.5)))
    (is (~= 0.5 (vec-length (v- mid start)))))
  (let* ((r (ray (vec3 1.0 0.0 1.0) (vec3 0.0 0.0 -1.0)))
         (start (ray-at r 0.0))
         (mid   (ray-at r 0.5)))
    (is (~= 0.5 (vec-length (v- mid start))))))

(test eval-scales-non-unit-direction
  "TT scales the stored (non-unit) direction — it is not re-normalized.
   (Rust doc note on Ray::eval.)"
  (let ((r (ray (vec3 0.0 0.0 0.0) (vec3 1.0 2.0 0.0))))
    (is (vec~= (vec3 2.0 4.0 0.0) (ray-at r 2.0)))))

(test printed-representation
  "PRINT-OBJECT renders the Rust Display fields (origin/direction)."
  (let ((s (princ-to-string (ray (vec3 1.0 2.0 3.0) (vec3 4.0 5.0 6.0)))))
    (is (search "origin:" s))
    (is (search "direction:" s))))

(test transform-translate
  "Translation moves the origin but leaves the direction (a vector) alone.
   (Rust: check_translate.)"
  (let* ((m (mat4-from-translation (vec3 5.0 5.0 0.0)))
         (r (ray-transform (ray (vec3 1.0 1.0 0.0) (vec3 0.0 0.0 1.0)) m)))
    (is (vec~= (vec3 6.0 6.0 0.0) (ray-origin r)))
    (is (vec~= (vec3 0.0 0.0 1.0) (ray-direction r)))))

(test transform-preserves-parameter-under-non-uniform-scale
  "Pulling a ray into a non-uniformly-scaled local frame and evaluating at the
   same TT lands on the same world point — the invariant that forbids
   re-normalizing the direction.  (Rust:
   transform_preserves_ray_parameter_under_non_uniform_scale.)"
  (let* ((world-from-local (mat4-from-scale (vec3 2.0 1.0 1.0)))
         (local-from-world (mat4-inverse world-from-local))
         (world-ray (ray (vec3 1.0 2.0 -3.0) (vec3 1.0 1.0 0.0)))
         (tt 0.5)
         (world-point (ray-at world-ray tt))
         (local-ray (ray-transform world-ray local-from-world))
         (local-point (ray-at local-ray tt))
         (world-check (transform-point world-from-local local-point)))
    (is (vec~= world-point world-check))))

(test transform-rotate
  "Rotate -45° about Z, then translate by (5,5,0).  The origin lands at the
   translation; the x-direction rotates to (√2/2, -√2/2, 0).
   (Rust: check_rotate.)"
  (let* ((q         (quat-from-axis-angle (vec3 0.0 0.0 1.0) (deg -45.0)))
         (translate (mat4-from-translation (vec3 5.0 5.0 0.0)))
         (rotate    (mat4-from-quat q))
         (r         (ray-transform (ray (vec3 0.0 0.0 0.0) (vec3 1.0 0.0 0.0))
                                   (mat4-mul translate rotate))))
    (is (vec~= (vec3 5.0 5.0 0.0) (ray-origin r)))
    (is (vec~= (vec3 0.7071067 -0.7071068 0.0) (ray-direction r)))))
