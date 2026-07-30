;;;; tests/test-ray.lisp — unit tests for the ray module.
;;;;
;;;; Mirrors the non-transform tests in ~/devel/ray/src/ray.rs.  The transform
;;;; tests arrive with RAY-TRANSFORM + mat4 in the next increment.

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
