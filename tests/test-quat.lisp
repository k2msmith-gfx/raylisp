;;;; tests/test-quat.lisp — unit tests for quaternion rotation.

(in-package #:raylisp/test)

(def-suite quat
  :description "quaternion construction and its rotation matrix."
  :in raylisp)

(in-suite quat)

(test from-axis-angle-components
  "A 90° rotation about +Z: q = (0, 0, sin45°, cos45°)."
  (let ((q (quat-from-axis-angle (vec3 0.0 0.0 1.0) (deg 90.0)))
        (h (coerce (/ (sqrt 2.0) 2.0) 'single-float)))  ; sin45 = cos45
    (is (~= 0.0 (quat-x q)))
    (is (~= 0.0 (quat-y q)))
    (is (~= h   (quat-z q)))
    (is (~= h   (quat-w q)))))

(test identity-rotation-is-identity-matrix
  "A zero-angle rotation yields the identity matrix."
  (is (mat~= (mat4-identity)
             (mat4-from-quat (quat-from-axis-angle (vec3 0.0 0.0 1.0) 0.0)))))

(test rotate-90-about-z-maps-x-to-y
  "Right-handed +90° about Z sends the x-axis to the y-axis (direction only)."
  (let ((m (mat4-from-quat (quat-from-axis-angle (vec3 0.0 0.0 1.0) (deg 90.0)))))
    (is (vec~= (vec3 0.0 1.0 0.0) (transform-vector m (vec3 1.0 0.0 0.0))))
    (is (vec~= (vec3 -1.0 0.0 0.0) (transform-vector m (vec3 0.0 1.0 0.0))))))

(test rotation-is-orthonormal
  "A rotation preserves vector length."
  (let* ((m (mat4-from-quat (quat-from-axis-angle (vec3 1.0 1.0 1.0) (deg 37.0))))
         (v (vec3 1.0 -2.0 3.0)))
    (is (~= (vec-length v) (vec-length (transform-vector m v))))))
