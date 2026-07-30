;;;; src/quat.lisp
;;;;
;;;; A minimal single-float quaternion — just enough to build rotation matrices.
;;;; Mirrors the glam::Quat subset ~/devel/ray uses: from-axis-angle (the matrix
;;;; conversion lives in mat4.lisp as MAT4-FROM-QUAT, the glam Mat4::from_quat).
;;;;
;;;;   (quat-from-axis-angle (vec3 0.0 0.0 1.0) (/ pi 2))  ; 90° about +Z

(in-package #:raylisp)

(declaim (inline quat))

(defstruct (quat (:constructor quat (x y z w))
                 (:conc-name quat-))
  (x 0.0f0 :type single-float)
  (y 0.0f0 :type single-float)
  (z 0.0f0 :type single-float)
  (w 1.0f0 :type single-float))

(defun quat-from-axis-angle (axis angle)
  "Unit quaternion for a rotation of ANGLE radians about AXIS (a vec3).
AXIS is normalized first, matching glam's expectation of a unit axis."
  (declare (type single-float angle))
  (let* ((n    (normalize axis))
         (half (* 0.5f0 angle))
         (s    (sin half)))
    (quat (* (vec3-x n) s)
          (* (vec3-y n) s)
          (* (vec3-z n) s)
          (cos half))))
