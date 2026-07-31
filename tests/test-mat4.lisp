;;;; tests/test-mat4.lisp — unit tests for the mat4 module.

(in-package #:raylisp/test)

(def-suite mat4
  :description "4x4 matrix construction, multiply, inverse, and transforms."
  :in raylisp)

(in-suite mat4)

(test identity-transforms-are-noops
  "Identity leaves points and vectors unchanged."
  (let ((i (mat4-identity))
        (p (vec3 1.0 2.0 3.0)))
    (is (vec~= p (transform-point i p)))
    (is (vec~= p (transform-vector i p)))))

(test translation-moves-points-not-vectors
  "Translation shifts points (w=1) but leaves directions (w=0) alone."
  (let ((m (mat4-from-translation (vec3 5.0 -2.0 3.0))))
    (is (vec~= (vec3 6.0 0.0 3.0) (transform-point m (vec3 1.0 2.0 0.0))))
    (is (vec~= (vec3 1.0 2.0 0.0) (transform-vector m (vec3 1.0 2.0 0.0))))))

(test scale-scales-both
  "Scale multiplies each axis for points and vectors alike."
  (let ((m (mat4-from-scale (vec3 2.0 3.0 4.0))))
    (is (vec~= (vec3 2.0 6.0 12.0) (transform-point m (vec3 1.0 2.0 3.0))))
    (is (vec~= (vec3 2.0 6.0 12.0) (transform-vector m (vec3 1.0 2.0 3.0))))))

(test mul-by-identity
  "M * I = M."
  (let ((m (mat4-from-translation (vec3 1.0 2.0 3.0))))
    (is (mat~= m (mat4-mul m (mat4-identity))))
    (is (mat~= m (mat4-mul (mat4-identity) m)))))

(test inverse-round-trips
  "M * M^-1 = I for translation, scale, and their product."
  (let* ((tm (mat4-from-translation (vec3 5.0 -2.0 3.0)))
         (sm (mat4-from-scale (vec3 2.0 1.0 4.0)))
         (cm (mat4-mul tm sm)))
    (dolist (m (list tm sm cm))
      (is (mat~= (mat4-identity) (mat4-mul m (mat4-inverse m)))))))

(test inverse-of-known-matrices
  "Inverses have their expected closed forms."
  (is (mat~= (mat4-from-translation (vec3 -5.0 2.0 -3.0))
             (mat4-inverse (mat4-from-translation (vec3 5.0 -2.0 3.0)))))
  (is (mat~= (mat4-from-scale (vec3 0.5 0.25 (/ 1.0 8.0)))
             (mat4-inverse (mat4-from-scale (vec3 2.0 4.0 8.0))))))

(test scale-rotation-translation-composes-in-order
  "M = T * R * S: applied to a point, scale acts first, then rotation, then
   translation.  Checked against applying the three transforms in that order,
   and against the origin mapping exactly to the translation."
  (let* ((s  (vec3 2.0 3.0 1.0))
         (q  (quat-from-axis-angle (vec3 0.0 0.0 1.0) (deg 90.0)))
         (tr (vec3 10.0 20.0 30.0))
         (m  (mat4-from-scale-rotation-translation s q tr))
         (p  (vec3 1.0 0.5 -0.5))
         (expected (transform-point (mat4-from-translation tr)
                     (transform-point (mat4-from-quat q)
                       (transform-point (mat4-from-scale s) p)))))
    (is (vec~= expected (transform-point m p)))
    ;; Scale and rotation fix the origin, so it lands exactly on the translation.
    (is (vec~= tr (transform-point m (vec3 0.0 0.0 0.0))))))
