;;;; tests/test-vec3.lisp — unit tests for the vec3 module.

(in-package #:raylisp/test)

(def-suite vec3
  :description "vec3 arithmetic."
  :in raylisp)

(in-suite vec3)

(test add
  "Component-wise addition."
  (is (vec~= (vec3 5.0 7.0 9.0)
             (v+ (vec3 1.0 2.0 3.0) (vec3 4.0 5.0 6.0)))))

(test subtract
  "Component-wise subtraction."
  (is (vec~= (vec3 -3.0 -3.0 -3.0)
             (v- (vec3 1.0 2.0 3.0) (vec3 4.0 5.0 6.0)))))

(test scale
  "Scalar multiplication."
  (is (vec~= (vec3 2.0 4.0 6.0)
             (v* (vec3 1.0 2.0 3.0) 2.0))))

(test dot-product
  "Dot product: 1*4 + 2*5 + 3*6 = 32."
  (is (~= 32.0 (dot (vec3 1.0 2.0 3.0) (vec3 4.0 5.0 6.0)))))

(test cross-basis
  "x × y = z, and the cross product is anti-commutative."
  (let ((x (vec3 1.0 0.0 0.0))
        (y (vec3 0.0 1.0 0.0))
        (z (vec3 0.0 0.0 1.0)))
    (is (vec~= z (cross x y)))
    (is (vec~= (v* z -1.0) (cross y x)))))

(test length-3-4-5
  "A 3-4-5 right triangle: |(3,0,4)| = 5."
  (is (~= 5.0 (vec-length (vec3 3.0 0.0 4.0))))
  (is (~= 25.0 (length-squared (vec3 3.0 0.0 4.0)))))

(test normalize-is-unit
  "A normalized vector has unit length and keeps its direction."
  (let* ((v (vec3 1.0 2.0 2.0))          ; length 3
         (n (normalize v)))
    (is (~= 1.0 (vec-length n)))
    (is (vec~= (vec3 (/ 1.0 3.0) (/ 2.0 3.0) (/ 2.0 3.0)) n))))
