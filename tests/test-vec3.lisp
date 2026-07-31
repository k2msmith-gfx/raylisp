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

(test reflect-mirrors-about-the-normal
  "A ray heading down-and-right into a floor (normal +Y) reflects up-and-right:
   the tangential (x) component is preserved, the normal (y) component flips."
  (let ((r (reflect (normalize (vec3 1.0 -1.0 0.0)) (vec3 0.0 1.0 0.0))))
    (is (vec~= (normalize (vec3 1.0 1.0 0.0)) r))
    (is (~= 1.0 (vec-length r)))))          ; unit in, unit out

(test refract-obeys-snells-law
  "Entering denser glass (ior 1.5) at 45° bends the ray *toward* the normal.
   Oracle is Snell's law computed by hand, independent of REFRACT's formula."
  (let* ((ior      1.5)
         (theta-i  (deg 45.0))
         (normal   (vec3 0.0 1.0 0.0))
         (incident (vec3 (sin theta-i) (- (cos theta-i)) 0.0))
         ;; REFRACT takes ETA (n1/n2); entering air->glass is 1/ior, and the
         ;; normal must oppose the incident ray, so pass it as-is here.
         (got      (refract incident normal (/ 1.0 ior)))
         (theta-t  (asin (/ (sin theta-i) ior)))
         (expected (vec3 (sin theta-t) (- (cos theta-t)) 0.0)))
    (is (vec~= expected got))
    (is (< theta-t theta-i))))              ; toward the normal: smaller angle

(test refract-returns-zero-on-total-internal-reflection
  "At a steep angle (60°) with ETA = 1.5 (glass -> air), the radicand goes
   negative — past the critical angle (~41.8°) no transmitted ray exists — so
   REFRACT returns the glam zero-vector sentinel."
  (let* ((theta-i  (deg 60.0))
         (normal   (vec3 0.0 1.0 0.0))
         (incident (vec3 (sin theta-i) (- (cos theta-i)) 0.0)))
    (is (vec~= (vec3 0.0 0.0 0.0) (refract incident normal 1.5)))))
