;;;; tests/test-light.lisp — unit tests for lights.
;;;;
;;;; Covers the POINT-LIGHT (the only light ported so far); the spotlight tests
;;;; from ~/devel/ray/src/light.rs come with that primitive in a later increment.

(in-package #:raylisp/test)

(def-suite light
  :description "point light: position and direction-independent intensity."
  :in raylisp)

(in-suite light)

(test point-light-reports-its-position
  (is (vec~= (vec3 1.0 2.0 3.0)
             (light-position (point-light (vec3 1.0 2.0 3.0) (vec3 1.0 1.0 1.0))))))

(test point-light-intensity-is-direction-independent
  "A point light radiates equally in every direction: the surface point being
   shaded doesn't change the returned intensity."
  (let ((l (point-light (vec3 0.0 5.0 0.0) (vec3 0.8 0.9 1.0))))
    (is (vec~= (vec3 0.8 0.9 1.0) (light-intensity l (vec3 0.0 0.0 0.0))))
    (is (vec~= (vec3 0.8 0.9 1.0) (light-intensity l (vec3 -3.0 1.0 4.0))))))
