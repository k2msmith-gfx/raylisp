;;;; src/vec3.lisp
;;;;
;;;; A minimal double-float 3-vector — the seed of the raytracer.  Load the
;;;; system and poke at it from the Sly REPL:
;;;;
;;;;   (asdf:load-system "raylisp")
;;;;   (in-package :raylisp)
;;;;   (normalize (vec3 1d0 2d0 2d0))   ; => #S(VEC3 :X 0.33.. :Y 0.66.. :Z 0.66..)

(in-package #:raylisp)

(declaim (inline vec3 v+ v- v* dot cross length-squared))

(defstruct (vec3 (:constructor vec3 (x y z))
                 (:conc-name vec3-))
  (x 0d0 :type double-float)
  (y 0d0 :type double-float)
  (z 0d0 :type double-float))

(defun v+ (a b)
  "Component-wise sum of vectors A and B."
  (vec3 (+ (vec3-x a) (vec3-x b))
        (+ (vec3-y a) (vec3-y b))
        (+ (vec3-z a) (vec3-z b))))

(defun v- (a b)
  "Component-wise difference A - B."
  (vec3 (- (vec3-x a) (vec3-x b))
        (- (vec3-y a) (vec3-y b))
        (- (vec3-z a) (vec3-z b))))

(defun v* (a s)
  "Scale vector A by scalar S."
  (declare (type double-float s))
  (vec3 (* (vec3-x a) s)
        (* (vec3-y a) s)
        (* (vec3-z a) s)))

(defun dot (a b)
  "Dot product of A and B."
  (+ (* (vec3-x a) (vec3-x b))
     (* (vec3-y a) (vec3-y b))
     (* (vec3-z a) (vec3-z b))))

(defun cross (a b)
  "Cross product A × B."
  (vec3 (- (* (vec3-y a) (vec3-z b)) (* (vec3-z a) (vec3-y b)))
        (- (* (vec3-z a) (vec3-x b)) (* (vec3-x a) (vec3-z b)))
        (- (* (vec3-x a) (vec3-y b)) (* (vec3-y a) (vec3-x b)))))

(defun length-squared (a)
  "Squared magnitude of A — cheaper than VEC-LENGTH when only comparing."
  (dot a a))

(defun vec-length (a)
  "Euclidean magnitude of A."
  (sqrt (length-squared a)))

(defun normalize (a)
  "Unit vector in the direction of A."
  (v* a (/ 1d0 (vec-length a))))
