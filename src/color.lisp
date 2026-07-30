;;;; src/color.lisp
;;;;
;;;; RGB color in linear space.  Mirrors ~/devel/ray/src/color.rs, which is just
;;;; `pub type Color = Vec3`: a color is a vec3, no separate representation.  We
;;;; alias the type and provide a same-named constructor so film/scene code can
;;;; read in "colors" while sharing all of vec3's arithmetic.
;;;;
;;;; Components are typically in [0, 1] but may exceed 1.0 for HDR values prior
;;;; to tone-mapping (see FILM's to-u8 clamp on the way out to a file).

(in-package #:raylisp)

(deftype color () 'vec3)

(declaim (inline color))
(defun color (r g b)
  "An RGB color (linear space) as a vec3."
  (vec3 r g b))

(defparameter +black+ (color 0.0f0 0.0f0 0.0f0)
  "The zero color, (0 0 0) — FILM's initial/background fill.")
