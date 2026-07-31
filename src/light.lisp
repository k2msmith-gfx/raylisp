;;;; src/light.lisp
;;;;
;;;; Lights.  Mirrors ~/devel/ray/src/light.rs, but only the POINT-LIGHT for
;;;; now — the SPOTLIGHT (cone + penumbra) is a later increment.  The protocol
;;;; is a CLOS base class LIGHT plus two generics, matching how GEOMETRY and
;;;; SHADER are modeled; adding SPOTLIGHT later is one class + two methods.
;;;;
;;;; LIGHT-INTENSITY takes the surface point being shaded so that
;;;; direction-dependent lights (a future SPOTLIGHT) can attenuate by where
;;;; that point sits relative to the light.  POINT-LIGHT radiates equally in
;;;; every direction, so it ignores the point.

(in-package #:raylisp)

(defclass light ()
  ()
  (:documentation "Common behavior every light type provides."))

(defgeneric light-position (light)
  (:documentation "Where LIGHT sits in world space."))

(defgeneric light-intensity (light point)
  (:documentation "LIGHT's radiant RGB intensity as seen from world POINT."))

(defclass point-light (light)
  ((position  :initarg :position  :reader %pl-position  :type vec3)
   (intensity :initarg :intensity :reader %pl-intensity :type vec3))
  (:documentation
   "An infinitesimal source at a single point, radiating equally in every
direction.  INTENSITY is the RGB power; values may exceed 1.0 (film
quantization clamps on the way out)."))

(defun point-light (position intensity)
  "A point light at world POSITION with the given RGB INTENSITY."
  (make-instance 'point-light :position position :intensity intensity))

(defmethod light-position ((l point-light))
  (%pl-position l))

(defmethod light-intensity ((l point-light) point)
  ;; Pass-through: a point light looks the same from every direction, so the
  ;; surface point doesn't matter.
  (declare (ignore point))
  (%pl-intensity l))
