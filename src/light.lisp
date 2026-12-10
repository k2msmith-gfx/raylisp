;;;; src/light.lisp
;;;;
;;;; Lights.  Mirrors ~/devel/ray/src/light.rs — POINT-LIGHT and SPOTLIGHT.
;;;; The protocol is a CLOS base class LIGHT plus two generics, matching how
;;;; GEOMETRY and SHADER are modeled; each concrete light is one class + two
;;;; methods.
;;;;
;;;; LIGHT-INTENSITY takes the surface point being shaded so that
;;;; direction-dependent lights (a future SPOTLIGHT) can attenuate by where
;;;; that point sits relative to the light.  POINT-LIGHT radiates equally in
;;;; every direction, so it ignores the point.

(in-package #:raylisp)

;; The light types are a closed set of DEFSTRUCTs (sealed, direct-layout TYPEP),
;; so LIGHT-POSITION / LIGHT-INTENSITY dispatch with ETYPECASE over per-type
;; workers rather than CLOS generics — the Rust `enum LightKind` + `match`
;; analog.  The dispatchers live at the end of this file, once both types exist.

(defstruct (point-light (:constructor point-light (position intensity))
                        (:conc-name %pl-))
  "An infinitesimal source at a single point, radiating equally in every
direction.  INTENSITY is the RGB power; values may exceed 1.0 (film
quantization clamps on the way out)."
  (position  (vec3 0.0f0 0.0f0 0.0f0) :type vec3)
  (intensity (vec3 0.0f0 0.0f0 0.0f0) :type vec3))

;;; --- SPOTLIGHT: a cone of light with a soft-edged penumbra ----------------

(defstruct (spot-light (:constructor %make-spot-light) (:conc-name %sl-))
  "A light radiating only within a cone: full INTENSITY inside, nothing outside,
with an optional soft-edged penumbra band where intensity ramps smoothly
between.  Built from POSITION and an aim TARGET (like the camera), deriving the
axis and cone cosines once rather than per shading sample."
  (position  (vec3 0.0f0 0.0f0 0.0f0) :type vec3)
  (intensity (vec3 0.0f0 0.0f0 0.0f0) :type vec3)
  ;; Unit vector from POSITION toward the aim target: the cone's central axis.
  (direction (vec3 0.0f0 0.0f0 -1.0f0) :type vec3)
  ;; cos(inner-angle): the half-angle at which the penumbra starts (full
  ;; intensity at and inside it).  Equal to COS-OUTER when penumbra is 0.
  (cos-inner 1.0f0 :type single-float)
  ;; cos(outer-angle): the half-angle at which intensity reaches zero.  Comparing
  ;; cosines avoids an ACOS per sample (cos decreases over [0, pi], so smaller
  ;; angles mean larger cosines).
  (cos-outer 1.0f0 :type single-float))

(defun spot-light (position target intensity cone-angle-deg penumbra-deg)
  "A spotlight at POSITION aimed at TARGET with the given RGB INTENSITY.
CONE-ANGLE-DEG is the outer half-angle (axis to edge); intensity is zero
beyond it.  PENUMBRA-DEG is the soft band just inside it: full up to
CONE-ANGLE-DEG - PENUMBRA-DEG, easing to zero at CONE-ANGLE-DEG (0 = hard cut)."
  (let ((inner-angle-deg (max 0.0f0 (- cone-angle-deg penumbra-deg))))
    (%make-spot-light
     :position position :intensity intensity
     :direction (normalize (v- target position))
     :cos-inner (cos (* inner-angle-deg (/ (float pi 1.0f0) 180.0f0)))
     :cos-outer (cos (* cone-angle-deg  (/ (float pi 1.0f0) 180.0f0))))))

(declaim (ftype (function (t single-float single-float single-float)
                          (values single-float &optional))
                %spot-falloff))
(defun/v %spot-falloff (l (vec p))
  ;; The cone's scalar weight at the point P: 0 at/beyond the outer angle, 1
  ;; at/inside the inner angle, smoothstep-eased between.
  (vlet ((position (vec3-values (%sl-position l)))
         (axis     (vec3-values (%sl-direction l)))
         (to-point (%v- (vec p) (vec position)))
         (toward   (%normalize (vec to-point))))
    (let* ((cos-theta (vcall %dot (vec axis) (vec toward)))
           (cos-inner (%sl-cos-inner l))
           (cos-outer (%sl-cos-outer l))
           (band      (- cos-inner cos-outer))
           ;; BAND ~ 0 when penumbra is 0 (or clamped to 0): fall back to a
           ;; hard step to avoid dividing by ~0.
           (tt (cond ((> band single-float-epsilon)
                      (max 0.0f0 (min 1.0f0 (/ (- cos-theta cos-outer) band))))
                     ((>= cos-theta cos-outer) 1.0f0)
                     (t 0.0f0))))
      ;; Smoothstep (3t^2 - 2t^3), not a linear ramp: zero slope at both ends,
      ;; so the transition blends into the flat full/zero regions without a
      ;; visible kink where the ramp begins/ends.
      (* tt tt (- 3.0f0 (* 2.0f0 tt))))))

(defun %spot-intensity (l point)
  (vlet ((p (vec3-values point)))
    (v* (%sl-intensity l) (vcall %spot-falloff l (vec p)))))

;;; --- closed-set light dispatch --------------------------------------------

(declaim (inline light-position))
(defun light-position (light)
  "Where LIGHT sits in world space."
  (etypecase light
    (point-light (%pl-position light))
    (spot-light  (%sl-position light))))

(defun light-intensity (light point)
  "LIGHT's radiant RGB intensity as seen from world POINT.  A point light is
direction-independent; a spotlight attenuates by POINT's angle off its axis."
  (etypecase light
    ;; Point light: same in every direction, so POINT doesn't matter.
    (point-light (%pl-intensity light))
    (spot-light  (%spot-intensity light point))))

(declaim (inline %light-rgb))
(defun/v %light-rgb (light (vec p))
  "LIGHT-INTENSITY at the point P as three floats, (VALUES R G B) — the shaders'
form of it, which builds no color for a spotlight's attenuated intensity."
  (etypecase light
    (point-light (vec3-values (%pl-intensity light)))
    (spot-light  (vlet ((intensity (vec3-values (%sl-intensity light))))
                   (vcall %v* (vec intensity)
                          (vcall %spot-falloff light (vec p)))))))
