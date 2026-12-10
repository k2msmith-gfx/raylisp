;;;; src/shader.lisp
;;;;
;;;; Surface shading.  Mirrors ~/devel/ray/src/shader.rs.
;;;;
;;;; A SHADER decides what color a ray-hit produces.  The render loop calls
;;;; SHADE whenever a ray hits a surface; the choice of shader controls the
;;;; look without the renderer caring.  Rust models this as a `Shader` trait
;;;; with a closed `ShaderKind` enum for dispatch; here it's the same pattern
;;;; we used for GEOMETRY and LIGHT — a base class SHADER plus a SHADE generic,
;;;; with one subclass per model.  Adding Phong/Blinn-Phong later is one class
;;;; + one SHADE method, no changes to the renderer or material.
;;;;
;;;; Two models today:
;;;;   NORMAL-AS-COLOR — debug viz: surface normal mapped to RGB, no lights.
;;;;   LAMBERTIAN      — cosine-weighted diffuse over every light, with shadow
;;;;                     rays and an ambient floor.  The smallest "real" model.

(in-package #:raylisp)

;; A tiny offset (in the shadow ray's own t parameter) away from the surface,
;; so a shadow ray doesn't immediately self-hit its origin surface through
;; floating-point error.  Too small -> "shadow acne"; too large -> the shadow
;; detaches ("Peter Panning").  1e-3 sits comfortably in the middle at our scale.
(declaim (type single-float +shadow-t-min+))
(defparameter +shadow-t-min+ 1e-3
  "Near cutoff for shadow rays, to avoid self-shadowing at the hit point.")

;; The workers take the hit as scalars — point (PX PY PZ), unit normal
;; (NX NY NZ) and the material — and return the color as (VALUES R G B): both
;; cross a function boundary, where a struct would have to be heap-allocated.
;; Inside a worker the point and normal are rebuilt as stack-allocated vec3s so
;; the vector arithmetic still reads as vector arithmetic.
;;
;; Like GEOMETRY, the shading models are a closed set of stateless DEFSTRUCT
;; singletons, so SHADE dispatches with ETYPECASE over per-type workers
;; (%SHADE-...) rather than a CLOS generic — the Rust `enum ShaderKind` + `match`
;; analog.  Structs give a sealed, direct-layout TYPEP; the dispatcher lives at
;; the end of this file, once every model is defined.

;;; --- NORMAL-AS-COLOR: debug visualization ---------------------------------

(defstruct (normal-as-color (:constructor make-normal-as-color))
  "Debug shader: maps the world-space normal into RGB by sending each component
from [-1, 1] into [0, 1].  Ignores lights.  A reliable canary for 'is the
intersection geometry right?'")

(defvar +normal-as-color+ (make-normal-as-color)
  "Shared stateless NORMAL-AS-COLOR instance.")

(defun %shade-normal-as-color (nx ny nz)
  ;; 0.5 * (N + 1)
  (declare (type single-float nx ny nz))
  (values (* (+ nx 1.0f0) 0.5f0)
          (* (+ ny 1.0f0) 0.5f0)
          (* (+ nz 1.0f0) 0.5f0)))

;;; --- LAMBERTIAN: cosine-weighted diffuse ----------------------------------

(defstruct (lambertian (:constructor make-lambertian))
  "Lambertian diffuse over every light: for each light reaching the surface, add
albedo * intensity * max(0, N.L), plus a non-physical ambient floor (scene
ambient * albedo) that lifts deep shadows off pure black.  Fires a shadow ray
per light and drops occluded ones; back-face culls first.")

(defvar +lambertian+ (make-lambertian)
  "Shared stateless LAMBERTIAN instance — the default shading model.")

(defun %shade-lambertian (scene px py pz nx ny nz mat)
  (declare (type single-float px py pz nx ny nz))
  (let* ((albedo (material-albedo mat))
         (point  (vec3 px py pz))
         (normal (vec3 nx ny nz))
         (ambient (scene-ambient scene))
         ;; Accumulate in unboxed r/g/b, which stay in registers and leave as
         ;; three values.
         ;; Ambient floor — environmental light * this surface's albedo.
         (r (* (vec3-x ambient) (vec3-x albedo)))
         (g (* (vec3-y ambient) (vec3-y albedo)))
         (b (* (vec3-z ambient) (vec3-z albedo))))
    (declare (dynamic-extent point normal) (type single-float r g b))
    (dolist (light (scene-lights scene))
      ;; These per-light temporaries never escape the iteration, so stack them.
      (let* ((to-light-vec (v- (light-position light) point))
             (to-light-dir (normalize to-light-vec))
             (cos-theta    (dot normal to-light-dir)))
        (declare (dynamic-extent to-light-vec to-light-dir))
        ;; Back-face cull before the (expensive) shadow query: a surface
        ;; already facing away from this light contributes nothing.
        (when (> cos-theta 0.0f0)
          (multiple-value-bind (ir ig ib) (%light-rgb light point)
            ;; Likewise skip the shadow query if the light's own falloff has
            ;; already zeroed this point out (a spotlight outside its cone).
            (unless (and (zerop ir) (zerop ig) (zerop ib))
              ;; Shadow ray with the UN-normalized direction (light - P): the
              ;; light lands at exactly t = 1, so t-max = 1 rejects occluders
              ;; that are actually beyond the light.
              (let ((shadow-ray (ray point to-light-vec)))
                (declare (dynamic-extent shadow-ray))
                (unless (scene-occluded scene shadow-ray +shadow-t-min+ 1.0f0)
                  ;; color += albedo * intensity * cos-theta, per channel
                  (incf r (* (vec3-x albedo) ir cos-theta))
                  (incf g (* (vec3-y albedo) ig cos-theta))
                  (incf b (* (vec3-z albedo) ib cos-theta)))))))))
    (values r g b)))

;;; --- PHONG: diffuse + reflection-vector specular --------------------------

(defstruct (phong (:constructor make-phong))
  "Phong shading: everything LAMBERTIAN does (ambient floor, per-light diffuse,
shadow rays, back-face culling) plus a view-dependent specular highlight —
material-specular * intensity * max(0, R.V)^shininess, where R is the light
direction reflected about the normal and V points back toward the camera.  The
highlight is NOT tinted by albedo (a red plastic ball shows a white glint).")

(defvar +phong+ (make-phong)
  "Shared stateless PHONG instance.")

(defun %shade-phong (scene ray px py pz nx ny nz mat)
  (declare (type single-float px py pz nx ny nz))
  (let* ((albedo   (material-albedo mat))
         (specular (material-specular mat))
         (shininess (material-shininess mat))
         (point    (vec3 px py pz))
         (normal   (vec3 nx ny nz))
         ;; Back toward the camera; the stored ray direction may be non-unit
         ;; and points into the scene, hence flip and normalize.  Bound in two
         ;; steps so the flipped vector can be stack-allocated too — nested
         ;; inside NORMALIZE it would be a heap intermediate.
         (back-dir (v* (ray-direction ray) -1.0f0))
         (view-dir (normalize back-dir))
         (ambient  (scene-ambient scene))
         ;; Unboxed r/g/b accumulator (see %SHADE-LAMBERTIAN).
         (r (* (vec3-x ambient) (vec3-x albedo)))
         (g (* (vec3-y ambient) (vec3-y albedo)))
         (b (* (vec3-z ambient) (vec3-z albedo))))
    (declare (dynamic-extent point normal back-dir view-dir)
             (type single-float r g b))
    (dolist (light (scene-lights scene))
      (let* ((to-light-vec (v- (light-position light) point))
             (to-light-dir (normalize to-light-vec))
             (cos-theta    (dot normal to-light-dir)))
        (declare (dynamic-extent to-light-vec to-light-dir))
        (when (> cos-theta 0.0f0)
          (multiple-value-bind (ir ig ib) (%light-rgb light point)
            (unless (and (zerop ir) (zerop ig) (zerop ib))
              (let ((shadow-ray (ray point to-light-vec)))
                (declare (dynamic-extent shadow-ray))
                (unless (scene-occluded scene shadow-ray +shadow-t-min+ 1.0f0)
                  ;; Diffuse — identical to Lambertian.
                  (incf r (* (vec3-x albedo) ir cos-theta))
                  (incf g (* (vec3-y albedo) ig cos-theta))
                  (incf b (* (vec3-z albedo) ib cos-theta))
                  ;; Specular — reflect the incoming beam (-L) about the normal
                  ;; and measure alignment with the view direction.
                  (let* ((incoming-dir (v* to-light-dir -1.0f0))
                         (reflected (reflect incoming-dir normal))
                         (spec (expt (max 0.0f0 (dot reflected view-dir))
                                     shininess)))
                    (declare (dynamic-extent incoming-dir reflected))
                    (incf r (* (vec3-x specular) ir spec))
                    (incf g (* (vec3-y specular) ig spec))
                    (incf b (* (vec3-z specular) ib spec))))))))))
    (values r g b)))

;;; --- BLINN-PHONG: diffuse + half-vector specular --------------------------

(defstruct (blinn-phong (:constructor make-blinn-phong))
  "Blinn-Phong shading: like PHONG, but the specular term uses the half-vector
H (the normalized sum of view and light directions) — material-specular *
intensity * max(0, N.H)^shininess.  N.H peaks when the normal bisects the
eye/light angle, a cheaper stand-in for Phong's R.V that skips the per-light
reflection vector.  Its lobe is wider than Phong's at the same exponent.")

(defvar +blinn-phong+ (make-blinn-phong)
  "Shared stateless BLINN-PHONG instance.")

(defun %shade-blinn-phong (scene ray px py pz nx ny nz mat)
  (declare (type single-float px py pz nx ny nz))
  (let* ((albedo   (material-albedo mat))
         (specular (material-specular mat))
         (shininess (material-shininess mat))
         (point    (vec3 px py pz))
         (normal   (vec3 nx ny nz))
         (back-dir (v* (ray-direction ray) -1.0f0))
         (view-dir (normalize back-dir))
         (ambient  (scene-ambient scene))
         ;; Unboxed r/g/b accumulator (see %SHADE-LAMBERTIAN).
         (r (* (vec3-x ambient) (vec3-x albedo)))
         (g (* (vec3-y ambient) (vec3-y albedo)))
         (b (* (vec3-z ambient) (vec3-z albedo))))
    (declare (dynamic-extent point normal back-dir view-dir)
             (type single-float r g b))
    (dolist (light (scene-lights scene))
      (let* ((to-light-vec (v- (light-position light) point))
             (to-light-dir (normalize to-light-vec))
             (cos-theta    (dot normal to-light-dir)))
        (declare (dynamic-extent to-light-vec to-light-dir))
        (when (> cos-theta 0.0f0)
          (multiple-value-bind (ir ig ib) (%light-rgb light point)
            (unless (and (zerop ir) (zerop ig) (zerop ib))
              (let ((shadow-ray (ray point to-light-vec)))
                (declare (dynamic-extent shadow-ray))
                (unless (scene-occluded scene shadow-ray +shadow-t-min+ 1.0f0)
                  ;; Diffuse — identical to Lambertian.
                  (incf r (* (vec3-x albedo) ir cos-theta))
                  (incf g (* (vec3-y albedo) ig cos-theta))
                  (incf b (* (vec3-z albedo) ib cos-theta))
                  ;; Specular — half-vector between view and light directions.
                  (let* ((half-raw (v+ view-dir to-light-dir))
                         (half (normalize half-raw))
                         (spec (expt (max 0.0f0 (dot normal half)) shininess)))
                    (declare (dynamic-extent half-raw half))
                    (incf r (* (vec3-x specular) ir spec))
                    (incf g (* (vec3-y specular) ig spec))
                    (incf b (* (vec3-z specular) ib spec))))))))))
    (values r g b)))

;;; --- closed-set shader dispatch -------------------------------------------

(declaim (ftype (function (t t t single-float single-float single-float
                            single-float single-float single-float t)
                          (values single-float single-float single-float
                                  &optional))
                %shade))
(defun %shade (shader scene ray px py pz nx ny nz mat)
  "The color, as (VALUES R G B), of a world-space hit at point (PX PY PZ) with
unit normal (NX NY NZ) and material MAT under SHADER, given the enclosing SCENE
and incoming RAY.  Dispatches over the closed set of shading models.  Allocates
nothing on the heap."
  (etypecase shader
    (lambertian      (%shade-lambertian scene px py pz nx ny nz mat))
    (phong           (%shade-phong scene ray px py pz nx ny nz mat))
    (blinn-phong     (%shade-blinn-phong scene ray px py pz nx ny nz mat))
    (normal-as-color (%shade-normal-as-color nx ny nz))))

(defun shade (shader scene ray hit)
  "The COLOR of HIT (a world-space ray-surface intersection) under SHADER, given
the enclosing SCENE and incoming RAY.  The allocating convenience face of
%SHADE, which the renderer calls directly."
  (let ((p (hit-point hit)) (n (hit-normal hit)))
    (multiple-value-bind (r g b)
        (%shade shader scene ray
                (vec3-x p) (vec3-y p) (vec3-z p)
                (vec3-x n) (vec3-y n) (vec3-z n)
                (hit-material hit))
      (color r g b))))
