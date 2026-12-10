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

;; The workers take the hit as scalars — point P, unit normal N (three floats
;; each, see DEFUN/V in vec3.lisp) and the material — and return the color as
;; (VALUES R G B): both cross a function boundary, where a struct would have to
;; be heap-allocated.  Inside a worker they stay scalars too, so no vec3 or ray
;; is built per light.  A color bound by VLET has its red, green and blue in
;; .X .Y .Z, like any other vector.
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

;;; --- the light loop shared by the lit models -------------------------------

(defmacro do-lit-lights ((intensity to-light cos-theta) (scene point normal)
                         &body body)
  "Run BODY once for each light in SCENE that actually reaches the surface at
vector POINT with unit normal vector NORMAL, with the vector INTENSITY bound to
the light's color there, the vector TO-LIGHT to the unit direction toward it
and COS-THETA to N.L.

Three kinds of light are skipped, cheapest test first: one the surface faces
away from, one whose own falloff has zeroed this point out (a spotlight outside
its cone), and one hidden behind an occluder."
  (let ((light (gensym "LIGHT")) (position (gensym "POSITION"))
        (span (gensym "SPAN")))
    `(dolist (,light (scene-lights ,scene))
       (vlet ((,position (vec3-values (light-position ,light)))
              (,span     (%v- (vec ,position) (vec ,point)))
              (,to-light (%normalize (vec ,span))))
         (let ((,cos-theta (vcall %dot (vec ,normal) (vec ,to-light))))
           ;; Back-face cull before the (expensive) shadow query.
           (when (> ,cos-theta 0.0f0)
             (vlet ((,intensity (%light-rgb ,light (vec ,point))))
               (unless (vcall %zero-p (vec ,intensity))
                 ;; Shadow ray with the UN-normalized direction (light - P): the
                 ;; light lands at exactly t = 1, so t-max = 1 rejects occluders
                 ;; that are actually beyond the light.
                 (unless (vcall %scene-occluded ,scene (vec ,point) (vec ,span)
                                +shadow-t-min+ 1.0f0)
                   ,@body)))))))))

;;; --- LAMBERTIAN: cosine-weighted diffuse ----------------------------------

(defstruct (lambertian (:constructor make-lambertian))
  "Lambertian diffuse over every light: for each light reaching the surface, add
albedo * intensity * max(0, N.L), plus a non-physical ambient floor (scene
ambient * albedo) that lifts deep shadows off pure black.  Fires a shadow ray
per light and drops occluded ones; back-face culls first.")

(defvar +lambertian+ (make-lambertian)
  "Shared stateless LAMBERTIAN instance — the default shading model.")

(defun/v %shade-lambertian (scene (vec p) (vec n) mat)
  (vlet ((albedo  (vec3-values (material-albedo mat)))
         (ambient (vec3-values (scene-ambient scene))))
    ;; Accumulate in unboxed r/g/b, which stay in registers and leave as three
    ;; values.
    ;; Ambient floor — environmental light * this surface's albedo.
    (let ((r (* ambient.x albedo.x))
          (g (* ambient.y albedo.y))
          (b (* ambient.z albedo.z)))
      (declare (type single-float r g b))
      (do-lit-lights (light to-light cos-theta) (scene p n)
        ;; color += albedo * intensity * cos-theta, per channel
        (incf r (* albedo.x light.x cos-theta))
        (incf g (* albedo.y light.y cos-theta))
        (incf b (* albedo.z light.z cos-theta)))
      (values r g b))))

;;; --- PHONG: diffuse + reflection-vector specular --------------------------

(defstruct (phong (:constructor make-phong))
  "Phong shading: everything LAMBERTIAN does (ambient floor, per-light diffuse,
shadow rays, back-face culling) plus a view-dependent specular highlight —
material-specular * intensity * max(0, R.V)^shininess, where R is the light
direction reflected about the normal and V points back toward the camera.  The
highlight is NOT tinted by albedo (a red plastic ball shows a white glint).")

(defvar +phong+ (make-phong)
  "Shared stateless PHONG instance.")

(defun/v %shade-phong (scene (vec d) (vec p) (vec n) mat)
  (vlet ((albedo   (vec3-values (material-albedo mat)))
         (specular (vec3-values (material-specular mat)))
         (ambient  (vec3-values (scene-ambient scene)))
         ;; Back toward the camera; the ray direction D may be non-unit and
         ;; points into the scene, hence flip and normalize.
         (back     (%v* (vec d) -1.0f0))
         (view     (%normalize (vec back))))
    ;; Unboxed r/g/b accumulator (see %SHADE-LAMBERTIAN).
    (let ((shininess (material-shininess mat))
          (r (* ambient.x albedo.x))
          (g (* ambient.y albedo.y))
          (b (* ambient.z albedo.z)))
      (declare (type single-float r g b))
      (do-lit-lights (light to-light cos-theta) (scene p n)
        ;; Diffuse — identical to Lambertian.
        (incf r (* albedo.x light.x cos-theta))
        (incf g (* albedo.y light.y cos-theta))
        (incf b (* albedo.z light.z cos-theta))
        ;; Specular — reflect the incoming beam (-L) about the normal and
        ;; measure alignment with the view direction.
        (vlet ((incoming  (%v* (vec to-light) -1.0f0))
               (reflected (%reflect (vec incoming) (vec n))))
          (let ((spec (expt (max 0.0f0 (vcall %dot (vec reflected) (vec view)))
                            shininess)))
            (incf r (* specular.x light.x spec))
            (incf g (* specular.y light.y spec))
            (incf b (* specular.z light.z spec)))))
      (values r g b))))

;;; --- BLINN-PHONG: diffuse + half-vector specular --------------------------

(defstruct (blinn-phong (:constructor make-blinn-phong))
  "Blinn-Phong shading: like PHONG, but the specular term uses the half-vector
H (the normalized sum of view and light directions) — material-specular *
intensity * max(0, N.H)^shininess.  N.H peaks when the normal bisects the
eye/light angle, a cheaper stand-in for Phong's R.V that skips the per-light
reflection vector.  Its lobe is wider than Phong's at the same exponent.")

(defvar +blinn-phong+ (make-blinn-phong)
  "Shared stateless BLINN-PHONG instance.")

(defun/v %shade-blinn-phong (scene (vec d) (vec p) (vec n) mat)
  (vlet ((albedo   (vec3-values (material-albedo mat)))
         (specular (vec3-values (material-specular mat)))
         (ambient  (vec3-values (scene-ambient scene)))
         ;; Unit vector back toward the camera (see %SHADE-PHONG).
         (back     (%v* (vec d) -1.0f0))
         (view     (%normalize (vec back))))
    ;; Unboxed r/g/b accumulator (see %SHADE-LAMBERTIAN).
    (let ((shininess (material-shininess mat))
          (r (* ambient.x albedo.x))
          (g (* ambient.y albedo.y))
          (b (* ambient.z albedo.z)))
      (declare (type single-float r g b))
      (do-lit-lights (light to-light cos-theta) (scene p n)
        ;; Diffuse — identical to Lambertian.
        (incf r (* albedo.x light.x cos-theta))
        (incf g (* albedo.y light.y cos-theta))
        (incf b (* albedo.z light.z cos-theta))
        ;; Specular — half-vector between view and light directions.
        (vlet ((half-raw (%v+ (vec view) (vec to-light)))
               (half     (%normalize (vec half-raw))))
          (let ((spec (expt (max 0.0f0 (vcall %dot (vec n) (vec half)))
                            shininess)))
            (incf r (* specular.x light.x spec))
            (incf g (* specular.y light.y spec))
            (incf b (* specular.z light.z spec)))))
      (values r g b))))

;;; --- closed-set shader dispatch -------------------------------------------

(declaim (ftype (function (t t single-float single-float single-float
                            single-float single-float single-float
                            single-float single-float single-float t)
                          (values single-float single-float single-float
                                  &optional))
                %shade))
(defun/v %shade (shader scene (vec d) (vec p) (vec n) mat)
  "The color, as (VALUES R G B), of a world-space hit at point P with unit
normal N and material MAT under SHADER, given the enclosing SCENE and the
direction D of the incoming ray.  Dispatches over the closed set of shading
models.  Allocates nothing."
  (etypecase shader
    (lambertian      (vcall %shade-lambertian scene (vec p) (vec n) mat))
    (phong           (vcall %shade-phong scene (vec d) (vec p) (vec n) mat))
    (blinn-phong     (vcall %shade-blinn-phong scene (vec d) (vec p) (vec n) mat))
    (normal-as-color (vcall %shade-normal-as-color (vec n)))))

(defun shade (shader scene ray hit)
  "The COLOR of HIT (a world-space ray-surface intersection) under SHADER, given
the enclosing SCENE and incoming RAY.  The allocating convenience face of
%SHADE, which the renderer calls directly.  RAY may be NIL for a shader that
ignores the view direction (LAMBERTIAN, NORMAL-AS-COLOR)."
  (vlet ((d (vec3-values (if ray (ray-direction ray) +black+)))
         (p (vec3-values (hit-point hit)))
         (n (vec3-values (hit-normal hit))))
    (multiple-value-call #'color
      (vcall %shade shader scene (vec d) (vec p) (vec n) (hit-material hit)))))
