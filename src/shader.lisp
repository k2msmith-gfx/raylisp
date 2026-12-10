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
;; Inside a worker they stay scalars too: the vector arithmetic is done on bare
;; floats with the %-forms from vec3.lisp, so no vec3 or ray is built per light.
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

(defmacro do-lit-lights ((ir ig ib lx ly lz cos-theta)
                         (scene px py pz nx ny nz) &body body)
  "Run BODY once for each light in SCENE that actually reaches the surface point
(PX PY PZ) with unit normal (NX NY NZ), with IR IG IB bound to the light's
intensity there, LX LY LZ to the unit direction toward it and COS-THETA to N.L.
SCENE and the six coordinates must be variables: they are evaluated per light.

Three kinds of light are skipped, cheapest test first: one the surface faces
away from, one whose own falloff has zeroed this point out (a spotlight outside
its cone), and one hidden behind an occluder."
  (let ((light (gensym "LIGHT"))
        (qx (gensym "QX")) (qy (gensym "QY")) (qz (gensym "QZ"))
        (tx (gensym "TX")) (ty (gensym "TY")) (tz (gensym "TZ")))
    `(dolist (,light (scene-lights ,scene))
       (with-vec3 (,qx ,qy ,qz) (light-position ,light)
         (let ((,tx (- ,qx ,px)) (,ty (- ,qy ,py)) (,tz (- ,qz ,pz)))
           (multiple-value-bind (,lx ,ly ,lz) (%normalize ,tx ,ty ,tz)
             (declare (ignorable ,lx ,ly ,lz))
             (let ((,cos-theta (%dot ,nx ,ny ,nz ,lx ,ly ,lz)))
               ;; Back-face cull before the (expensive) shadow query.
               (when (> ,cos-theta 0.0f0)
                 (multiple-value-bind (,ir ,ig ,ib) (%light-rgb ,light ,px ,py ,pz)
                   (unless (and (zerop ,ir) (zerop ,ig) (zerop ,ib))
                     ;; Shadow ray with the UN-normalized direction (light - P):
                     ;; the light lands at exactly t = 1, so t-max = 1 rejects
                     ;; occluders that are actually beyond the light.
                     (unless (%scene-occluded ,scene ,px ,py ,pz ,tx ,ty ,tz
                                              +shadow-t-min+ 1.0f0)
                       ,@body)))))))))))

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
  (with-vec3 (ar ag ab) (material-albedo mat)
    (with-vec3 (er eg eb) (scene-ambient scene)
      ;; Accumulate in unboxed r/g/b, which stay in registers and leave as
      ;; three values.
      ;; Ambient floor — environmental light * this surface's albedo.
      (let ((r (* er ar)) (g (* eg ag)) (b (* eb ab)))
        (declare (type single-float r g b))
        (do-lit-lights (ir ig ib lx ly lz cos-theta) (scene px py pz nx ny nz)
          ;; color += albedo * intensity * cos-theta, per channel
          (incf r (* ar ir cos-theta))
          (incf g (* ag ig cos-theta))
          (incf b (* ab ib cos-theta)))
        (values r g b)))))

;;; --- PHONG: diffuse + reflection-vector specular --------------------------

(defstruct (phong (:constructor make-phong))
  "Phong shading: everything LAMBERTIAN does (ambient floor, per-light diffuse,
shadow rays, back-face culling) plus a view-dependent specular highlight —
material-specular * intensity * max(0, R.V)^shininess, where R is the light
direction reflected about the normal and V points back toward the camera.  The
highlight is NOT tinted by albedo (a red plastic ball shows a white glint).")

(defvar +phong+ (make-phong)
  "Shared stateless PHONG instance.")

(defun %shade-phong (scene dx dy dz px py pz nx ny nz mat)
  (declare (type single-float dx dy dz px py pz nx ny nz))
  (let ((shininess (material-shininess mat)))
    (with-vec3 (ar ag ab) (material-albedo mat)
      (with-vec3 (sr sg sb) (material-specular mat)
        (with-vec3 (er eg eb) (scene-ambient scene)
          ;; Back toward the camera; the ray direction (DX DY DZ) may be
          ;; non-unit and points into the scene, hence flip and normalize.
          (multiple-value-bind (vx vy vz)
              (%normalize (* dx -1.0f0) (* dy -1.0f0) (* dz -1.0f0))
            ;; Unboxed r/g/b accumulator (see %SHADE-LAMBERTIAN).
            (let ((r (* er ar)) (g (* eg ag)) (b (* eb ab)))
              (declare (type single-float r g b))
              (do-lit-lights (ir ig ib lx ly lz cos-theta) (scene px py pz nx ny nz)
                ;; Diffuse — identical to Lambertian.
                (incf r (* ar ir cos-theta))
                (incf g (* ag ig cos-theta))
                (incf b (* ab ib cos-theta))
                ;; Specular — reflect the incoming beam (-L) about the normal
                ;; and measure alignment with the view direction.
                (multiple-value-bind (rx ry rz)
                    (%reflect (* lx -1.0f0) (* ly -1.0f0) (* lz -1.0f0) nx ny nz)
                  (let ((spec (expt (max 0.0f0 (%dot rx ry rz vx vy vz))
                                    shininess)))
                    (incf r (* sr ir spec))
                    (incf g (* sg ig spec))
                    (incf b (* sb ib spec)))))
              (values r g b))))))))

;;; --- BLINN-PHONG: diffuse + half-vector specular --------------------------

(defstruct (blinn-phong (:constructor make-blinn-phong))
  "Blinn-Phong shading: like PHONG, but the specular term uses the half-vector
H (the normalized sum of view and light directions) — material-specular *
intensity * max(0, N.H)^shininess.  N.H peaks when the normal bisects the
eye/light angle, a cheaper stand-in for Phong's R.V that skips the per-light
reflection vector.  Its lobe is wider than Phong's at the same exponent.")

(defvar +blinn-phong+ (make-blinn-phong)
  "Shared stateless BLINN-PHONG instance.")

(defun %shade-blinn-phong (scene dx dy dz px py pz nx ny nz mat)
  (declare (type single-float dx dy dz px py pz nx ny nz))
  (let ((shininess (material-shininess mat)))
    (with-vec3 (ar ag ab) (material-albedo mat)
      (with-vec3 (sr sg sb) (material-specular mat)
        (with-vec3 (er eg eb) (scene-ambient scene)
          ;; Unit vector back toward the camera (see %SHADE-PHONG).
          (multiple-value-bind (vx vy vz)
              (%normalize (* dx -1.0f0) (* dy -1.0f0) (* dz -1.0f0))
            ;; Unboxed r/g/b accumulator (see %SHADE-LAMBERTIAN).
            (let ((r (* er ar)) (g (* eg ag)) (b (* eb ab)))
              (declare (type single-float r g b))
              (do-lit-lights (ir ig ib lx ly lz cos-theta) (scene px py pz nx ny nz)
                ;; Diffuse — identical to Lambertian.
                (incf r (* ar ir cos-theta))
                (incf g (* ag ig cos-theta))
                (incf b (* ab ib cos-theta))
                ;; Specular — half-vector between view and light directions.
                (multiple-value-bind (hx hy hz)
                    (%normalize (+ vx lx) (+ vy ly) (+ vz lz))
                  (let ((spec (expt (max 0.0f0 (%dot nx ny nz hx hy hz))
                                    shininess)))
                    (incf r (* sr ir spec))
                    (incf g (* sg ig spec))
                    (incf b (* sb ib spec)))))
              (values r g b))))))))

;;; --- closed-set shader dispatch -------------------------------------------

(declaim (ftype (function (t t single-float single-float single-float
                            single-float single-float single-float
                            single-float single-float single-float t)
                          (values single-float single-float single-float
                                  &optional))
                %shade))
(defun %shade (shader scene dx dy dz px py pz nx ny nz mat)
  "The color, as (VALUES R G B), of a world-space hit at point (PX PY PZ) with
unit normal (NX NY NZ) and material MAT under SHADER, given the enclosing SCENE
and the direction (DX DY DZ) of the incoming ray.  Dispatches over the closed
set of shading models.  Allocates nothing."
  (etypecase shader
    (lambertian      (%shade-lambertian scene px py pz nx ny nz mat))
    (phong           (%shade-phong scene dx dy dz px py pz nx ny nz mat))
    (blinn-phong     (%shade-blinn-phong scene dx dy dz px py pz nx ny nz mat))
    (normal-as-color (%shade-normal-as-color nx ny nz))))

(defun shade (shader scene ray hit)
  "The COLOR of HIT (a world-space ray-surface intersection) under SHADER, given
the enclosing SCENE and incoming RAY.  The allocating convenience face of
%SHADE, which the renderer calls directly.  RAY may be NIL for a shader that
ignores the view direction (LAMBERTIAN, NORMAL-AS-COLOR)."
  (with-vec3 (dx dy dz) (if ray (ray-direction ray) +black+)
    (with-vec3 (px py pz) (hit-point hit)
      (with-vec3 (nx ny nz) (hit-normal hit)
        (multiple-value-bind (r g b)
            (%shade shader scene dx dy dz px py pz nx ny nz (hit-material hit))
          (color r g b))))))
