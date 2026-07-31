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
(defparameter +shadow-t-min+ 1e-3
  "Near cutoff for shadow rays, to avoid self-shadowing at the hit point.")

(defclass shader ()
  ()
  (:documentation "Decides the color of a ray-surface hit."))

(defgeneric shade (shader scene ray hit)
  (:documentation
   "The COLOR of HIT (a world-space ray-surface intersection) under SHADER,
given the enclosing SCENE and the incoming RAY."))

;;; --- NORMAL-AS-COLOR: debug visualization ---------------------------------

(defclass normal-as-color (shader)
  ()
  (:documentation
   "Debug shader: maps the world-space normal into RGB by sending each
component from [-1, 1] into [0, 1].  Ignores lights.  A reliable canary for
'is the intersection geometry right?'"))

(defvar +normal-as-color+ (make-instance 'normal-as-color)
  "Shared stateless NORMAL-AS-COLOR instance.")

(defmethod shade ((s normal-as-color) scene ray hit)
  (declare (ignore scene ray))
  ;; 0.5 * (N + 1)
  (v* (v+ (hit-normal hit) (vec3 1.0f0 1.0f0 1.0f0)) 0.5f0))

;;; --- LAMBERTIAN: cosine-weighted diffuse ----------------------------------

(defclass lambertian (shader)
  ()
  (:documentation
   "Lambertian diffuse over every light: for each light reaching the surface,
add albedo * intensity * max(0, N.L), plus a non-physical ambient floor
(scene ambient * albedo) that lifts deep shadows off pure black.  Fires a
shadow ray per light and drops occluded ones; back-face culls first."))

(defvar +lambertian+ (make-instance 'lambertian)
  "Shared stateless LAMBERTIAN instance — the default shading model.")

(defmethod shade ((s lambertian) scene ray hit)
  (declare (ignore ray))
  (let* ((mat    (hit-material hit))
         (albedo (material-albedo mat))
         (point  (hit-point hit))
         (normal (hit-normal hit))
         ;; Ambient floor — environmental light * this surface's albedo.
         ;; Zero when the scene has no ambient, so it's a no-op by default.
         (color  (vmul (scene-ambient scene) albedo)))
    (dolist (light (scene-lights scene))
      (let* ((to-light-vec (v- (light-position light) point))
             (to-light-dir (normalize to-light-vec))
             (cos-theta    (dot normal to-light-dir)))
        ;; Back-face cull before the (expensive) shadow query: a surface
        ;; already facing away from this light contributes nothing.
        (when (> cos-theta 0.0f0)
          (let ((intensity (light-intensity light point)))
            ;; Likewise skip the shadow query if the light's own falloff has
            ;; already zeroed this point out (matters for future spotlights).
            (unless (color-zero-p intensity)
              ;; Shadow ray with the UN-normalized direction (light - P): the
              ;; light lands at exactly t = 1, so t-max = 1 rejects occluders
              ;; that are actually beyond the light.
              (let ((shadow-ray (ray point to-light-vec)))
                (unless (scene-occluded scene shadow-ray +shadow-t-min+ 1.0f0)
                  ;; color += albedo * intensity * cos-theta
                  (setf color (v+ color
                                  (v* (vmul albedo intensity) cos-theta))))))))))
    color))
