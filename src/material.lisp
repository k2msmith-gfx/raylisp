;;;; src/material.lisp
;;;;
;;;; Surface material — the per-shape "looks like" bundle that shaders consume.
;;;; Mirrors the core of ~/devel/ray/src/material.rs.
;;;;
;;;; Minimal for now: a diffuse ALBEDO, a SPECULAR color + SHININESS (carried
;;;; for a future Phong/Blinn-Phong shader), and a SHADER selecting the local
;;;; shading model.  The reflectivity / transparency / ior / abbe fields from
;;;; the Rust material belong with the recursive reflection/refraction
;;;; integrator, which is a later increment; they're omitted here.
;;;;
;;;; The SHADER slot defaults to NIL meaning "the renderer's default shader"
;;;; (Lambertian).  Storing NIL rather than the +LAMBERTIAN+ instance keeps
;;;; this file free of any reference to shader.lisp, which in turn lets the
;;;; shader's methods reference MATERIAL-ALBEDO without a circular load
;;;; dependency.  RADIANCE resolves NIL to +LAMBERTIAN+ at shade time.

(in-package #:raylisp)

(defstruct (material (:constructor %make-material) (:conc-name material-))
  ;; Diffuse reflectance under white light, per channel in [0, 1].
  (albedo    (color 1.0f0 1.0f0 1.0f0) :type vec3)
  ;; Specular highlight color — consulted only by specular-aware shaders.
  (specular  (color 0.5f0 0.5f0 0.5f0) :type vec3)
  ;; Phong exponent ("shininess"); higher = tighter highlight.
  (shininess 32.0f0 :type single-float)
  ;; Local shading model; NIL => the renderer's default (Lambertian).
  (shader    nil))

(defun material (albedo &key (specular (color 0.5f0 0.5f0 0.5f0))
                             (shininess 32.0f0)
                             shader)
  "A matte material with diffuse ALBEDO (and a modest neutral specular so it
reads as plastic under a specular-aware shader).  SHADER selects the local
shading model; NIL (the default) means Lambertian."
  (%make-material :albedo albedo :specular specular
                  :shininess shininess :shader shader))
