;;;; src/material.lisp
;;;;
;;;; Surface material — the per-shape "looks like" bundle that shaders consume.
;;;; Mirrors the core of ~/devel/ray/src/material.rs.
;;;;
;;;; A diffuse ALBEDO, a SPECULAR color + SHININESS (carried for a future
;;;; Phong/Blinn-Phong shader), a SHADER selecting the local shading model, and
;;;; the recursive-integrator fields consumed by RADIANCE: REFLECTIVITY (mirror
;;;; strength), TRANSPARENCY (refraction strength), IOR (index of refraction),
;;;; and an optional ABBE-NUMBER (chromatic dispersion).  REFLECTIVITY and
;;;; TRANSPARENCY default to black (a plain opaque matte surface), so a material
;;;; built with just an albedo behaves exactly as before.
;;;;
;;;; The SHADER slot defaults to NIL meaning "the renderer's default shader"
;;;; (Lambertian).  Storing NIL rather than the +LAMBERTIAN+ instance keeps
;;;; this file free of any reference to the shaders, which in turn lets the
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
  ;; Mirror-reflection strength per channel, lerped in by RADIANCE.  Black =
  ;; no reflection (matte).
  (reflectivity +black+ :type vec3)
  ;; Refraction strength per channel, lerped in by RADIANCE.  Black = opaque.
  (transparency +black+ :type vec3)
  ;; Index of refraction relative to air, used when TRANSPARENCY is nonzero.
  ;; 1.5 (typical glass) by default; also the reference IOR when ABBE-NUMBER
  ;; drives dispersion.
  (ior 1.5f0 :type single-float)
  ;; Abbe number (V = (n_d - 1) / (n_F - n_C)); lower = more chromatic
  ;; dispersion.  NIL disables dispersion (one IOR for every channel).
  (abbe-number nil :type (or null single-float))
  ;; Local shading model; NIL => the renderer's default (Lambertian).
  (shader    nil))

(defun material (albedo &key (specular (color 0.5f0 0.5f0 0.5f0))
                             (shininess 32.0f0)
                             (reflectivity +black+)
                             (transparency +black+)
                             (ior 1.5f0)
                             abbe-number
                             shader)
  "A matte material with diffuse ALBEDO (and a modest neutral specular so it
reads as plastic under a specular-aware shader).  SHADER selects the local
shading model; NIL (the default) means Lambertian.  REFLECTIVITY and
TRANSPARENCY (both black by default) drive the recursive mirror/refraction
terms in RADIANCE; IOR and the optional ABBE-NUMBER shape refraction."
  (%make-material :albedo albedo :specular specular :shininess shininess
                  :reflectivity reflectivity :transparency transparency
                  :ior ior :abbe-number abbe-number :shader shader))
