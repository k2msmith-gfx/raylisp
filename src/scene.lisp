;;;; src/scene.lisp
;;;;
;;;; The scene: a camera plus everything it can see.  Mirrors the core of
;;;; ~/devel/ray/src/scene.rs, minus the BVH.
;;;;
;;;; The Rust scene splits shapes into a BVH (finite bounds) and a flat list
;;;; (infinite shapes), for accelerated traversal.  Here we keep ALL shapes in
;;;; one flat list and test every ray against every shape — O(n) per ray, but
;;;; correct and simple.  A BVH is a later increment; when it lands, this is
;;;; where the finite/infinite split (using SHAPE-INFINITE-P) will live.

(in-package #:raylisp)

;; The original hardcoded sky palette, kept as defaults so a scene that doesn't
;; override the sky renders with the dusk gradient of the FILM gradient test.
(defparameter +default-sky-bottom+ (color 0.4f0 0.5f0 0.7f0)
  "Sky color at the horizon (ray direction y = -1).")
(defparameter +default-sky-top+ (color 0.08f0 0.18f0 0.5f0)
  "Sky color at the zenith (ray direction y = +1).")

(defconstant +default-max-depth+ 8
  "Default recursion cap for RADIANCE's reflection/refraction bounces.  Not
tunable-away: two facing mirrors would otherwise reflect each other forever.")

(defstruct (scene (:constructor %make-scene) (:conc-name scene-))
  (camera     nil :type (or null camera))
  (shapes     nil :type list)   ; every SHAPE, tested directly (no BVH yet)
  (lights     nil :type list)   ; LIGHT instances
  ;; Environmental ambient light reaching every surface from every direction —
  ;; a non-physical stand-in for indirect bounce light.  A shader multiplies it
  ;; by the surface albedo and adds it as a floor.  Defaults to black (none).
  (ambient    +black+ :type vec3)
  (sky-bottom +default-sky-bottom+ :type vec3)
  (sky-top    +default-sky-top+    :type vec3)
  ;; Recursion cap for RADIANCE's mirror/refraction bounces.
  (max-depth  +default-max-depth+ :type (integer 0)))

(defun scene (camera shapes lights &key (ambient +black+)
                                        (sky-bottom +default-sky-bottom+)
                                        (sky-top +default-sky-top+)
                                        (max-depth +default-max-depth+))
  "A scene viewed through CAMERA, containing SHAPES lit by LIGHTS.  AMBIENT is
the environmental floor light; SKY-BOTTOM/SKY-TOP are the background gradient
endpoints (pass the same color twice for a flat background).  MAX-DEPTH caps
the reflection/refraction recursion in RADIANCE."
  (%make-scene :camera camera :shapes shapes :lights lights
               :ambient ambient :sky-bottom sky-bottom :sky-top sky-top
               :max-depth max-depth))

;;; Both scene queries are inline: each has few call sites (%RADIANCE for the
;;; closest hit, the lit shaders for occlusion), and inlined they take the ray
;;; and return the hit in float registers, where a full call passes all but the
;;; first few arguments through memory.
(declaim (inline %scene-hit %scene-occluded))
(declaim (ftype (function (t single-float single-float single-float
                             single-float single-float single-float)
                          (values t single-float
                                  single-float single-float single-float
                                  single-float single-float single-float
                                  &optional))
                %scene-hit))
(defun %scene-hit (scene ox oy oz dx dy dz)
  "The closest forward hit of the ray with origin (OX OY OZ) and direction
(DX DY DZ) against any shape in SCENE, as scalars:
(VALUES SHAPE TT PX PY PZ NX NY NZ) in world space, SHAPE being NIL on a full
miss.  Flat loop over every shape (no acceleration structure yet).  Allocates
nothing: the running best is seven float locals, not a hit record.

Compares shapes on their local hits and only lifts the winner up to world space
(%SHAPE-FINISH-HIT), so the losing shapes never pay for those transforms."
  (let ((best-shape nil)
        (best-tt 0.0f0)
        (bpx 0.0f0) (bpy 0.0f0) (bpz 0.0f0)
        (bnx 0.0f0) (bny 0.0f0) (bnz 0.0f0))
    (declare (type single-float best-tt bpx bpy bpz bnx bny bnz))
    ;; The ray arrives as six floats, so no shape reads it from memory.
    (dolist (shape (scene-shapes scene))
      (multiple-value-bind (tt px py pz nx ny nz)
          (%shape-hit-local shape ox oy oz dx dy dz)
        (when (and (> tt 0.0f0)
                   (or (null best-shape) (< tt best-tt)))
          (setf best-shape shape
                best-tt tt
                bpx px bpy py bpz pz
                bnx nx bny ny bnz nz))))
    (if best-shape
        (multiple-value-bind (px py pz nx ny nz)
            (%shape-finish-hit best-shape bpx bpy bpz bnx bny bnz)
          (values best-shape best-tt px py pz nx ny nz))
        (values nil 0.0f0 0.0f0 0.0f0 0.0f0 0.0f0 0.0f0 0.0f0))))

(defun scene-intersect (scene ray)
  "The closest forward hit of RAY against any shape in SCENE as a world-space
HIT, or NIL on a full miss.  The allocating convenience face of %SCENE-HIT."
  (multiple-value-bind (shape tt px py pz nx ny nz)
      (with-ray-components (ox oy oz dx dy dz) ray
        (%scene-hit scene ox oy oz dx dy dz))
    (when shape
      (hit tt (vec3 px py pz) (vec3 nx ny nz) (shape-material shape)))))

(declaim (ftype (function (t single-float single-float single-float
                             single-float single-float single-float
                             single-float single-float)
                          boolean)
                %scene-occluded))
(defun %scene-occluded (scene ox oy oz dx dy dz t-min t-max)
  "True when ANY shape in SCENE meets the ray with origin (OX OY OZ) and
direction (DX DY DZ) at a parameter t in (T-MIN, T-MAX).  Used for shadow rays:
we only care that something blocks the light, not which shape, so we stop at
the first occluder."
  (dolist (shape (scene-shapes scene) nil)
    (when (%shape-occluded shape ox oy oz dx dy dz t-min t-max)
      (return t))))

(declaim (ftype (function (scene ray single-float single-float) boolean)
                scene-occluded))
(defun scene-occluded (scene ray t-min t-max)
  "True when ANY shape in SCENE intersects RAY at a parameter t in
(T-MIN, T-MAX).  The ray-taking face of %SCENE-OCCLUDED."
  (with-ray-components (ox oy oz dx dy dz) ray
    (%scene-occluded scene ox oy oz dx dy dz t-min t-max)))
