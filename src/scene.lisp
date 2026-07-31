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

(defun scene-intersect (scene ray)
  "The closest forward hit of RAY against any shape in SCENE, or NIL on a full
miss.  Flat loop over every shape (no acceleration structure yet).

Compares shapes on their cheap LOCAL-HITs and only lifts the winner up to a
world-space HIT (SHAPE-FINISH-HIT) — so the losing shapes never pay for the
world point/normal transforms and the HIT allocation."
  (let ((best-shape nil)
        (best-lh    nil))
    (dolist (shape (scene-shapes scene))
      (let ((lh (shape-hit-local shape ray)))
        (when (and lh (or (null best-lh)
                          (< (local-hit-tt lh) (local-hit-tt best-lh))))
          (setf best-shape shape
                best-lh    lh))))
    (when best-lh
      (shape-finish-hit best-shape best-lh))))

(defun scene-occluded (scene ray t-min t-max)
  "True when ANY shape in SCENE intersects RAY at a parameter t in
(T-MIN, T-MAX).  Used for shadow rays: we only care that something blocks the
light, not which shape, so we stop at the first occluder."
  (dolist (shape (scene-shapes scene) nil)
    (when (shape-occluded shape ray t-min t-max)
      (return t))))
