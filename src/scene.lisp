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

(defstruct (scene (:constructor %make-scene) (:conc-name scene-))
  (camera     nil :type (or null camera))
  (shapes     nil :type list)   ; every SHAPE, tested directly (no BVH yet)
  (lights     nil :type list)   ; LIGHT instances
  ;; Environmental ambient light reaching every surface from every direction —
  ;; a non-physical stand-in for indirect bounce light.  A shader multiplies it
  ;; by the surface albedo and adds it as a floor.  Defaults to black (none).
  (ambient    +black+ :type vec3)
  (sky-bottom +default-sky-bottom+ :type vec3)
  (sky-top    +default-sky-top+    :type vec3))

(defun scene (camera shapes lights &key (ambient +black+)
                                        (sky-bottom +default-sky-bottom+)
                                        (sky-top +default-sky-top+))
  "A scene viewed through CAMERA, containing SHAPES lit by LIGHTS.  AMBIENT is
the environmental floor light; SKY-BOTTOM/SKY-TOP are the background gradient
endpoints (pass the same color twice for a flat background)."
  (%make-scene :camera camera :shapes shapes :lights lights
               :ambient ambient :sky-bottom sky-bottom :sky-top sky-top))

(defun scene-intersect (scene ray)
  "The closest forward hit of RAY against any shape in SCENE, or NIL on a full
miss.  Flat loop over every shape (no acceleration structure yet)."
  (let ((closest nil))
    (dolist (shape (scene-shapes scene) closest)
      (let ((hit (shape-intersect shape ray)))
        (when (and hit (or (null closest) (< (hit-tt hit) (hit-tt closest))))
          (setf closest hit))))))

(defun scene-occluded (scene ray t-min t-max)
  "True when ANY shape in SCENE intersects RAY at a parameter t in
(T-MIN, T-MAX).  Used for shadow rays: we only care that something blocks the
light, not which shape, so we stop at the first occluder."
  (dolist (shape (scene-shapes scene) nil)
    (when (shape-occluded shape ray t-min t-max)
      (return t))))
