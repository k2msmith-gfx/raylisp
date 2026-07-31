;;;; src/scenes.lisp
;;;;
;;;; The built-in demo scene — a faithful port of ~/devel/ray/src/scenes.rs
;;;; `demo_scene`, the single source of truth the Rust binary renders.  Kept
;;;; identical so the two implementations can be compared pixel-for-pixel and
;;;; on render time.
;;;;
;;;; Five spheres across the view, each a different shading model; a mostly
;;;; transparent glass sphere (with an orange backdrop sphere behind it) and a
;;;; near-perfect mirror demonstrate the recursive integrator; a bounded RECT
;;;; backdrop and a rotated CUBOID exercise the new geometries; three lights
;;;; (two point + one spot) light it.
;;;;
;;;; The two rotations in the Rust scene are single-axis (Rx(90) for the
;;;; backdrop, Ry(30) for the box), so QUAT-FROM-AXIS-ANGLE reproduces
;;;; glam's `from_rotation_x` / `from_euler(XYZ, 0, y, 0)` exactly here.

(in-package #:raylisp)

(defun %deg (d)
  "D degrees in radians, as a single-float."
  (* d (/ (float pi 1.0f0) 180.0f0)))

(defun demo-scene (aspect)
  "Build the demo scene for the given film ASPECT ratio."
  ;; A narrower-than-default 60-degree vfov keeps off-axis objects (the mirror)
  ;; from stretching into ellipses; pulled back along +Z to restore framing.
  (let* ((eye (vec3 0.0f0 0.0f0 1.6f0))
         (cam (camera eye (v+ eye (vec3 0.0f0 0.0f0 -1.0f0))
                      (vec3 0.0f0 1.0f0 0.0f0) 60.0f0 aspect))
         ;; Lambertian (cool blue), leftmost.
         (lambertian-sphere
           (shape-sphere (vec3 -2.45f0 -0.15f0 -2.6f0) 0.35f0
                         (material (vec3 0.3f0 0.5f0 0.9f0)
                                   :specular (vec3 1.0f0 1.0f0 1.0f0) :shininess 16.0f0
                                   :shader +lambertian+)))
         ;; Phong (warm red), and mostly-transparent dispersive glass: only 10%
         ;; of its own red Phong shading shows through the 1-t weight, the rest
         ;; is the refracted view of PHONG-BACKDROP-SPHERE behind it.
         (phong-sphere
           (shape-sphere (vec3 -1.3f0 0.0f0 -2.1f0) 0.5f0
                         (material (vec3 0.9f0 0.3f0 0.3f0)
                                   :specular (vec3 1.0f0 1.0f0 1.0f0) :shininess 128.0f0
                                   :shader +phong+
                                   :transparency (vec3 0.9f0 0.9f0 0.9f0) :ior 1.5f0
                                   ;; Abbe well below any real material so the
                                   ;; dispersion reads on a sphere at all.
                                   :abbe-number 15.0f0)))
         ;; Sits inside the glass sphere's silhouette from the camera; bright orange.
         (phong-backdrop-sphere
           (shape-sphere (vec3 -1.72f0 0.0f0 -3.31f0) 0.5f0
                         (material (vec3 1.0f0 0.65f0 0.1f0))))
         ;; Mirror: reflectivity near 1, so its own (default Lambertian) direct
         ;; term barely matters next to the reflection.  Dead center on the axis.
         (mirror-sphere
           (shape-sphere (vec3 0.0f0 0.3f0 -2.8f0) 0.8f0
                         (material (vec3 0.05f0 0.05f0 0.05f0)
                                   :reflectivity (vec3 0.9f0 0.9f0 0.9f0))))
         ;; Blinn-Phong (green); its N.H lobe is wider than Phong's R.V, so it
         ;; needs a higher shininess than the Phong sphere to read as tight.
         (blinn-phong-sphere
           (shape-sphere (vec3 1.2f0 -0.1f0 -2.3f0) 0.4f0
                         (material (vec3 0.4f0 0.8f0 0.4f0)
                                   :specular (vec3 1.0f0 1.0f0 1.0f0) :shininess 180.0f0
                                   :shader +blinn-phong+)))
         ;; Debug normal-visualization sphere, rightmost.
         (normal-sphere
           (shape-sphere (vec3 2.5f0 -0.1f0 -2.4f0) 0.4f0
                         (material (vec3 1.0f0 1.0f0 1.0f0) :shader +normal-as-color+)))
         (ground (shape-plane -0.5f0 (material (vec3 0.6f0 0.6f0 0.6f0))))
         ;; Backdrop: the canonical RECT (flat, +Y) stood upright by Rx(90),
         ;; scaled to 6x3 world units at z=-5, its bottom just above the ground.
         (backdrop
           (make-shape (mat4-from-scale-rotation-translation
                        (vec3 3.0f0 1.0f0 1.5f0)
                        (quat-from-axis-angle (vec3 1.0f0 0.0f0 0.0f0) (%deg 90.0f0))
                        (vec3 0.0f0 1.3f0 -5.0f0))
                       +rect+ (material (vec3 0.45f0 0.25f0 0.55f0))))
         ;; A solid CUBOID on the ground, lower-right, turned 30 degrees about Y
         ;; so two faces catch different lights.  Half-extents (0.35,0.25,0.25).
         (foreground-box
           (make-shape (mat4-from-scale-rotation-translation
                        (vec3 0.35f0 0.25f0 0.25f0)
                        (quat-from-axis-angle (vec3 0.0f0 1.0f0 0.0f0) (%deg 30.0f0))
                        (vec3 1.5f0 -0.25f0 -1.3f0))
                       +cuboid+ (material (vec3 0.2f0 0.6f0 0.6f0)
                                          :specular (vec3 1.0f0 1.0f0 1.0f0) :shininess 32.0f0)))
         ;; Cinematic lighting: warm key (upper-right), cool fill (upper-left),
         ;; and a tight cool-blue spot aimed down at the green sphere.
         (key-light  (point-light (vec3 3.0f0 3.0f0 1.0f0) (vec3 1.0f0 0.92f0 0.80f0)))
         (fill-light (point-light (vec3 -2.5f0 1.5f0 0.5f0) (vec3 0.30f0 0.40f0 0.55f0)))
         (spot-light (spot-light (vec3 1.2f0 3.5f0 0.5f0) (vec3 1.2f0 -0.1f0 -2.3f0)
                                 (vec3 0.9f0 0.95f0 1.3f0) 18.0f0 6.0f0)))
    (scene cam
           (list lambertian-sphere phong-sphere phong-backdrop-sphere
                 blinn-phong-sphere mirror-sphere normal-sphere
                 ground backdrop foreground-box)
           (list key-light fill-light spot-light)
           :ambient (vec3 0.1f0 0.1f0 0.1f0))))