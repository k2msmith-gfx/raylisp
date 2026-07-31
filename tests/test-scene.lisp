;;;; tests/test-scene.lisp — unit tests for scene traversal.
;;;;
;;;; Covers the flat closest-hit and any-hit (shadow) queries; when a BVH lands
;;;; these get an accelerated path, but the observable behavior is what's tested.

(in-package #:raylisp/test)

(def-suite scene
  :description "scene closest-hit intersection and shadow-ray occlusion."
  :in raylisp)

(in-suite scene)

(defun test-scene (&rest shapes)
  "A camera-less scene (enough for intersect/occluded) holding SHAPES."
  (scene nil shapes '()))

(test max-depth-defaults-and-overrides
  "The recursion cap defaults to +DEFAULT-MAX-DEPTH+ and can be overridden."
  (is (= +default-max-depth+ (scene-max-depth (scene nil '() '()))))
  (is (= 3 (scene-max-depth (scene nil '() '() :max-depth 3)))))

(test intersect-returns-the-closest-hit
  "Two spheres along the ray; the nearer one wins."
  (let* ((near (shape-sphere (vec3 0.0 0.0 -2.0) 0.5 (material (vec3 1.0 0.0 0.0))))
         (far  (shape-sphere (vec3 0.0 0.0 -5.0) 0.5 (material (vec3 0.0 1.0 0.0))))
         (s    (test-scene far near))          ; deliberately far-first in the list
         (hit  (scene-intersect s (ray (vec3 0.0 0.0 0.0) (vec3 0.0 0.0 -1.0)))))
    (is (not (null hit)))
    ;; nearer sphere's front surface is at z = -1.5, so t = 1.5
    (is (~= 1.5 (hit-tt hit)))
    (is (vec~= (vec3 1.0 0.0 0.0) (material-albedo (hit-material hit))))))

(test intersect-miss-returns-nil
  (let ((s (test-scene (shape-sphere (vec3 0.0 0.0 -2.0) 0.5 (material (vec3 1.0 1.0 1.0))))))
    (is (null (scene-intersect s (ray (vec3 0.0 0.0 0.0) (vec3 0.0 1.0 0.0)))))))

(test occluded-detects-a-blocker-in-range
  "A sphere sits between the origin and a point one unit away at t = 1."
  (let ((s (test-scene (shape-sphere (vec3 0.0 0.0 -2.0) 0.5 (material (vec3 1.0 1.0 1.0))))))
    ;; ray toward (0,0,-4): the sphere (front z=-1.5) is at t=0.375, in (1e-3, 1)
    (is (scene-occluded s (ray (vec3 0.0 0.0 0.0) (vec3 0.0 0.0 -4.0)) 1e-3 1.0))))

(test occluded-is-false-when-nothing-blocks
  (let ((s (test-scene (shape-sphere (vec3 5.0 0.0 -2.0) 0.5 (material (vec3 1.0 1.0 1.0))))))
    (is (not (scene-occluded s (ray (vec3 0.0 0.0 0.0) (vec3 0.0 0.0 -4.0)) 1e-3 1.0)))))

(test occluded-respects-t-max
  "An occluder beyond t-max (past the light) doesn't count."
  (let ((s (test-scene (shape-sphere (vec3 0.0 0.0 -2.0) 0.5 (material (vec3 1.0 1.0 1.0))))))
    ;; front surface at t=0.375 along dir (0,0,-4); a t-max of 0.1 stops short
    (is (not (scene-occluded s (ray (vec3 0.0 0.0 0.0) (vec3 0.0 0.0 -4.0)) 1e-3 0.1)))))
