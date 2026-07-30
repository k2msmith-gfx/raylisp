;;;; tests/test-shape.lisp — unit tests for the shape placement layer.
;;;;
;;;; The Rust shape.rs tests use the cuboid primitive, which is a later
;;;; increment here; these cover the same SHAPE machinery — local<->world ray
;;;; and hit transforms, the inverse-transpose normal matrix, and cached
;;;; world-space bounds — using the sphere primitive we already have.

(in-package #:raylisp/test)

(def-suite shape
  :description "shape placement: ray/hit transforms, normals, bounds."
  :in raylisp)

(in-suite shape)

(test sphere-placed-at-origin-hits-front-face
  "A unit sphere at the origin behaves like the local +SPHERE+: a -Z ray hits
   the +Z pole at t=4 (origin z=5), world point (0,0,1), world normal +Z."
  (let* ((s (shape-sphere (vec3 0.0 0.0 0.0) 1.0))
         (h (shape-intersect s (ray (vec3 0.0 0.0 5.0) (vec3 0.0 0.0 -1.0)))))
    (is (not (null h)))
    (is (~= 4.0 (hit-tt h)))
    (is (vec~= (vec3 0.0 0.0 1.0) (hit-point h)))
    (is (vec~= (vec3 0.0 0.0 1.0) (hit-normal h)))))

(test radius-scales-hit-distance
  "A radius-2 sphere at the origin is hit on its +Z surface at z=2, t=3."
  (let* ((s (shape-sphere (vec3 0.0 0.0 0.0) 2.0))
         (h (shape-intersect s (ray (vec3 0.0 0.0 5.0) (vec3 0.0 0.0 -1.0)))))
    (is (not (null h)))
    (is (~= 3.0 (hit-tt h)))
    (is (vec~= (vec3 0.0 0.0 2.0) (hit-point h)))
    (is (vec~= (vec3 0.0 0.0 1.0) (hit-normal h)))))

(test non-uniform-scale-keeps-normal-unit-and-perpendicular
  "An ellipsoid (scale (2,1,1) applied to the unit sphere) hit on its +X face
   at x=2, t=3.  The normal passes through the inverse-transpose normal matrix
   and must come back axis-aligned AND unit length — the property a naive
   'transform the normal like a direction' would break under non-uniform scale."
  (let* ((s (make-shape (mat4-from-scale (vec3 2.0 1.0 1.0)) +sphere+))
         (h (shape-intersect s (ray (vec3 5.0 0.0 0.0) (vec3 -1.0 0.0 0.0)))))
    (is (not (null h)))
    (is (~= 3.0 (hit-tt h)))
    (is (vec~= (vec3 2.0 0.0 0.0) (hit-point h)))
    (is (vec~= (vec3 1.0 0.0 0.0) (hit-normal h)))
    (is (~= 1.0 (vec-length (hit-normal h))))))

(test translated-sphere-is-missed-by-centered-ray
  "A sphere moved off-axis is missed by a ray aimed where it no longer is."
  (let ((s (shape-sphere (vec3 10.0 0.0 0.0) 1.0)))
    (is (null (shape-intersect s (ray (vec3 0.0 0.0 5.0) (vec3 0.0 0.0 -1.0)))))))

(test bounds-track-placement-and-scale
  "World-space bounds of a radius-2 sphere at (1,0,0): [-1,-2,-2]..[3,2,2]."
  (let ((b (shape-bounds (shape-sphere (vec3 1.0 0.0 0.0) 2.0))))
    (is (vec~= (vec3 -1.0 -2.0 -2.0) (aabb-min b)))
    (is (vec~= (vec3 3.0 2.0 2.0) (aabb-max b)))))

(test occluded-tracks-transformed-range
  "OCCLUDED runs in the world ray's parameterization: a radius-2 sphere at the
   origin occludes t in [3,7] along a -Z ray from z=5, but not a nearer cutoff."
  (let ((s (shape-sphere (vec3 0.0 0.0 0.0) 2.0))
        (r (ray (vec3 0.0 0.0 5.0) (vec3 0.0 0.0 -1.0))))
    (is (shape-occluded s r 0.0 +inf+))
    (is (not (shape-occluded s r 0.0 2.0)))))   ; surface starts at t=3

(test material-passes-through-opaquely
  "SHAPE copies whatever opaque material it was given into the HIT unchanged."
  (let* ((s (shape-sphere (vec3 0.0 0.0 0.0) 1.0 :red))
         (h (shape-intersect s (ray (vec3 0.0 0.0 5.0) (vec3 0.0 0.0 -1.0)))))
    (is (eq :red (hit-material h)))))
