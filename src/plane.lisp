;;;; src/plane.lisp
;;;;
;;;; Ray-vs-infinite-plane intersection.  Mirrors ~/devel/ray/src/geometry/plane.rs.
;;;;
;;;; PLANE is the canonical xz-plane (y = 0) with its surface facing +Y.  A
;;;; single shared +PLANE+ instance stands in for the Rust unit struct `Plane`;
;;;; tilted, translated, or otherwise placed planes come from wrapping it in a
;;;; SHAPE with the appropriate transform.
;;;;
;;;; It is the first INFINITE geometry: LOCAL-BOUNDS is unbounded and
;;;; IS-INFINITE-P is true, so SHAPE keeps it out of any BVH and tests it
;;;; directly (see the bounds guard in shape.lisp).

(in-package #:raylisp)

(defclass plane (geometry)
  ()
  (:documentation "The canonical infinite plane: y = 0, normal facing +Y."))

(defvar +plane+ (make-instance 'plane)
  "The shared infinite-plane instance — PLANE has no per-instance state.")

;; The plane is one-sided in the sense that the returned normal is always +Y,
;; even for rays arriving from below (origin.y < 0).  Lambertian shading then
;; sees such a surface as facing away from any light above — the right result
;; for a viewer who has dropped below a ground plane.
(defvar +plane-up+ (vec3 0.0f0 1.0f0 0.0f0)
  "The plane's constant outward normal, +Y.")

(defmethod intersect-local ((g plane) ray)
  (let* ((o (ray-origin ray))
         (d (ray-direction ray))
         (dy (vec3-y d)))
    ;; Ray parallel to the plane -> no useful intersection.
    (when (>= (abs dy) 1e-6)
      (let ((tt (/ (- (vec3-y o)) dy)))
        ;; Reject intersections at or behind the ray origin.
        (when (> tt 0.0f0)
          (local-hit tt (v+ o (v* d tt)) +plane-up+))))))

(defmethod occluded-local ((g plane) ray t-min t-max)
  ;; Plane intersection is already O(1) — a single divide; occlusion just skips
  ;; building the LOCAL-HIT.
  (let ((dy (vec3-y (ray-direction ray))))
    (when (>= (abs dy) 1e-6)
      (let ((tt (/ (- (vec3-y (ray-origin ray))) dy)))
        (and (> tt t-min) (< tt t-max))))))

(defmethod local-bounds ((g plane))
  ;; Unbounded on every axis.  SHAPE never maps these corners (see its bounds
  ;; guard); an infinite plane's world bounds are simply infinite.
  (let ((pos sb-ext:single-float-positive-infinity)
        (neg sb-ext:single-float-negative-infinity))
    (aabb (vec3 neg neg neg) (vec3 pos pos pos))))

(defmethod is-infinite-p ((g plane)) t)
