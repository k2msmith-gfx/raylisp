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

(defstruct (plane (:constructor make-plane))
  "The canonical infinite plane: y = 0, normal facing +Y (stateless).")

(defvar +plane+ (make-plane)
  "The shared infinite-plane instance — PLANE has no per-instance state.")

;; The plane is one-sided in the sense that the returned normal is always +Y,
;; even for rays arriving from below (origin.y < 0).  Lambertian shading then
;; sees such a surface as facing away from any light above — the right result
;; for a viewer who has dropped below a ground plane.
(defvar +plane-up+ (vec3 0.0f0 1.0f0 0.0f0)
  "The plane's constant outward normal, +Y.")

(declaim (inline %plane-hit))
(defun %plane-hit (ox oy oz dx dy dz)
  (declare (type single-float ox oy oz dx dy dz) (ignorable ox oy oz dx dy dz))
  ;; Scalar kernel — (VALUES TT NX NY NZ), TT <= 0 on a miss (see geometry.lisp).
  ;; Ray parallel to the plane -> no useful intersection.
  (if (>= (abs dy) 1e-6)
      (let ((tt (/ (- oy) dy)))
        ;; Reject intersections at or behind the ray origin.
        (if (> tt 0.0f0)
            (values tt 0.0f0 1.0f0 0.0f0)
            (%miss)))
      (%miss)))

(declaim (inline %plane-occluded-local))
(defun %plane-occluded-local (ox oy oz dx dy dz t-min t-max)
  (declare (type single-float ox oy oz dx dy dz) (ignorable ox oy oz dx dy dz))
  (declare (type single-float t-min t-max))
  ;; Plane intersection is already O(1) — a single divide; occlusion just skips
  ;; building the LOCAL-HIT.
  (when (>= (abs dy) 1e-6)
    (let ((tt (/ (- oy) dy)))
      (and (> tt t-min) (< tt t-max)))))

(defun %plane-local-bounds ()
  ;; Unbounded on every axis.  SHAPE never maps these corners (see its bounds
  ;; guard); an infinite plane's world bounds are simply infinite.
  (let ((pos sb-ext:single-float-positive-infinity)
        (neg sb-ext:single-float-negative-infinity))
    (aabb (vec3 neg neg neg) (vec3 pos pos pos))))
