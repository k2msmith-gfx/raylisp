;;;; src/rect.lisp
;;;;
;;;; Ray-vs-bounded-rectangle intersection.  Mirrors ~/devel/ray/src/geometry/rect.rs.
;;;;
;;;; RECT is the canonical unit square: x, z in [-1, 1] at y = 0, facing +Y —
;;;; the bounded counterpart to PLANE's infinite xz-plane.  Concrete rectangles
;;;; (other sizes, positions, orientations) come from wrapping +RECT+ in a SHAPE
;;;; with a transform, same as SPHERE and PLANE.

(in-package #:raylisp)

;; Half the local-space thickness given to the otherwise-flat y = 0 slab for
;; LOCAL-BOUNDS.  A truly zero-thickness AABB makes AABB-HIT's slab test reject
;; every ray on the y axis (collapsing t-min/t-max), making RECT invisible to a
;; BVH.  Small enough to be visually meaningless once transformed to world space.
(defparameter +rect-bounds-thickness+ 1e-4
  "Half-thickness of RECT's local bounding box on the flat y axis.")

(defstruct (rect (:constructor make-rect))
  "The canonical unit square: x, z in [-1, 1], y = 0, normal +Y (stateless).")

(defvar +rect+ (make-rect)
  "The shared unit-square instance — RECT has no per-instance state.")

;; One-sided in the same sense as PLANE: the returned normal is always +Y,
;; regardless of which side the ray approaches from.
(declaim (inline %rect-hit))
(defun %rect-hit (ray)
  ;; Scalar kernel — (VALUES TT NX NY NZ), TT <= 0 on a miss (see geometry.lisp).
  (let* ((o (ray-origin ray))
         (d (ray-direction ray))
         (dy (vec3-y d)))
    ;; Same t as PLANE — the square lives in the same y = 0 plane.
    (if (>= (abs dy) 1e-6)
        (let ((tt (/ (- (vec3-y o)) dy)))
          ;; Hit the infinite plane; keep it only if inside the unit square.
          (if (and (> tt 0.0f0)
                   (<= (abs (+ (vec3-x o) (* (vec3-x d) tt))) 1.0f0)
                   (<= (abs (+ (vec3-z o) (* (vec3-z d) tt))) 1.0f0))
              (values tt 0.0f0 1.0f0 0.0f0)
              (%miss)))
        (%miss))))

(declaim (inline %rect-occluded-local))
(defun %rect-occluded-local (ray t-min t-max)
  (declare (type single-float t-min t-max))
  (with-ray-components (ox oy oz dx dy dz) ray
    (when (>= (abs dy) 1e-6)
      (let ((tt (/ (- oy) dy)))
        (and (> tt t-min) (< tt t-max)
             (<= (abs (+ ox (* dx tt))) 1.0f0)
             (<= (abs (+ oz (* dz tt))) 1.0f0))))))

(defun %rect-local-bounds ()
  (aabb (vec3 -1.0f0 (- +rect-bounds-thickness+) -1.0f0)
        (vec3  1.0f0    +rect-bounds-thickness+   1.0f0)))
