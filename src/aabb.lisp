;;;; src/aabb.lisp
;;;;
;;;; An axis-aligned bounding box.  Mirrors ~/devel/ray/src/geometry/aabb.rs —
;;;; the BVH acceleration primitive.  For now the raytracer only leans on the
;;;; construction/query side of it (corners, transformed, from-points) to give
;;;; each SHAPE a world-space bound; the union/centroid/surface-area helpers are
;;;; ported ahead of the BVH build that will consume them, matching the Rust.
;;;;
;;;; SBCL note: AABB-HIT does IEEE slab arithmetic that deliberately produces
;;;; infinities and NaNs (axis-parallel rays divide by a zero direction
;;;; component).  glam/Rust get this for free; here we mask SBCL's float traps
;;;; over that arithmetic and discard NaNs the way `f32::min`/`max` do.

(in-package #:raylisp)

(defstruct (aabb (:constructor aabb (min max))
                 (:conc-name aabb-))
  (min (vec3 0.0f0 0.0f0 0.0f0) :type vec3)
  (max (vec3 0.0f0 0.0f0 0.0f0) :type vec3))

;;; --- component-wise vec3 min/max ------------------------------------------
;;; Local helpers (glam's Vec3::min/max); kept private to the aabb module since
;;; that's the only place bounds arithmetic needs them.

(defun vmin (a b)
  "Component-wise minimum of vec3s A and B."
  (vec3 (min (vec3-x a) (vec3-x b))
        (min (vec3-y a) (vec3-y b))
        (min (vec3-z a) (vec3-z b))))

(defun vmax (a b)
  "Component-wise maximum of vec3s A and B."
  (vec3 (max (vec3-x a) (vec3-x b))
        (max (vec3-y a) (vec3-y b))
        (max (vec3-z a) (vec3-z b))))

(defun aabb-empty ()
  "The identity element for AABB-UNION: an inside-out box (min > max on every
axis) so that unioning it with any real box returns that box unchanged.  A
zero-sized box at the origin would instead drag every union toward (0,0,0)."
  (aabb (vec3 most-positive-single-float
              most-positive-single-float
              most-positive-single-float)
        (vec3 most-negative-single-float
              most-negative-single-float
              most-negative-single-float)))

(defun aabb-contains (box point)
  "True when POINT lies within BOX, boundary inclusive."
  (let ((mn (aabb-min box)) (mx (aabb-max box)))
    (and (>= (vec3-x point) (vec3-x mn)) (<= (vec3-x point) (vec3-x mx))
         (>= (vec3-y point) (vec3-y mn)) (<= (vec3-y point) (vec3-y mx))
         (>= (vec3-z point) (vec3-z mn)) (<= (vec3-z point) (vec3-z mx)))))

(defun aabb-corners (box)
  "The eight corner points of BOX, as a list of vec3s."
  (let* ((mn (aabb-min box)) (mx (aabb-max box))
         (x0 (vec3-x mn)) (y0 (vec3-y mn)) (z0 (vec3-z mn))
         (x1 (vec3-x mx)) (y1 (vec3-y mx)) (z1 (vec3-z mx)))
    (list (vec3 x0 y0 z0) (vec3 x1 y0 z0)
          (vec3 x0 y1 z0) (vec3 x1 y1 z0)
          (vec3 x0 y0 z1) (vec3 x1 y0 z1)
          (vec3 x0 y1 z1) (vec3 x1 y1 z1))))

(defun aabb-from-points (points)
  "The tightest AABB containing every vec3 in the list POINTS."
  (let ((mn (vec3 most-positive-single-float
                  most-positive-single-float
                  most-positive-single-float))
        (mx (vec3 most-negative-single-float
                  most-negative-single-float
                  most-negative-single-float)))
    (dolist (p points)
      (setf mn (vmin mn p)
            mx (vmax mx p)))
    (aabb mn mx)))

(defun aabb-transformed (box m)
  "BOX transformed by matrix M.  We recompute min/max from all eight
transformed corners rather than transforming min/max directly: under rotation
or shear the original min/max corners no longer map to the new extremes."
  (aabb-from-points (mapcar (lambda (c) (transform-point m c))
                            (aabb-corners box))))

(defun aabb-union (a b)
  "The smallest box containing both A and B."
  (aabb (vmin (aabb-min a) (aabb-min b))
        (vmax (aabb-max a) (aabb-max b))))

(defun aabb-centroid (box)
  "The midpoint (min + max) * 0.5 of BOX."
  (v* (v+ (aabb-min box) (aabb-max box)) 0.5f0))

(defun aabb-surface-area (box)
  "The total surface area of BOX."
  (let* ((e (v- (aabb-max box) (aabb-min box)))
         (ex (vec3-x e)) (ey (vec3-y e)) (ez (vec3-z e)))
    (* 2.0f0 (+ (* ex ey) (* ex ez) (* ey ez)))))

(defun aabb-hit (box ray t-min t-max)
  "True when RAY intersects BOX within the parameter range (T-MIN, T-MAX).

The classic slab test: clip the ray against each axis's pair of parallel
planes, intersecting the surviving t-interval.  If it ever empties, there's no
hit.  Axis-parallel rays make `1 / direction` infinite and, on the exact
boundary, `0 * inf` a NaN; we mask SBCL's float traps and discard NaNs (as
`f32::max`/`min` do) so those cases fall through to the other axes' constraints
instead of erroring."
  (declare (type aabb box) (type ray ray)
           (type single-float t-min t-max))
  (sb-int:with-float-traps-masked (:invalid :divide-by-zero :overflow)
    (let ((mn (aabb-min box)) (mx (aabb-max box))
          (o (ray-origin ray)) (d (ray-direction ray)))
      (flet ((comp (v axis)
               (ecase axis (0 (vec3-x v)) (1 (vec3-y v)) (2 (vec3-z v))))
             ;; NaN-discarding max/min: return the other operand when one is
             ;; NaN, matching Rust's `f32::max`/`f32::min`.
             (fmax (a b) (cond ((sb-ext:float-nan-p a) b)
                               ((sb-ext:float-nan-p b) a)
                               (t (max a b))))
             (fmin (a b) (cond ((sb-ext:float-nan-p a) b)
                               ((sb-ext:float-nan-p b) a)
                               (t (min a b)))))
        (dotimes (axis 3 t)
          (let* ((inv-d (/ 1.0f0 (comp d axis)))
                 (t0 (* (- (comp mn axis) (comp o axis)) inv-d))
                 (t1 (* (- (comp mx axis) (comp o axis)) inv-d)))
            (when (< inv-d 0.0f0)
              (rotatef t0 t1))
            (setf t-min (fmax t0 t-min)
                  t-max (fmin t1 t-max))
            (when (<= t-max t-min)
              (return nil))))))))
