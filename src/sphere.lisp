;;;; src/sphere.lisp
;;;;
;;;; Ray-vs-unit-sphere intersection.  Mirrors ~/devel/ray/src/geometry/sphere.rs.
;;;;
;;;; SPHERE is the canonical unit sphere: radius 1, centered at the origin.  It
;;;; carries no state, so a single shared instance (+SPHERE+) stands in for the
;;;; Rust unit struct `Sphere`.  Concrete spheres in a scene — other radii,
;;;; positions, ellipsoids — come from wrapping +SPHERE+ in a SHAPE with the
;;;; appropriate transform.

(in-package #:raylisp)

(defstruct (sphere (:constructor make-sphere))
  "The canonical unit sphere: radius 1, centered at the origin (stateless).")

(defvar +sphere+ (make-sphere)
  "The shared unit-sphere instance — SPHERE has no per-instance state.")

(declaim (inline %sphere-hit))
(defun %sphere-hit (ox oy oz dx dy dz)
  (declare (type single-float ox oy oz dx dy dz) (ignorable ox oy oz dx dy dz))
  ;; Scalar kernel — (VALUES TT NX NY NZ), TT <= 0 on a miss (see geometry.lisp).
  ;; Solve |O + t D|^2 = 1 for t.  With the "halved b" form, a = D.D,
  ;; h = O.D, c = O.O - 1, and t = (-h +/- sqrt(h^2 - a c)) / a.
  (let* ((a (+ (* dx dx) (* dy dy) (* dz dz)))          ; D.D
         (h (+ (* ox dx) (* oy dy) (* oz dz)))          ; O.D
         (c (- (+ (* ox ox) (* oy oy) (* oz oz)) 1.0f0)) ; O.O - 1
         (disc (- (* h h) (* a c))))
    (if (>= disc 0.0f0)
        (let ((sqrt-disc (sqrt disc)))
          ;; Near root first; fall back to the far root when the near one is
          ;; behind the origin (the "ray starts inside the sphere" case).
          (let ((tt (/ (- (- h) sqrt-disc) a)))
            (when (<= tt 0.0f0)
              (setf tt (/ (+ (- h) sqrt-disc) a)))
            (if (> tt 0.0f0)
                ;; On a unit sphere at the origin the outward normal at
                ;; surface point P is just P — already unit length.
                (values tt
                        (+ ox (* dx tt))
                        (+ oy (* dy tt))
                        (+ oz (* dz tt)))
                (%miss))))
        (%miss))))

(declaim (inline %sphere-occluded-local))
(defun %sphere-occluded-local (ox oy oz dx dy dz t-min t-max)
  (declare (type single-float ox oy oz dx dy dz) (ignorable ox oy oz dx dy dz))
  (declare (type single-float t-min t-max))
  ;; Same quadratic as INTERSECT-LOCAL, but we never build a LOCAL-HIT and we
  ;; check both roots, short-circuiting on the first one in range (handles
  ;; self-shadowing through the back face).
  (let* ((a (+ (* dx dx) (* dy dy) (* dz dz)))
         (h (+ (* ox dx) (* oy dy) (* oz dz)))
         (c (- (+ (* ox ox) (* oy oy) (* oz oz)) 1.0f0))
         (disc (- (* h h) (* a c))))
    (when (>= disc 0.0f0)
      (let* ((sqrt-disc (sqrt disc))
             (t-near (/ (- (- h) sqrt-disc) a)))
        (if (and (> t-near t-min) (< t-near t-max))
            t
            (let ((t-far (/ (+ (- h) sqrt-disc) a)))
              (and (> t-far t-min) (< t-far t-max))))))))

(defun %sphere-local-bounds ()
  ;; The unit sphere's local bounds; SHAPE lifts this to world space.
  (aabb (vec3 -1.0f0 -1.0f0 -1.0f0) (vec3 1.0f0 1.0f0 1.0f0)))
