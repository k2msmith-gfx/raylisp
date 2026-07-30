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

(defclass sphere (geometry)
  ()
  (:documentation "The canonical unit sphere: radius 1, centered at the origin."))

(defvar +sphere+ (make-instance 'sphere)
  "The shared unit-sphere instance — SPHERE has no per-instance state.")

(defmethod intersect-local ((g sphere) ray)
  ;; Solve |O + t D|^2 = 1 for t.  With the "halved b" form, a = D.D,
  ;; h = O.D, c = O.O - 1, and t = (-h +/- sqrt(h^2 - a c)) / a.
  (let* ((o (ray-origin ray))
         (d (ray-direction ray))
         (a (dot d d))
         (h (dot o d))
         (c (- (dot o o) 1.0f0))
         (disc (- (* h h) (* a c))))
    (when (>= disc 0.0f0)
      (let ((sqrt-disc (sqrt disc)))
        ;; Near root first; fall back to the far root when the near one is
        ;; behind the origin (the "ray starts inside the sphere" case).
        (let ((tt (/ (- (- h) sqrt-disc) a)))
          (when (<= tt 0.0f0)
            (setf tt (/ (+ (- h) sqrt-disc) a)))
          (when (> tt 0.0f0)
            (let ((point (v+ o (v* d tt))))
              ;; On a unit sphere at the origin the outward normal at surface
              ;; point P is just P — already unit length.
              (local-hit tt point point))))))))

(defmethod occluded-local ((g sphere) ray t-min t-max)
  ;; Same quadratic as INTERSECT-LOCAL, but we never build a LOCAL-HIT and we
  ;; check both roots, short-circuiting on the first one in range (handles
  ;; self-shadowing through the back face).
  (let* ((o (ray-origin ray))
         (d (ray-direction ray))
         (a (dot d d))
         (h (dot o d))
         (c (- (dot o o) 1.0f0))
         (disc (- (* h h) (* a c))))
    (when (>= disc 0.0f0)
      (let* ((sqrt-disc (sqrt disc))
             (t-near (/ (- (- h) sqrt-disc) a)))
        (if (and (> t-near t-min) (< t-near t-max))
            t
            (let ((t-far (/ (+ (- h) sqrt-disc) a)))
              (and (> t-far t-min) (< t-far t-max))))))))

(defmethod local-bounds ((g sphere))
  ;; The unit sphere's local bounds; SHAPE lifts this to world space.
  (aabb (vec3 -1.0f0 -1.0f0 -1.0f0) (vec3 1.0f0 1.0f0 1.0f0)))
