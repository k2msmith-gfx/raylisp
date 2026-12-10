;;;; src/ray.lisp
;;;;
;;;; A ray: a half-line P(t) = origin + t * direction.  Mirrors the Rust Ray in
;;;; ~/devel/ray/src/ray.rs — constructor, origin/direction readers, RAY-AT
;;;; (the Rust `eval`), a printed representation (the Rust `Display`), and, in a
;;;; following increment, RAY-TRANSFORM (the Rust `transform`, which needs mat4).
;;;;
;;;;   (ray-at (ray (vec3 0.0 0.0 0.0) (vec3 1.0 0.0 0.0)) 2.0)
;;;;     => #S(VEC3 :X 2.0 :Y 0.0 :Z 0.0)

(in-package #:raylisp)

(declaim (inline ray ray-at))

(defstruct (ray (:constructor ray (origin direction))
                (:conc-name ray-))
  (origin    (vec3 0.0f0 0.0f0 0.0f0) :type vec3)
  (direction (vec3 0.0f0 0.0f0 0.0f0) :type vec3))

(defmacro with-ray-components ((ox oy oz dx dy dz) ray &body body)
  "Bind the six components of RAY's origin and direction to locals, each read
from memory once, around BODY.

The scene loops use this once per ray, then pass the six floats down to the
transform and the intersection kernels, which take them as arguments.  SBCL
does not remember that it has already loaded a slot: every (VEC3-X O) in the
source is a fresh load-and-untag, so code written with DOT and the readers
loads each of its six inputs many times over.  Bound once, they stay in float
registers."
  (let ((o (gensym "O")) (d (gensym "D")))
    `(let* ((,o (ray-origin ,ray))
            (,d (ray-direction ,ray))
            (,ox (vec3-x ,o)) (,oy (vec3-y ,o)) (,oz (vec3-z ,o))
            (,dx (vec3-x ,d)) (,dy (vec3-y ,d)) (,dz (vec3-z ,d)))
       (declare (ignorable ,ox ,oy ,oz ,dx ,dy ,dz))
       ,@body)))

(defun ray-at (r tt)
  "The point at parameter TT along ray R: origin + tt * direction.

The direction is NOT normalized, so TT is a scale factor along the stored
direction, not a geometric distance (matching the Rust `Ray::eval`)."
  (declare (type ray r) (type single-float tt))
  (let ((o (ray-origin r)) (d (ray-direction r)))
    (vec3 (+ (vec3-x o) (* (vec3-x d) tt))
          (+ (vec3-y o) (* (vec3-y d) tt))
          (+ (vec3-z o) (* (vec3-z d) tt)))))

(defun ray-transform (r m)
  "Transform ray R by matrix M: origin as a point (w=1), direction as a vector
(w=0).  The direction is intentionally NOT re-normalized, so that a hit found in
the transformed frame at parameter TT maps to the same point as (ray-at R TT) in
the original frame — the invariant shapes rely on to intersect in local space
(matching the Rust `Ray::transform`)."
  (declare (type ray r) (type mat4 m))
  (ray (transform-point m (ray-origin r))
       (transform-vector m (ray-direction r))))

;; The Rust `impl Display for Ray`.  Kept as an unreadable object so slot values
;; still show for inspection (the `#<...>` form is CL's idiom for this).
(defmethod print-object ((r ray) stream)
  (print-unreadable-object (r stream :type t)
    (let ((o (ray-origin r))
          (d (ray-direction r)))
      (format stream "origin: (~a ~a ~a) direction: (~a ~a ~a)"
              (vec3-x o) (vec3-y o) (vec3-z o)
              (vec3-x d) (vec3-y d) (vec3-z d)))))
