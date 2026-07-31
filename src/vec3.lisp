;;;; src/vec3.lisp
;;;;
;;;; A minimal single-float 3-vector — the seed of the raytracer.  SINGLE-float
;;;; (not double) to stay apples-to-apples with the Rust/glam Vec3<f32> we are
;;;; benchmarking against.  Load the system and poke at it from the Sly REPL:
;;;;
;;;;   (asdf:load-system "raylisp")
;;;;   (in-package :raylisp)
;;;;   (normalize (vec3 1.0 2.0 2.0))   ; => #S(VEC3 :X 0.33.. :Y 0.66.. :Z 0.66..)

(in-package #:raylisp)

(declaim (inline vec3 v+ v- v* vmul dot cross length-squared
                 vec-length normalize normalize-or-zero reflect refract))

(defstruct (vec3 (:constructor vec3 (x y z))
                 (:conc-name vec3-))
  (x 0.0f0 :type single-float)
  (y 0.0f0 :type single-float)
  (z 0.0f0 :type single-float))

(defun v+ (a b)
  "Component-wise sum of vectors A and B."
  (vec3 (+ (vec3-x a) (vec3-x b))
        (+ (vec3-y a) (vec3-y b))
        (+ (vec3-z a) (vec3-z b))))

(defun v- (a b)
  "Component-wise difference A - B."
  (vec3 (- (vec3-x a) (vec3-x b))
        (- (vec3-y a) (vec3-y b))
        (- (vec3-z a) (vec3-z b))))

(defun v* (a s)
  "Scale vector A by scalar S."
  (declare (type single-float s))
  (vec3 (* (vec3-x a) s)
        (* (vec3-y a) s)
        (* (vec3-z a) s)))

(defun vmul (a b)
  "Component-wise (Hadamard) product of A and B — glam's `Vec3 * Vec3`.
Distinct from V* (scale by a scalar); used for tinting one color by another,
e.g. albedo * light-intensity in a shader."
  (vec3 (* (vec3-x a) (vec3-x b))
        (* (vec3-y a) (vec3-y b))
        (* (vec3-z a) (vec3-z b))))

(defun dot (a b)
  "Dot product of A and B."
  (+ (* (vec3-x a) (vec3-x b))
     (* (vec3-y a) (vec3-y b))
     (* (vec3-z a) (vec3-z b))))

(defun cross (a b)
  "Cross product A × B."
  (vec3 (- (* (vec3-y a) (vec3-z b)) (* (vec3-z a) (vec3-y b)))
        (- (* (vec3-z a) (vec3-x b)) (* (vec3-x a) (vec3-z b)))
        (- (* (vec3-x a) (vec3-y b)) (* (vec3-y a) (vec3-x b)))))

(defun length-squared (a)
  "Squared magnitude of A — cheaper than VEC-LENGTH when only comparing."
  (dot a a))

(defun vec-length (a)
  "Euclidean magnitude of A."
  (sqrt (length-squared a)))

(defun normalize (a)
  "Unit vector in the direction of A."
  (v* a (/ 1.0f0 (vec-length a))))

(defun normalize-or-zero (a)
  "Unit vector in the direction of A, or the zero vector when A is (near) zero
length — the glam Vec3::normalize_or_zero analog.  Avoids the divide-by-zero /
NaN that NORMALIZE would produce on a degenerate vector (e.g. a camera basis
built from a zero look direction)."
  (let ((len (vec-length a)))
    (if (< len 1e-30)
        (vec3 0.0f0 0.0f0 0.0f0)
        (v* a (/ 1.0f0 len)))))

(defun reflect (i n)
  "Reflect incident direction I about unit normal N — glam's Vec3::reflect,
`I - 2 (I·N) N`.  Both I and N must be unit length for the result to be too."
  (v- i (v* n (* 2.0f0 (dot i n)))))

(defun refract (i n eta)
  "Refract unit incident direction I through a surface with unit normal N,
given ETA (the ratio of indices of refraction across the boundary) — glam's
Vec3::refract.  Returns the zero vector on total internal reflection (when the
radicand goes negative), matching glam's sentinel."
  (declare (type single-float eta))
  (let* ((n-dot-i (dot n i))
         (k (- 1.0f0 (* eta eta (- 1.0f0 (* n-dot-i n-dot-i))))))
    (if (>= k 0.0f0)
        (v- (v* i eta) (v* n (+ (* eta n-dot-i) (sqrt k))))
        (vec3 0.0f0 0.0f0 0.0f0))))
