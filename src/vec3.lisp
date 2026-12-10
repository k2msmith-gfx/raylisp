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

(declaim (inline %vec3 vec3 vec3-x vec3-y vec3-z
                 v+ v- v* vmul dot cross length-squared
                 vec-length normalize normalize-or-zero reflect refract))

;; The slots are deliberately NOT declared :TYPE SINGLE-FLOAT.  A typed float
;; slot is stored "raw" (untagged bits), and on platforms where SBCL scans the
;; control stack precisely — arm64, so Apple silicon — a struct with raw slots
;; is never stack-allocated: a DYNAMIC-EXTENT declaration on it is silently
;; ignored and every temporary vector goes to the heap.  (x86-64 scans its
;; stack conservatively and does not have the restriction.)  An untyped slot
;; costs nothing here, because a single-float is an immediate on 64-bit SBCL —
;; it fits in the tagged word, so storing one boxes nothing.  The typing moves
;; to the VEC3 constructor and the readers below instead.
(defstruct (vec3 (:constructor %vec3 (x y z))
                 (:conc-name %vec3-))
  (x 0.0f0)
  (y 0.0f0)
  (z 0.0f0))

(defun vec3 (x y z)
  "The vector (X Y Z).  The only constructor, so every slot holds a
single-float — which is what lets the readers below trust the type."
  (declare (type single-float x y z))
  (%vec3 x y z))

(defun vec3-x (v) (sb-ext:truly-the single-float (%vec3-x v)))
(defun vec3-y (v) (sb-ext:truly-the single-float (%vec3-y v)))
(defun vec3-z (v) (sb-ext:truly-the single-float (%vec3-z v)))

;;; --- scalar forms ----------------------------------------------------------
;;; The render loop's hot path does its vector arithmetic on bare floats: a
;;; vector is three single-float locals, taken apart once with WITH-VEC3 and
;;; passed to the %-functions below, which hand their result back as three
;;; values.  Nothing is written to memory, where a stack-allocated VEC3 result
;;; is stored only for the next operation to load and untag it again.  Each one
;;; does exactly the arithmetic of the vec3 function it is named after, in the
;;; same order, so the two forms agree to the bit.

(defmacro with-vec3 ((x y z) v &body body)
  "Bind X Y Z around BODY to the components of vec3 V, each read once."
  (let ((g (gensym "V")))
    `(let* ((,g ,v)
            (,x (vec3-x ,g)) (,y (vec3-y ,g)) (,z (vec3-z ,g)))
       (declare (ignorable ,x ,y ,z))
       ,@body)))

(declaim (inline %dot %normalize %reflect %refract))

(defun %dot (ax ay az bx by bz)
  "DOT on components."
  (declare (type single-float ax ay az bx by bz))
  (+ (* ax bx) (* ay by) (* az bz)))

(defun %normalize (x y z)
  "NORMALIZE on components: (VALUES X Y Z)."
  (declare (type single-float x y z))
  (let ((s (/ 1.0f0 (sqrt (%dot x y z x y z)))))
    (values (* x s) (* y s) (* z s))))

(defun %reflect (ix iy iz nx ny nz)
  "REFLECT on components: (VALUES X Y Z)."
  (declare (type single-float ix iy iz nx ny nz))
  (let ((k (* 2.0f0 (%dot ix iy iz nx ny nz))))
    (values (- ix (* nx k)) (- iy (* ny k)) (- iz (* nz k)))))

(defun %refract (ix iy iz nx ny nz eta)
  "REFRACT on components: (VALUES X Y Z), all zero on total internal
reflection."
  (declare (type single-float ix iy iz nx ny nz eta))
  (let* ((n-dot-i (%dot nx ny nz ix iy iz))
         (k (- 1.0f0 (* eta eta (- 1.0f0 (* n-dot-i n-dot-i))))))
    (if (>= k 0.0f0)
        (let ((m (+ (* eta n-dot-i) (sqrt k))))
          (values (- (* ix eta) (* nx m))
                  (- (* iy eta) (* ny m))
                  (- (* iz eta) (* nz m))))
        (values 0.0f0 0.0f0 0.0f0))))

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
  ;; Written per component: a nested (v- i (v* n k)) would heap-allocate the
  ;; intermediate (v* n k) on every call — SBCL does not take a struct apart
  ;; after inlining, so only the outermost VEC3 can be stack-allocated.
  (let ((k (* 2.0f0 (dot i n))))
    (vec3 (- (vec3-x i) (* (vec3-x n) k))
          (- (vec3-y i) (* (vec3-y n) k))
          (- (vec3-z i) (* (vec3-z n) k)))))

(defun refract (i n eta)
  "Refract unit incident direction I through a surface with unit normal N,
given ETA (the ratio of indices of refraction across the boundary) — glam's
Vec3::refract.  Returns the zero vector on total internal reflection (when the
radicand goes negative), matching glam's sentinel."
  (declare (type single-float eta))
  (let* ((n-dot-i (dot n i))
         (k (- 1.0f0 (* eta eta (- 1.0f0 (* n-dot-i n-dot-i))))))
    (if (>= k 0.0f0)
        ;; Per component, for the same reason as REFLECT.
        (let ((m (+ (* eta n-dot-i) (sqrt k))))
          (vec3 (- (* (vec3-x i) eta) (* (vec3-x n) m))
                (- (* (vec3-y i) eta) (* (vec3-y n) m))
                (- (* (vec3-z i) eta) (* (vec3-z n) m))))
        (vec3 0.0f0 0.0f0 0.0f0))))
