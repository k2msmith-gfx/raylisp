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
;;; vector is three single-float variables, never a VEC3 in memory, where a
;;; stack-allocated result is stored only for the next operation to load and
;;; untag it again.  SBCL will not take a struct apart into registers by itself
;;; (LLVM's "scalar replacement"), so the four small macros below do it in the
;;; source instead, and keep the code reading as vector code.
;;;
;;; The convention: a vector named P is the three variables P.X P.Y P.Z.  Those
;;; are ordinary symbols — nothing is a slot access — and they exist only
;;; because P was introduced by one of:
;;;
;;;   (defun/v f (a (vec p) b) ...)   a function taking P as three float args
;;;   (vlet ((p <form>)) ...)         P bound from a form returning three values
;;;
;;; and are passed on, three arguments at a time, by writing (vec p) in a call:
;;;
;;;   (vcall f a (vec p) b)           = (f a p.x p.y p.z b)
;;;   (vcall f a (vec x y z) b)       = (f a x y z b), three expressions as one
;;;
;;; VCALL is spelled out at each call so the true argument count is never
;;; hidden: a call that reads as three arguments but passes five says so.

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun vec-parts (name)
    "The three variables NAME.X NAME.Y NAME.Z that stand for the vector NAME.
Interned in the current package whatever NAME's own, so a vector may be named
by a COMMON-LISP symbol (POSITION) or a gensym."
    (loop for part in '("X" "Y" "Z")
          collect (intern (format nil "~A.~A" (symbol-name name) part))))

  (defun splat-vecs (forms)
    "FORMS with each (VEC NAME) replaced by NAME's three variables, and each
(VEC X Y Z) by its three forms."
    (loop for form in forms
          append (if (and (consp form) (eq (first form) 'vec))
                     (ecase (length (rest form))
                       (1 (vec-parts (second form)))
                       (3 (rest form)))
                     (list form)))))

(defmacro defun/v (name lambda-list &body body)
  "DEFUN, where a parameter written (VEC P) is three single-float parameters
P.X P.Y P.Z."
  (let ((floats (loop for parameter in lambda-list
                      when (consp parameter)
                        append (vec-parts (second parameter)))))
    (multiple-value-bind (forms declarations docstring)
        (alexandria:parse-body body :documentation t)
      `(defun ,name ,(splat-vecs lambda-list)
         ,@(when docstring (list docstring))
         (declare (type single-float ,@floats))
         ,@declarations
         ,@forms))))

(defmacro vcall (function &rest arguments)
  "Call FUNCTION on ARGUMENTS, where an argument written (VEC P) passes the
three variables of vector P and (VEC X Y Z) passes three forms."
  `(,function ,@(splat-vecs arguments)))

(defmacro vlet (bindings &body body)
  "Bind vectors in sequence around BODY.  Each binding is (P FORM): FORM returns
three values, which become P.X P.Y P.Z.  FORM's own (VEC ...) arguments are
passed as by VCALL, and FORM may be a bare (VEC X Y Z) to name three values."
  (if (null bindings)
      `(locally ,@body)
      (destructuring-bind ((name form) &rest more) bindings
        (let ((parts (vec-parts name)))
          `(multiple-value-bind ,parts
               ,(if (eq (first form) 'vec)
                    `(values ,@(splat-vecs (list form)))
                    `(vcall ,@form))
             (declare (ignorable ,@parts))
             (vlet ,more ,@body))))))

;;; The scalar vector operations.  Each does exactly the arithmetic of the vec3
;;; function it is named after, in the same order, so the two agree to the bit.

(declaim (inline vec3-values %v+ %v- %v* %dot %zero-p
                 %normalize %reflect %refract))

(defun vec3-values (v)
  "The components of vec3 V as (VALUES X Y Z), each read once — how a stored
vector enters scalar code: (vlet ((p (vec3-values v))) ...)."
  (values (vec3-x v) (vec3-y v) (vec3-z v)))

(defun/v %v+ ((vec a) (vec b))
  "V+ on components."
  (values (+ a.x b.x) (+ a.y b.y) (+ a.z b.z)))

(defun/v %v- ((vec a) (vec b))
  "V- on components."
  (values (- a.x b.x) (- a.y b.y) (- a.z b.z)))

(defun/v %v* ((vec a) s)
  "V* on components."
  (declare (type single-float s))
  (values (* a.x s) (* a.y s) (* a.z s)))

(defun/v %dot ((vec a) (vec b))
  "DOT on components."
  (+ (* a.x b.x) (* a.y b.y) (* a.z b.z)))

(defun/v %zero-p ((vec a))
  "True when every component is exactly zero (COLOR-ZERO-P on components)."
  (and (zerop a.x) (zerop a.y) (zerop a.z)))

(defun/v %normalize ((vec a))
  "NORMALIZE on components."
  (vcall %v* (vec a) (/ 1.0f0 (sqrt (vcall %dot (vec a) (vec a))))))

(defun/v %reflect ((vec i) (vec n))
  "REFLECT on components."
  (let ((k (* 2.0f0 (vcall %dot (vec i) (vec n)))))
    (values (- i.x (* n.x k)) (- i.y (* n.y k)) (- i.z (* n.z k)))))

(defun/v %refract ((vec i) (vec n) eta)
  "REFRACT on components: all zero on total internal reflection."
  (declare (type single-float eta))
  (let* ((n-dot-i (vcall %dot (vec n) (vec i)))
         (k (- 1.0f0 (* eta eta (- 1.0f0 (* n-dot-i n-dot-i))))))
    (if (>= k 0.0f0)
        (let ((m (+ (* eta n-dot-i) (sqrt k))))
          (values (- (* i.x eta) (* n.x m))
                  (- (* i.y eta) (* n.y m))
                  (- (* i.z eta) (* n.z m))))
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
