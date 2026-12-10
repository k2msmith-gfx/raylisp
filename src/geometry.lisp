;;;; src/geometry.lisp
;;;;
;;;; The geometry protocol — the Common Lisp face of the Rust `Geometry` trait
;;;; in ~/devel/ray/src/shape.rs.
;;;;
;;;; Rust models "a thing a ray can hit in its own local frame" as a trait with
;;;; four methods; here that's a CLOS base class GEOMETRY plus four generic
;;;; functions.  The canonical primitives (SPHERE, and later PLANE/RECT/CUBOID)
;;;; subclass GEOMETRY and specialize the generics.  They do intersection math
;;;; only in their local coordinate system (a unit sphere at the origin, etc.);
;;;; world placement is the enclosing SHAPE's job, exactly as in the Rust.
;;;;
;;;; A ray-surface hit comes in two flavours, mirroring the Rust structs:
;;;;   LOCAL-HIT — produced by a geometry, in the geometry's local space.
;;;;   HIT       — LOCAL-HIT lifted to world space by SHAPE, plus the material.

(in-package #:raylisp)

;;; --- hit records -----------------------------------------------------------

(defstruct (local-hit (:constructor local-hit (tt point normal))
                       (:conc-name local-hit-))
  "A ray-surface intersection in a geometry's LOCAL space."
  (tt     0.0f0 :type single-float)          ; ray parameter t of the hit
  (point  (vec3 0.0f0 0.0f0 0.0f0) :type vec3)
  (normal (vec3 0.0f0 0.0f0 0.0f0) :type vec3))

(defstruct (hit (:constructor hit (tt point normal material))
                (:conc-name hit-))
  "A ray-surface intersection in WORLD space, carrying the shape's material."
  (tt       0.0f0 :type single-float)
  (point    (vec3 0.0f0 0.0f0 0.0f0) :type vec3)
  (normal   (vec3 0.0f0 0.0f0 0.0f0) :type vec3)
  ;; Opaque for now — SHAPE copies whatever it was given straight through.  A
  ;; real MATERIAL type (albedo, shader, ...) is a later increment.
  (material nil))

;;; --- the protocol ----------------------------------------------------------
;;;
;;; Dispatch is a *closed set*: the concrete primitives are known in advance
;;; (sphere/plane/rect/cuboid), so rather than CLOS generic functions we use
;;; plain functions that ETYPECASE on the geometry — the Common Lisp analog of
;;; the Rust `enum` + `match` (see the ShaderKind note in shader.rs on why the
;;; Rust code avoids `dyn`).  This drops the per-call PCL discriminating
;;; function / cache / funcallable-instance trampoline from the hot ray loop.
;;;
;;; The primitives are DEFSTRUCTs, not CLOS classes: struct TYPEP is a direct,
;;; sealed layout check (no class-precedence walk), which is what makes the
;;; ETYPECASE cheaper than the generic dispatch it replaces — an unsealed
;;; standard-class TYPEP is actually *slower* than PCL's cached dispatch.  Each
;;; primitive is a stateless singleton (+SPHERE+ etc.) providing a per-type
;;; worker (%SPHERE-INTERSECT-LOCAL, ...); the dispatchers live at the end of
;;; cuboid.lisp, once every worker is defined.

;;; --- scalar hit kernels ----------------------------------------------------
;;;
;;; The renderer's hot path never builds a LOCAL-HIT or HIT.  Each primitive
;;; has an inline scalar kernel (%SPHERE-HIT, ...) returning
;;;
;;;   (VALUES TT NX NY NZ)     ; TT <= 0 means "miss"
;;;
;;; — the ray parameter and the local normal as bare single-floats, which come
;;; back in registers.  A struct returned from a function must live on the heap
;;; (the callee's stack frame is gone by the time the caller reads it), and a
;;; ray tracer returns a hit for every ray against every shape.  The hit point
;;; is not returned: it is origin + tt * direction, which the caller can form.
;;;
;;; The struct-returning INTERSECT-LOCAL (end of cuboid.lisp) stays as the
;;; convenient, allocating face of the same kernels for tests and the REPL.

(defmacro %miss ()
  "The scalar kernels' miss result: a non-positive TT and a zero normal."
  '(values -1.0f0 0.0f0 0.0f0 0.0f0))
