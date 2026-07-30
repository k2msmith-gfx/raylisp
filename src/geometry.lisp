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

(defclass geometry ()
  ()
  (:documentation
   "A canonical geometric primitive that knows how to intersect a ray in its
own local frame.  Subclasses implement INTERSECT-LOCAL, OCCLUDED-LOCAL and
LOCAL-BOUNDS; world placement is handled by SHAPE."))

(defgeneric intersect-local (geometry ray)
  (:documentation
   "Intersect RAY (in GEOMETRY's local space) with the primitive.  Return a
LOCAL-HIT for the nearest forward hit (t > 0), or NIL on a miss."))

(defgeneric occluded-local (geometry ray t-min t-max)
  (:documentation
   "Any-hit query: is there any intersection of RAY with GEOMETRY at a
parameter t strictly inside (T-MIN, T-MAX)?  Cheaper than INTERSECT-LOCAL for
shadow rays — no hit point or normal is computed, and it can stop at the first
root in range."))

(defgeneric local-bounds (geometry)
  (:documentation "GEOMETRY's axis-aligned bounds in its own local space."))

(defgeneric is-infinite-p (geometry)
  (:documentation
   "True when GEOMETRY is unbounded (e.g. an infinite plane) and so can't
usefully live in a BVH leaf.  Defaults to NIL.")
  (:method ((g geometry)) nil))
