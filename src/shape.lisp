;;;; src/shape.lisp
;;;;
;;;; Scene-object plumbing: places a canonical GEOMETRY into the world by an
;;;; affine transform.  Mirrors the `Shape` half of ~/devel/ray/src/shape.rs.
;;;;
;;;; The primitives (SPHERE, ...) only ever do intersection math in their own
;;;; local frame.  SHAPE owns the transform and does the frame-shuffling:
;;;;
;;;;   1. pull the incoming world-space ray down into local space,
;;;;   2. ask the GEOMETRY for a hit there, then
;;;;   3. lift the resulting LOCAL-HIT back up to world space.
;;;;
;;;; This keeps each primitive's math tiny and makes non-uniform scale, shear,
;;;; and instancing essentially free.
;;;;
;;;; Two matrix views of the transform are cached at construction:
;;;;   WORLD-FROM-LOCAL  M      — local points/normals up to world space.
;;;;   LOCAL-FROM-WORLD  M^-1   — world rays down to local space.
;;;; The normal transform (the inverse-transpose (M^-1)^T) isn't stored as a
;;;; third matrix; TRANSFORM-NORMAL derives it on the fly from LOCAL-FROM-WORLD.

(in-package #:raylisp)

;;; A struct, not a class: every ray reads the transform and GEOMETRY of every
;;; shape, and a struct accessor is one inline load where a CLOS reader is a
;;; generic-function call.
;;;
;;; The slots M00 ... M23 repeat the top three rows of LOCAL-FROM-WORLD (MRC is
;;; row R, column C) as raw floats inside the shape itself.  Taking a ray into
;;; local space is the first thing every shape test does, and through the
;;; matrix it costs two more pointers to follow — shape to MAT4 to its float
;;; array — and an array bounds check per element.  Here the twelve floats sit
;;; next to the shape's other slots, one load each.  A SHAPE lives on the heap
;;; for the life of the scene, so raw float slots cost it nothing (compare
;;; VEC3, which must stay stack-allocatable).
(macrolet ((define-shape (&rest matrix-slots)
             `(defstruct (shape
                          (:constructor %make-shape
                              (world-from-local local-from-world bounds geometry
                               material
                               &aux ,@(loop for (slot index) in matrix-slots
                                            collect `(,slot (aref (mat4-data local-from-world)
                                                                  ,index)))))
                          (:copier nil))
                "A GEOMETRY placed in the world by an affine transform."
                (world-from-local nil :type mat4 :read-only t)
                ;; Derived once in MAKE-SHAPE — a SHAPE never moves after
                ;; construction, so its inverse and world-space bounds are fixed.
                (local-from-world nil :type mat4 :read-only t)
                (bounds           nil :type aabb :read-only t)
                (geometry         nil :read-only t)
                ;; Untyped: MATERIAL is defined in a later file.
                (material         nil :read-only t)
                ,@(loop for (slot) in matrix-slots
                        collect `(,slot 0.0f0 :type single-float :read-only t)))))
  ;; Slot name and its index in the column-major matrix store.
  (define-shape (m00 0) (m10 1) (m20 2) (m01 4) (m11 5) (m21 6)
                (m02 8) (m12 9) (m22 10) (m03 12) (m13 13) (m23 14)))

(defmacro with-local-ray ((lox loy loz ldx ldy ldz) (s ox oy oz dx dy dz)
                          &body body)
  "Bind LOX LOY LOZ / LDX LDY LDZ around BODY to the world-space ray with origin
(OX OY OZ) and direction (DX DY DZ) taken into shape S's local space: the origin
as a point (w = 1), the direction as a vector (w = 0).  Everything is a bare
single-float.

This is TRANSFORM-POINT plus TRANSFORM-VECTOR by LOCAL-FROM-WORLD with nothing
written to memory: the twelve matrix elements are each loaded once, from S's
own slots, and shared by both, and the six results stay in float registers for
BODY (an intersection kernel) to use, where building a local RAY stores them
only to be read straight back."
  (let ((shape (gensym "SHAPE"))
        (in (loop repeat 6 collect (gensym "IN")))
        (slots '(shape-m00 shape-m10 shape-m20 shape-m01 shape-m11 shape-m21
                 shape-m02 shape-m12 shape-m22 shape-m03 shape-m13 shape-m23))
        (e (loop repeat 12 collect (gensym "M"))))
    (destructuring-bind (m00 m10 m20 m01 m11 m21 m02 m12 m22 m03 m13 m23) e
      (destructuring-bind (x y z u v w) in
        `(let* ((,shape ,s)
                ,@(loop for g in e for slot in slots
                        collect `(,g (,slot ,shape)))
                ,@(loop for g in in for form in (list ox oy oz dx dy dz)
                        collect `(,g ,form))
                (,lox (+ (* ,m00 ,x) (* ,m01 ,y) (* ,m02 ,z) ,m03))
                (,loy (+ (* ,m10 ,x) (* ,m11 ,y) (* ,m12 ,z) ,m13))
                (,loz (+ (* ,m20 ,x) (* ,m21 ,y) (* ,m22 ,z) ,m23))
                (,ldx (+ (* ,m00 ,u) (* ,m01 ,v) (* ,m02 ,w)))
                (,ldy (+ (* ,m10 ,u) (* ,m11 ,v) (* ,m12 ,w)))
                (,ldz (+ (* ,m20 ,u) (* ,m21 ,v) (* ,m22 ,w))))
           (declare (type single-float ,@in ,lox ,loy ,loz ,ldx ,ldy ,ldz)
                    (ignorable ,lox ,loy ,loz ,ldx ,ldy ,ldz))
           ,@body)))))

(defun make-shape (world-from-local geometry &optional material)
  "Place GEOMETRY into the world at WORLD-FROM-LOCAL (a mat4), with the given
opaque MATERIAL.  The Common Lisp analog of `Shape::new`."
  (%make-shape world-from-local
               (mat4-inverse world-from-local)
               ;; Bounds computed once here rather than per query: a BVH build
               ;; will read every shape's bounds repeatedly without re-deriving
               ;; them.
               ;;
               ;; An infinite geometry (e.g. a ground plane) stays infinite
               ;; under any affine transform, so we take its local bounds as-is
               ;; rather than mapping the corners: transforming an unbounded box
               ;; would compute 0 * inf = NaN (and trap under SBCL).  Such
               ;; shapes are kept out of the BVH and tested directly anyway, so
               ;; a clean unbounded box here is both correct and
               ;; construction-safe.
               (if (is-infinite-p geometry)
                   (local-bounds geometry)
                   (aabb-transformed (local-bounds geometry) world-from-local))
               geometry
               material))

(defun shape-infinite-p (s)
  "True when S's geometry is unbounded (e.g. an infinite plane), so it should
be tested directly rather than placed in a BVH."
  (is-infinite-p (shape-geometry s)))

(defmacro %shape-hit-by (kernel s ox oy oz dx dy dz)
  "Scalar hit of the world-space ray with origin (OX OY OZ) and direction
(DX DY DZ) against shape S, in S's local frame, using the hit KERNEL (a function
or macro name, called on the six local ray components): (VALUES TT PX PY PZ NX
NY NZ), TT <= 0 on a miss.  Allocates nothing.  The world-space lift is deferred
to %SHAPE-FINISH-HIT so a caller scanning many shapes only pays for it on the
closest one.

A macro so that a caller who already knows S's geometry type can name that
type's kernel outright (see %SCENE-HIT) instead of dispatching on it per ray."
  `(with-local-ray (lox loy loz ldx ldy ldz) (,s ,ox ,oy ,oz ,dx ,dy ,dz)
     (multiple-value-bind (tt nx ny nz) (,kernel lox loy loz ldx ldy ldz)
       (if (> tt 0.0f0)
           (values tt
                   (+ lox (* ldx tt))
                   (+ loy (* ldy tt))
                   (+ loz (* ldz tt))
                   nx ny nz)
           (values -1.0f0 0.0f0 0.0f0 0.0f0 0.0f0 0.0f0 0.0f0)))))

(declaim (inline %shape-hit-local))
(defun %shape-hit-local (s ox oy oz dx dy dz)
  "%SHAPE-HIT-BY for a shape of any geometry type, dispatching on it."
  (declare (type single-float ox oy oz dx dy dz))
  (macrolet ((any-geometry (&rest local-ray)
               `(%geometry-hit (shape-geometry s) ,@local-ray)))
    (%shape-hit-by any-geometry s ox oy oz dx dy dz)))

(declaim (inline %shape-finish-hit))
(defun %shape-finish-hit (s px py pz nx ny nz)
  "Lift a local hit point (PX PY PZ) and normal (NX NY NZ) on shape S up to
world space: (VALUES PX PY PZ NX NY NZ), the normal unit length.  This is
TRANSFORM-POINT, TRANSFORM-NORMAL and NORMALIZE written out on bare floats, so
nothing is stored to memory and read back: the matrix elements are each loaded
once and every intermediate stays in a float register."
  (declare (type single-float px py pz nx ny nz))
  (let* ((w (mat4-data (shape-world-from-local s)))
         (l (mat4-data (shape-local-from-world s)))
         (wx (+ (* (aref w 0) px) (* (aref w 4) py) (* (aref w 8) pz) (aref w 12)))
         (wy (+ (* (aref w 1) px) (* (aref w 5) py) (* (aref w 9) pz) (aref w 13)))
         (wz (+ (* (aref w 2) px) (* (aref w 6) py) (* (aref w 10) pz) (aref w 14)))
         ;; The normal goes up by the transpose of LOCAL-FROM-WORLD's 3x3 (the
         ;; inverse-transpose of the world transform), so rows read as columns.
         (rx (+ (* (aref l 0) nx) (* (aref l 1) ny) (* (aref l 2) nz)))
         (ry (+ (* (aref l 4) nx) (* (aref l 5) ny) (* (aref l 6) nz)))
         (rz (+ (* (aref l 8) nx) (* (aref l 9) ny) (* (aref l 10) nz)))
         (inv (/ 1.0f0 (sqrt (+ (* rx rx) (* ry ry) (* rz rz))))))
    (declare (type single-float wx wy wz rx ry rz inv))
    (values wx wy wz (* rx inv) (* ry inv) (* rz inv))))

(defun shape-hit-local (s ray)
  "The LOCAL-HIT of world-space RAY against shape S (expressed in S's local
frame), or NIL on a miss.  The allocating convenience face of %SHAPE-HIT-LOCAL."
  (with-ray-components (ox oy oz dx dy dz) ray
    (multiple-value-bind (tt px py pz nx ny nz)
        (%shape-hit-local s ox oy oz dx dy dz)
      (when (> tt 0.0f0)
        (local-hit tt (vec3 px py pz) (vec3 nx ny nz))))))

(defun shape-finish-hit (s lh)
  "Lift LOCAL-HIT LH (from SHAPE-HIT-LOCAL on S) up to a world-space HIT."
  (hit (local-hit-tt lh)
       (transform-point (shape-world-from-local s) (local-hit-point lh))
       (normalize (transform-normal (shape-local-from-world s)
                                    (local-hit-normal lh)))
       (shape-material s)))

(defun shape-intersect (s ray)
  "Intersect world-space RAY with shape S, returning a world-space HIT, or NIL
on a miss."
  (let ((lh (shape-hit-local s ray)))
    (when lh
      (shape-finish-hit s lh))))

(defmacro %shape-occluded-by (kernel s ox oy oz dx dy dz t-min t-max)
  "Any-hit query of the world-space ray with origin (OX OY OZ) and direction
(DX DY DZ) against shape S over the parameter range (T-MIN, T-MAX), using the
occlusion KERNEL (see %SHAPE-HIT-BY).  The range is in the world ray's
parameterization; it passes through to the local query unchanged because the
transform preserves the t parameter."
  `(with-local-ray (lox loy loz ldx ldy ldz) (,s ,ox ,oy ,oz ,dx ,dy ,dz)
     (,kernel lox loy loz ldx ldy ldz ,t-min ,t-max)))

(declaim (inline %shape-occluded))
(defun %shape-occluded (s ox oy oz dx dy dz t-min t-max)
  "%SHAPE-OCCLUDED-BY for a shape of any geometry type, dispatching on it."
  (declare (type single-float ox oy oz dx dy dz t-min t-max))
  (macrolet ((any-geometry (&rest arguments)
               `(%geometry-occluded (shape-geometry s) ,@arguments)))
    (%shape-occluded-by any-geometry s ox oy oz dx dy dz t-min t-max)))

(declaim (ftype (function (shape ray single-float single-float) boolean)
                shape-occluded))
(defun shape-occluded (s ray t-min t-max)
  "Any-hit query of RAY against shape S over the parameter range (T-MIN, T-MAX).
The ray-taking face of %SHAPE-OCCLUDED."
  (with-ray-components (ox oy oz dx dy dz) ray
    (%shape-occluded s ox oy oz dx dy dz t-min t-max)))

;;; --- convenience constructors ---------------------------------------------
;;; The common "position + uniform scale" placements, so call sites don't have
;;; to build a mat4.  Drop to MAKE-SHAPE for ellipsoids, rotations, shear, etc.

(defun shape-sphere (center radius &optional material)
  "A sphere of RADIUS centered at CENTER: the unit +SPHERE+ uniformly scaled by
RADIUS and translated to CENTER."
  (make-shape (mat4-mul (mat4-from-translation center)
                        (mat4-from-scale (vec3 radius radius radius)))
              +sphere+
              material))

(defun shape-plane (y &optional material)
  "A horizontal ground plane at world height Y: the canonical +PLANE+ (which
lives at y = 0, facing +Y) translated up or down to Y.  For non-horizontal
planes (walls, etc.) drop to MAKE-SHAPE with a rotation."
  (make-shape (mat4-from-translation (vec3 0.0f0 y 0.0f0)) +plane+ material))
