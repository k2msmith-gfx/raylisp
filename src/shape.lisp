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

;;; A struct, not a class: every ray reads LOCAL-FROM-WORLD and GEOMETRY of every
;;; shape, and a struct accessor is one inline load where a CLOS reader is a
;;; generic-function call.
(defstruct (shape (:constructor %make-shape
                      (world-from-local local-from-world bounds geometry material))
                  (:copier nil))
  "A GEOMETRY placed in the world by an affine transform."
  (world-from-local nil :type mat4 :read-only t)
  ;; Derived once in MAKE-SHAPE — a SHAPE never moves after construction, so
  ;; its inverse and world-space bounds are fixed.
  (local-from-world nil :type mat4 :read-only t)
  (bounds           nil :type aabb :read-only t)
  (geometry         nil :read-only t)
  ;; Untyped: MATERIAL is defined in a later file.
  (material         nil :read-only t))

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

(declaim (inline %shape-hit-local))
(defun %shape-hit-local (s ox oy oz dx dy dz)
  "Scalar hit of the world-space ray with origin (OX OY OZ) and direction
(DX DY DZ) against shape S, in S's local frame: (VALUES TT PX PY PZ NX NY NZ),
TT <= 0 on a miss.  Allocates nothing.  The world-space lift is deferred to
%SHAPE-FINISH-HIT so a caller scanning many shapes only pays for it on the
closest one.

The ray comes in as six floats so a caller looping over shapes reads it from
memory once, and the local ray is never built at all: WITH-TRANSFORMED-RAY hands
its six components to the kernel in registers."
  (declare (type single-float ox oy oz dx dy dz))
  (with-transformed-ray (lox loy loz ldx ldy ldz)
      ((shape-local-from-world s) ox oy oz dx dy dz)
    (multiple-value-bind (tt nx ny nz)
        (%geometry-hit (shape-geometry s) lox loy loz ldx ldy ldz)
      (if (> tt 0.0f0)
          (values tt
                  (+ lox (* ldx tt))
                  (+ loy (* ldy tt))
                  (+ loz (* ldz tt))
                  nx ny nz)
          (values -1.0f0 0.0f0 0.0f0 0.0f0 0.0f0 0.0f0 0.0f0)))))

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

(declaim (inline %shape-occluded))
(defun %shape-occluded (s ox oy oz dx dy dz t-min t-max)
  "Any-hit query of the world-space ray with origin (OX OY OZ) and direction
(DX DY DZ) against shape S over the parameter range (T-MIN, T-MAX).  The range
is in the world ray's parameterization; it passes through to the local query
unchanged because the transform preserves the t parameter."
  (declare (type single-float ox oy oz dx dy dz t-min t-max))
  (with-transformed-ray (lox loy loz ldx ldy ldz)
      ((shape-local-from-world s) ox oy oz dx dy dz)
    (%geometry-occluded (shape-geometry s) lox loy loz ldx ldy ldz t-min t-max)))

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
