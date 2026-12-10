;;;; src/cuboid.lisp
;;;;
;;;; Ray-vs-unit-cuboid intersection.  Mirrors ~/devel/ray/src/geometry/cuboid.rs.
;;;;
;;;; CUBOID is the canonical axis-aligned box: x, y, z in [-1, 1] — the same
;;;; unit box AABB tests.  Concrete boxes (arbitrary size, position, rotation)
;;;; come from wrapping +CUBOID+ in a SHAPE with a transform, exactly like
;;;; SPHERE/PLANE/RECT.  Panels and walls are just very flat cuboids.
;;;;
;;;; The slab method: the box is the intersection of three axis-aligned slabs
;;;; ([-1, 1] on each of x/y/z).  A ray enters/exits each slab at [t0, t1]; it's
;;;; inside the box only where all three intervals overlap —
;;;;   t-enter = max(near t of each slab)   t-exit = min(far t of each slab)
;;;; with a real crossing iff t-enter < t-exit.  Unlike AABB-HIT (yes/no), we
;;;; also record which slab set t-enter/t-exit, to return that face's normal.

(in-package #:raylisp)

(defstruct (cuboid (:constructor make-cuboid))
  "The canonical unit box: x, y, z in [-1, 1], centered at the origin (stateless).")

(defvar +cuboid+ (make-cuboid)
  "The shared unit-cuboid instance — CUBOID has no per-instance state.")

(declaim (inline %axis-component))
(defun %axis-component (x y z axis)
  "Component AXIS (0=x, 1=y, 2=z) of the vector whose components are X Y Z —
taken as floats already in hand, so picking one reads no memory."
  (ecase axis (0 x) (1 y) (2 z)))

(declaim (inline %cuboid-hit))
(defun %cuboid-hit (ox oy oz dx dy dz)
  (declare (type single-float ox oy oz dx dy dz) (ignorable ox oy oz dx dy dz))
  ;; Scalar kernel — (VALUES TT NX NY NZ), TT <= 0 on a miss (see geometry.lisp).
  ;; Axis-parallel rays make 1/direction infinite and, on the exact boundary,
  ;; 0*inf a NaN; the strict comparisons below discard NaNs (a NaN never wins >
  ;; or <), same as AABB-HIT.  Float traps must be masked by the caller — RENDER
  ;; does so once for the whole frame; direct callers (tests) wrap themselves.
  (let ((t-enter sb-ext:single-float-negative-infinity)
        (t-exit  sb-ext:single-float-positive-infinity)
        (enter-axis 0)
        (exit-axis 0))
    (dotimes (axis 3)
      (let* ((oc (%axis-component ox oy oz axis))
             (dc (%axis-component dx dy dz axis))
             (inv-d (/ 1.0f0 dc))
             (t0 (* (- -1.0f0 oc) inv-d))     ; near plane of this slab
             (t1 (* (-  1.0f0 oc) inv-d)))    ; far plane of this slab
        (when (< inv-d 0.0f0)                 ; ray runs backwards on this axis
          (rotatef t0 t1))
        (when (> t0 t-enter) (setf t-enter t0 enter-axis axis))
        (when (< t1 t-exit)  (setf t-exit  t1 exit-axis  axis))))
    ;; No overlap -> miss.  <= also drops the zero-thickness edge/corner graze
    ;; (t-enter == t-exit), and t-exit <= 0 drops a box entirely behind us.
    (if (and (> t-exit t-enter) (> t-exit 0.0f0))
        ;; First forward crossing: normally the entry face, but if the entry is
        ;; at/behind the origin the ray began inside, so the first surface ahead
        ;; is the exit face.
        (multiple-value-bind (tt axis from-inside)
            (if (> t-enter 0.0f0)
                (values t-enter enter-axis nil)
                (values t-exit  exit-axis  t))
          ;; Outward normal: on an entry face it opposes the ray's motion on
          ;; that axis (-sign(d)); on an exit face it points the way we head.
          ;; Spelled out per axis so the axis-index -> component mapping is
          ;; obvious.
          (let* ((travel (float-sign (%axis-component dx dy dz axis)))
                 (sign (if from-inside travel (- travel))))
            (ecase axis
              (0 (values tt sign 0.0f0 0.0f0))
              (1 (values tt 0.0f0 sign 0.0f0))
              (2 (values tt 0.0f0 0.0f0 sign)))))
        (%miss))))

(declaim (inline %cuboid-occluded-local))
(defun %cuboid-occluded-local (ox oy oz dx dy dz t-min t-max)
  (declare (type single-float ox oy oz dx dy dz) (ignorable ox oy oz dx dy dz))
  (declare (type single-float t-min t-max))
  ;; Same slab intersection, but we never need the face or exact crossing —
  ;; only whether something solid lies across the query window.  Float traps are
  ;; the caller's responsibility (see %CUBOID-INTERSECT-LOCAL).
  (let ((t-enter sb-ext:single-float-negative-infinity)
        (t-exit  sb-ext:single-float-positive-infinity))
    (dotimes (axis 3)
      (let* ((oc (%axis-component ox oy oz axis))
             (dc (%axis-component dx dy dz axis))
             (inv-d (/ 1.0f0 dc))
             (t0 (* (- -1.0f0 oc) inv-d))
             (t1 (* (-  1.0f0 oc) inv-d)))
        (when (< inv-d 0.0f0) (rotatef t0 t1))
        (when (> t0 t-enter) (setf t-enter t0))
        (when (< t1 t-exit)  (setf t-exit  t1))))
    ;; The ray occupies the box for t in [t-enter, t-exit]; it occludes iff
    ;; that chord is real and overlaps (t-min, t-max) — which also reports
    ;; occlusion when the whole window lies inside the box.
    (and (> t-exit t-enter) (< t-enter t-max) (> t-exit t-min))))

(defun %cuboid-local-bounds ()
  ;; Exact [-1, 1]^3.  A cuboid has non-zero extent on every axis, so unlike
  ;; RECT no thickness fudge is needed to keep its AABB from collapsing a slab.
  (aabb (vec3 -1.0f0 -1.0f0 -1.0f0) (vec3 1.0f0 1.0f0 1.0f0)))

;;; --- closed-set geometry dispatch -----------------------------------------
;;;
;;; All four primitives are defined above; dispatch over them with ETYPECASE
;;; (the enum+match analog).  These plain functions replace the former
;;; INTERSECT-LOCAL / OCCLUDED-LOCAL / LOCAL-BOUNDS / IS-INFINITE-P generic
;;; functions with identical signatures, so all callers (SHAPE, tests) are
;;; unchanged.

(declaim (inline %geometry-hit))
(defun %geometry-hit (geometry ox oy oz dx dy dz)
  "Scalar dispatch: (VALUES TT NX NY NZ) for the nearest forward hit of the ray
with origin (OX OY OZ) and direction (DX DY DZ), given in GEOMETRY's local
space; TT <= 0 on a miss.  Allocates nothing."
  (declare (type single-float ox oy oz dx dy dz))
  (etypecase geometry
    (sphere (%sphere-hit ox oy oz dx dy dz))
    (plane  (%plane-hit ox oy oz dx dy dz))
    (rect   (%rect-hit ox oy oz dx dy dz))
    (cuboid (%cuboid-hit ox oy oz dx dy dz))))

(defun intersect-local (geometry ray)
  "Intersect RAY (in GEOMETRY's local space) with the primitive.  Returns a
LOCAL-HIT for the nearest forward hit (t > 0), or NIL on a miss.  The allocating
convenience face of %GEOMETRY-HIT; the renderer uses the scalar kernel."
  (with-ray-components (ox oy oz dx dy dz) ray
    (multiple-value-bind (tt nx ny nz) (%geometry-hit geometry ox oy oz dx dy dz)
      (when (> tt 0.0f0)
        (local-hit tt (ray-at ray tt) (vec3 nx ny nz))))))

(declaim (inline %geometry-occluded))
(defun %geometry-occluded (geometry ox oy oz dx dy dz t-min t-max)
  "Scalar any-hit dispatch: does the ray with origin (OX OY OZ) and direction
(DX DY DZ), in GEOMETRY's local space, meet it at a parameter t strictly inside
(T-MIN, T-MAX)?  Inline, with the four kernels inline in turn, so the shadow
loop compiles to one function with everything held as raw floats."
  (declare (type single-float ox oy oz dx dy dz t-min t-max))
  (etypecase geometry
    (sphere (%sphere-occluded-local ox oy oz dx dy dz t-min t-max))
    (plane  (%plane-occluded-local ox oy oz dx dy dz t-min t-max))
    (rect   (%rect-occluded-local ox oy oz dx dy dz t-min t-max))
    (cuboid (%cuboid-occluded-local ox oy oz dx dy dz t-min t-max))))

(defun occluded-local (geometry ray t-min t-max)
  "Any-hit query: is there any intersection of RAY with GEOMETRY at a parameter
t strictly inside (T-MIN, T-MAX)?  Cheaper than INTERSECT-LOCAL for shadow rays.
The ray-taking face of %GEOMETRY-OCCLUDED."
  (declare (type single-float t-min t-max))
  (with-ray-components (ox oy oz dx dy dz) ray
    (%geometry-occluded geometry ox oy oz dx dy dz t-min t-max)))

(defun local-bounds (geometry)
  "GEOMETRY's axis-aligned bounds in its own local space."
  (etypecase geometry
    (sphere (%sphere-local-bounds))
    (plane  (%plane-local-bounds))
    (rect   (%rect-local-bounds))
    (cuboid (%cuboid-local-bounds))))

(defun is-infinite-p (geometry)
  "True when GEOMETRY is unbounded (only the infinite PLANE) and so can't
usefully live in a BVH leaf."
  (typep geometry 'plane))
