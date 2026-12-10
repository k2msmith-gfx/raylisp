;;;; src/mat4.lisp
;;;;
;;;; A 4x4 single-float matrix — just enough to transform rays.  Mirrors the
;;;; subset of glam::Mat4 that ~/devel/ray uses: identity, from-translation,
;;;; from-scale, multiply, inverse, and point/vector transforms.  Rotation
;;;; (quaternions) is a later increment.
;;;;
;;;; Storage is a flat COLUMN-MAJOR array, matching glam::Mat4: element
;;;; (row i, col j) lives at index (+ i (* 4 j)), i.e. the four columns are
;;;; contiguous.  transform-point/-vector compute M * [x y z w]^T.

(in-package #:raylisp)

(deftype mat4-store () '(simple-array single-float (16)))

(declaim (inline %mat4 mref transform-point transform-vector transform-normal))

(defstruct (mat4 (:constructor %mat4 (data))
                 (:conc-name mat4-))
  (data (make-array 16 :element-type 'single-float :initial-element 0.0f0)
        :type mat4-store))

(declaim (ftype (function (mat4 (integer 0 3) (integer 0 3)) single-float) mref))
(defun mref (m i j)
  "Element at row I, column J of matrix M (column-major storage)."
  (aref (mat4-data m) (+ i (* 4 j))))

(defun mat4 (&rest rows)
  "Build a matrix from 16 values given in row-major READING order (natural on
the page); they are stored column-major internally to match glam."
  (declare (dynamic-extent rows))
  (let ((data (make-array 16 :element-type 'single-float))
        (rv (coerce rows 'vector)))
    (dotimes (i 4)
      (dotimes (j 4)
        ;; reading order is row-major: the (i,j) element is the (4i+j)-th arg.
        (setf (aref data (+ i (* 4 j)))
              (coerce (aref rv (+ (* 4 i) j)) 'single-float))))
    (%mat4 data)))

(defun mat4-identity ()
  "The 4x4 identity matrix."
  (mat4 1 0 0 0
        0 1 0 0
        0 0 1 0
        0 0 0 1))

(defun mat4-from-translation (v)
  "Affine matrix that translates points by vec3 V."
  (mat4 1 0 0 (vec3-x v)
        0 1 0 (vec3-y v)
        0 0 1 (vec3-z v)
        0 0 0 1))

(defun mat4-from-scale (v)
  "Affine matrix that scales by vec3 V along each axis."
  (mat4 (vec3-x v) 0 0 0
        0 (vec3-y v) 0 0
        0 0 (vec3-z v) 0
        0 0 0 1))

(defun mat4-from-quat (q)
  "Rotation matrix for unit quaternion Q — the glam Mat4::from_quat analog."
  (let ((x (quat-x q)) (y (quat-y q)) (z (quat-z q)) (w (quat-w q)))
    (let ((xx (* x x)) (yy (* y y)) (zz (* z z))
          (xy (* x y)) (xz (* x z)) (yz (* y z))
          (wx (* w x)) (wy (* w y)) (wz (* w z)))
      (mat4 (- 1.0 (* 2.0 (+ yy zz))) (* 2.0 (- xy wz))         (* 2.0 (+ xz wy))         0.0
            (* 2.0 (+ xy wz))         (- 1.0 (* 2.0 (+ xx zz))) (* 2.0 (- yz wx))         0.0
            (* 2.0 (- xz wy))         (* 2.0 (+ yz wx))         (- 1.0 (* 2.0 (+ xx yy))) 0.0
            0.0                       0.0                       0.0                       1.0))))

(defun mat4-mul (a b)
  "Matrix product A*B."
  (let ((out (make-array 16 :element-type 'single-float)))
    (dotimes (i 4)
      (dotimes (j 4)
        (setf (aref out (+ i (* 4 j)))          ; column-major (row i, col j)
              (+ (* (mref a i 0) (mref b 0 j))
                 (* (mref a i 1) (mref b 1 j))
                 (* (mref a i 2) (mref b 2 j))
                 (* (mref a i 3) (mref b 3 j))))))
    (%mat4 out)))

(defun mat4-from-scale-rotation-translation (scale rotation translation)
  "Affine transform that scales by vec3 SCALE, rotates by quaternion ROTATION,
then translates by vec3 TRANSLATION — the glam
Mat4::from_scale_rotation_translation analog (M = T * R * S).  Applied to a
point, SCALE acts first, then ROTATION, then TRANSLATION."
  (mat4-mul (mat4-from-translation translation)
            (mat4-mul (mat4-from-quat rotation)
                      (mat4-from-scale scale))))

(defun mat4-inverse (m)
  "Inverse of M via Gauss-Jordan elimination with partial pivoting.

The elimination runs in double-float for numerical headroom and the result is
returned as a single-float matrix.  Signals an error if M is singular."
  (let ((a (make-array '(4 8) :element-type 'double-float :initial-element 0d0)))
    ;; [ M | I ]
    (dotimes (i 4)
      (dotimes (j 4)
        (setf (aref a i j) (coerce (mref m i j) 'double-float)))
      (setf (aref a i (+ 4 i)) 1d0))
    ;; Forward elimination with partial pivot.
    (dotimes (col 4)
      (let ((pivot col))
        (loop for r from (1+ col) below 4
              when (> (abs (aref a r col)) (abs (aref a pivot col)))
                do (setf pivot r))
        (when (< (abs (aref a pivot col)) 1d-12)
          (error "mat4-inverse: matrix is singular"))
        (unless (= pivot col)
          (dotimes (j 8) (rotatef (aref a col j) (aref a pivot j))))
        (let ((d (aref a col col)))
          (dotimes (j 8) (setf (aref a col j) (/ (aref a col j) d))))
        (dotimes (r 4)
          (unless (= r col)
            (let ((f (aref a r col)))
              (dotimes (j 8)
                (decf (aref a r j) (* f (aref a col j)))))))))
    ;; Right half is M^-1.
    (let ((out (make-array 16 :element-type 'single-float)))
      (dotimes (i 4)
        (dotimes (j 4)
          (setf (aref out (+ i (* 4 j)))       ; column-major (row i, col j)
                (coerce (aref a i (+ 4 j)) 'single-float))))
      (%mat4 out))))

(defmacro with-transformed-ray ((lox loy loz ldx ldy ldz) (m ox oy oz dx dy dz)
                                &body body)
  "Bind LOX LOY LOZ / LDX LDY LDZ around BODY to the ray with origin (OX OY OZ)
and direction (DX DY DZ) transformed by matrix M: the origin as a point (w = 1),
the direction as a vector (w = 0).  Everything is a bare single-float.

This is TRANSFORM-POINT plus TRANSFORM-VECTOR with nothing written to memory:
the twelve matrix elements are each loaded once and shared by both, and the six
results stay in float registers for BODY (an intersection kernel) to use, where
building a local RAY stores them only to be read straight back."
  (let ((a (gensym "A"))
        (in (loop repeat 6 collect (gensym "IN")))
        (e (loop for i below 12 collect (gensym "M"))))
    (destructuring-bind (m00 m10 m20 m01 m11 m21 m02 m12 m22 m03 m13 m23) e
      (destructuring-bind (x y z u v w) in
        `(let* ((,a (mat4-data ,m))
                ,@(loop for g in e
                        for i in '(0 1 2 4 5 6 8 9 10 12 13 14)
                        collect `(,g (aref ,a ,i)))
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

(defun transform-point (m v)
  "Transform vec3 V as a point (w = 1) by matrix M."
  (declare (type mat4 m) (type vec3 v))
  (let ((x (vec3-x v)) (y (vec3-y v)) (z (vec3-z v)))
    (vec3 (+ (* (mref m 0 0) x) (* (mref m 0 1) y) (* (mref m 0 2) z) (mref m 0 3))
          (+ (* (mref m 1 0) x) (* (mref m 1 1) y) (* (mref m 1 2) z) (mref m 1 3))
          (+ (* (mref m 2 0) x) (* (mref m 2 1) y) (* (mref m 2 2) z) (mref m 2 3)))))

(defun transform-vector (m v)
  "Transform vec3 V as a direction (w = 0) by matrix M — ignores translation."
  (declare (type mat4 m) (type vec3 v))
  (let ((x (vec3-x v)) (y (vec3-y v)) (z (vec3-z v)))
    (vec3 (+ (* (mref m 0 0) x) (* (mref m 0 1) y) (* (mref m 0 2) z))
          (+ (* (mref m 1 0) x) (* (mref m 1 1) y) (* (mref m 1 2) z))
          (+ (* (mref m 2 0) x) (* (mref m 2 1) y) (* (mref m 2 2) z)))))

(defun transform-normal (local-from-world v)
  "Transform surface normal V from local to world space, given the shape's
LOCAL-FROM-WORLD matrix (i.e. M^-1 for its world transform M).

Normals need the inverse-transpose of the transform's linear part, not the
transform itself, so they stay perpendicular to the surface under non-uniform
scale or shear.  Since LOCAL-FROM-WORLD is already M^-1, that inverse-transpose
is just the transpose of its upper-left 3x3 block — applied here directly,
without materializing a separate matrix.  The result is NOT normalized (callers
that need a unit normal do that themselves)."
  (declare (type mat4 local-from-world) (type vec3 v))
  (let ((m local-from-world)
        (x (vec3-x v)) (y (vec3-y v)) (z (vec3-z v)))
    ;; Transpose of the 3x3: MREF's column index becomes the output row.
    (vec3 (+ (* (mref m 0 0) x) (* (mref m 1 0) y) (* (mref m 2 0) z))
          (+ (* (mref m 0 1) x) (* (mref m 1 1) y) (* (mref m 2 1) z))
          (+ (* (mref m 0 2) x) (* (mref m 1 2) y) (* (mref m 2 2) z)))))
