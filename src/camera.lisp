;;;; src/camera.lisp
;;;;
;;;; A pinhole camera that generates primary rays through a viewport.  Mirrors
;;;; ~/devel/ray/src/camera.rs.
;;;;
;;;; The camera precomputes a viewport rectangle in world space — its
;;;; lower-left corner plus horizontal/vertical edge vectors — from an eye
;;;; position, a look target, an up hint, a vertical field of view, and an
;;;; aspect ratio.  CAMERA-RAY then maps normalized viewport coords (s, t) in
;;;; [0, 1] (with (0, 0) at the lower-left) to a ray from the eye through that
;;;; point.  The ray direction is intentionally NOT normalized — RAY-AT scales
;;;; the stored direction, and downstream shape intersection relies on that.

(in-package #:raylisp)

(defstruct (camera (:constructor %camera (origin lower-left horizontal vertical))
                   (:conc-name camera-))
  ;; Eye position in world space; the origin of every generated ray.
  (origin     (vec3 0.0f0 0.0f0 0.0f0) :type vec3)
  ;; World-space lower-left corner of the viewport; anchor for ray generation.
  (lower-left (vec3 0.0f0 0.0f0 0.0f0) :type vec3)
  ;; Left-to-right viewport edge; its length is the viewport width in world units.
  (horizontal (vec3 0.0f0 0.0f0 0.0f0) :type vec3)
  ;; Bottom-to-top viewport edge; its length is the viewport height in world units.
  (vertical   (vec3 0.0f0 0.0f0 0.0f0) :type vec3))

(defun camera (eye target up vfov-deg aspect)
  "Construct a pinhole camera looking from EYE toward TARGET.

UP is the world up-hint used to orient the viewport, VFOV-DEG the vertical
field of view in degrees, and ASPECT the viewport width / height.  The Common
Lisp analog of `Camera::new`."
  (declare (type vec3 eye target up) (type single-float vfov-deg aspect))
  (let* ((theta (* vfov-deg #.(coerce (/ pi 180) 'single-float)))
         (h (tan (* 0.5f0 theta)))
         (viewport-h (* 2.0f0 h))
         (viewport-w (* aspect viewport-h))
         ;; Orthonormal basis, right-handed, camera looks down -w.
         (w (normalize-or-zero (v- eye target)))
         (u (normalize-or-zero (cross up w)))
         (v (cross w u))
         (horizontal (v* u viewport-w))
         (vertical   (v* v viewport-h))
         (lower-left (v- (v- (v- eye (v* horizontal 0.5f0))
                             (v* vertical 0.5f0))
                         w)))
    (%camera eye lower-left horizontal vertical)))

(defun camera-default-at-origin (aspect)
  "A camera at the origin looking down -Z with a 90-degree vertical fov."
  (declare (type single-float aspect))
  (camera (vec3 0.0f0 0.0f0 0.0f0)
          (vec3 0.0f0 0.0f0 -1.0f0)
          (vec3 0.0f0 1.0f0 0.0f0)
          90.0f0
          aspect))

(declaim (inline %camera-dir camera-ray))
(defun %camera-dir (cam s tt)
  "The direction of CAMERA-RAY as three floats, (VALUES DX DY DZ) — per
component, so no intermediate vector is built."
  (declare (type camera cam) (type single-float s tt))
  (let ((ll (camera-lower-left cam)) (h (camera-horizontal cam))
        (v (camera-vertical cam)) (o (camera-origin cam)))
    (values (- (+ (+ (vec3-x ll) (* (vec3-x h) s)) (* (vec3-x v) tt)) (vec3-x o))
            (- (+ (+ (vec3-y ll) (* (vec3-y h) s)) (* (vec3-y v) tt)) (vec3-y o))
            (- (+ (+ (vec3-z ll) (* (vec3-z h) s)) (* (vec3-z v) tt)) (vec3-z o)))))

(defun camera-ray (cam s tt)
  "The ray through the viewport of CAM at normalized coords (S, TT) in [0, 1];
(0, 0) is the lower-left of the image, (1, 1) the upper-right."
  (declare (type camera cam) (type single-float s tt))
  (multiple-value-bind (dx dy dz) (%camera-dir cam s tt)
    (ray (camera-origin cam) (vec3 dx dy dz))))

(defmethod print-object ((cam camera) stream)
  (print-unreadable-object (cam stream :type t)
    (let ((o (camera-origin cam)) (ll (camera-lower-left cam)))
      (format stream "origin: (~a ~a ~a) lower-left: (~a ~a ~a)"
              (vec3-x o) (vec3-y o) (vec3-z o)
              (vec3-x ll) (vec3-y ll) (vec3-z ll)))))
