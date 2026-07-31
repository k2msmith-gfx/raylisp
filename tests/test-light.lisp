;;;; tests/test-light.lisp — unit tests for lights.
;;;;
;;;; Covers the POINT-LIGHT and the SPOTLIGHT (cone + penumbra), porting the
;;;; corresponding tests from ~/devel/ray/src/light.rs.

(in-package #:raylisp/test)

(def-suite light
  :description "point light and spotlight intensity."
  :in raylisp)

(in-suite light)

(test point-light-reports-its-position
  (is (vec~= (vec3 1.0 2.0 3.0)
             (light-position (point-light (vec3 1.0 2.0 3.0) (vec3 1.0 1.0 1.0))))))

(test point-light-intensity-is-direction-independent
  "A point light radiates equally in every direction: the surface point being
   shaded doesn't change the returned intensity."
  (let ((l (point-light (vec3 0.0 5.0 0.0) (vec3 0.8 0.9 1.0))))
    (is (vec~= (vec3 0.8 0.9 1.0) (light-intensity l (vec3 0.0 0.0 0.0))))
    (is (vec~= (vec3 0.8 0.9 1.0) (light-intensity l (vec3 -3.0 1.0 4.0))))))

;;; --- spotlight: cone + penumbra -------------------------------------------

(defun point-off-axis (angle-deg dist)
  "A point ANGLE-DEG off a -Z-aimed spotlight's axis, DIST from the origin."
  (let ((a (deg angle-deg)))
    (vec3 (* (sin a) dist) 0.0 (* (- (cos a)) dist))))

(defun spot ()
  "A spotlight at the origin aimed down -Z, 30-degree cone, hard cutoff."
  (spot-light (vec3 0.0 0.0 0.0) (vec3 0.0 0.0 -1.0) (vec3 1.0 1.0 1.0) 30.0 0.0))

(defun spot-with-penumbra ()
  "Same cone as SPOT, but a 10-degree penumbra: full to 20, fading to 0 by 30."
  (spot-light (vec3 0.0 0.0 0.0) (vec3 0.0 0.0 -1.0) (vec3 1.0 1.0 1.0) 30.0 10.0))

(test spot-on-axis-is-fully-lit
  (is (vec~= (vec3 1.0 1.0 1.0) (light-intensity (spot) (vec3 0.0 0.0 -5.0)))))

(test spot-far-off-axis-is-dark
  (is (color-zero-p (light-intensity (spot) (vec3 5.0 0.0 0.0)))))

(test spot-just-inside-cone-edge-is-lit
  (is (vec~= (vec3 1.0 1.0 1.0) (light-intensity (spot) (point-off-axis 29.0 5.0)))))

(test spot-just-outside-cone-edge-is-dark
  (is (color-zero-p (light-intensity (spot) (point-off-axis 31.0 5.0)))))

(test spot-reports-its-position
  (is (vec~= (vec3 1.0 2.0 3.0)
             (light-position (spot-light (vec3 1.0 2.0 3.0) (vec3 0.0 0.0 0.0)
                                         (vec3 1.0 1.0 1.0) 15.0 0.0)))))

(test spot-inside-inner-angle-fully-lit-despite-penumbra
  "15 degrees off axis is inside the 20-degree inner angle; the 20-30 penumbra
   band shouldn't dim it."
  (is (vec~= (vec3 1.0 1.0 1.0)
             (light-intensity (spot-with-penumbra) (point-off-axis 15.0 5.0)))))

(test spot-beyond-outer-angle-dark-despite-penumbra
  (is (color-zero-p (light-intensity (spot-with-penumbra) (point-off-axis 35.0 5.0)))))

(test spot-inside-penumbra-band-is-partially-lit
  "25 degrees is inside the 20-30 penumbra band, so neither full nor zero."
  (let ((c (light-intensity (spot-with-penumbra) (point-off-axis 25.0 5.0))))
    (is (> (vec3-x c) 0.0))
    (is (< (vec3-x c) 1.0))))

(test spot-penumbra-decreases-monotonically-toward-outer-angle
  "Closer to the 30-degree outer edge is dimmer than closer to the 20 inner edge."
  (let ((near-inner (vec3-x (light-intensity (spot-with-penumbra) (point-off-axis 22.0 5.0))))
        (near-outer (vec3-x (light-intensity (spot-with-penumbra) (point-off-axis 28.0 5.0)))))
    (is (> near-inner near-outer))))
