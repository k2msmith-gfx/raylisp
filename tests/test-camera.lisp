;;;; tests/test-camera.lisp — unit tests for the pinhole camera.
;;;;
;;;; Mirrors the `#[cfg(test)] mod tests` in ~/devel/ray/src/camera.rs.  Every
;;;; test reads a ray direction as (ray-at r 1.0) - origin (== the un-normalized
;;;; direction), then normalizes, matching the Rust `r.eval(1.0) - origin`.

(in-package #:raylisp/test)

(def-suite camera
  :description "pinhole camera ray generation."
  :in raylisp)

(in-suite camera)

(defun ray-dir (cam s tt)
  "Unit direction of CAM's ray through (S, TT) — the Rust
   `(cam.ray(s,t).eval(1.0) - cam.origin()).normalize()`."
  (let ((r (camera-ray cam s tt)))
    (normalize (v- (ray-at r 1.0) (camera-origin cam)))))

(test center-ray-points-forward
  "Looking down -Z, the center ray points at -Z."
  (let ((cam (camera-default-at-origin (/ 16.0 9.0))))
    (is (vec~= (vec3 0.0 0.0 -1.0) (ray-dir cam 0.5 0.5)))))

(test corner-rays-differ
  "The lower-left and upper-right corner rays land far apart."
  (let* ((cam (camera-default-at-origin 1.0))
         (ll (ray-at (camera-ray cam 0.0 0.0) 1.0))
         (ur (ray-at (camera-ray cam 1.0 1.0) 1.0)))
    (is (> (vec-length (v- ll ur)) 0.1))))

(test four-corner-rays-default
  "Default camera (vfov=90, aspect=1): corners point at (+/-1,+/-1,-1) normalized."
  (let* ((cam (camera-default-at-origin 1.0))
         (inv (/ 1.0 (sqrt 3.0))))
    (is (vec~= (vec3 (- inv) (- inv) (- inv)) (ray-dir cam 0.0 0.0)))  ; lower-left
    (is (vec~= (vec3    inv  (- inv) (- inv)) (ray-dir cam 1.0 0.0)))  ; lower-right
    (is (vec~= (vec3 (- inv)    inv  (- inv)) (ray-dir cam 0.0 1.0)))  ; upper-left
    (is (vec~= (vec3    inv     inv  (- inv)) (ray-dir cam 1.0 1.0))))) ; upper-right

(test corner-rays-symmetric-about-center
  "Corner rays mirror across the camera axes (sign symmetries; RAY-AT
   normalizes, so we check components, not vector averages)."
  (let* ((cam (camera-default-at-origin (/ 16.0 9.0)))
         (ll (ray-dir cam 0.0 0.0))
         (lr (ray-dir cam 1.0 0.0))
         (ul (ray-dir cam 0.0 1.0))
         (ur (ray-dir cam 1.0 1.0)))
    ;; diagonals: x and y negate, z matches
    (is (~= 0.0 (+ (vec3-x ll) (vec3-x ur))))
    (is (~= 0.0 (+ (vec3-y ll) (vec3-y ur))))
    (is (~= 0.0 (- (vec3-z ll) (vec3-z ur))))
    (is (~= 0.0 (+ (vec3-x lr) (vec3-x ul))))
    (is (~= 0.0 (+ (vec3-y lr) (vec3-y ul))))
    (is (~= 0.0 (- (vec3-z lr) (vec3-z ul))))
    ;; left/right pairs: x negates, y and z match
    (is (~= 0.0 (+ (vec3-x ll) (vec3-x lr))))
    (is (~= 0.0 (- (vec3-y ll) (vec3-y lr))))
    (is (~= 0.0 (- (vec3-z ll) (vec3-z lr))))
    ;; bottom/top pairs: y negates, x and z match
    (is (~= 0.0 (+ (vec3-y ll) (vec3-y ul))))
    (is (~= 0.0 (- (vec3-x ll) (vec3-x ul))))
    (is (~= 0.0 (- (vec3-z ll) (vec3-z ul))))))

(test corner-rays-respect-aspect-ratio
  "A wider aspect widens the horizontal spread while leaving the vertical
   (fixed 90-degree vfov) alone."
  (let* ((square (camera-default-at-origin 1.0))
         (wide   (camera-default-at-origin 2.0))
         (sq-left  (ray-dir square 0.0 0.5))
         (sq-right (ray-dir square 1.0 0.5))
         (sq-bot   (ray-dir square 0.5 0.0))
         (sq-top   (ray-dir square 0.5 1.0))
         (w-left   (ray-dir wide 0.0 0.5))
         (w-right  (ray-dir wide 1.0 0.5))
         (w-bot    (ray-dir wide 0.5 0.0))
         (w-top    (ray-dir wide 0.5 1.0)))
    ;; horizontal angle widens with aspect -> dot shrinks
    (is (< (dot w-left w-right) (dot sq-left sq-right)))
    ;; vertical angle is unchanged
    (is (~= (dot sq-bot sq-top) (dot w-bot w-top)))
    ;; 90-degree vfov -> bottom and top center-edge rays are perpendicular
    (is (~= 0.0 (dot sq-bot sq-top)))))
