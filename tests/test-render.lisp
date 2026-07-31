;;;; tests/test-render.lisp — integration tests for the render loop.
;;;;
;;;; Mirrors the render.rs tests, but reads the FILM's float pixels directly
;;;; (rather than decoding a saved PNG) and adds a PPM file round-trip.  Reuses
;;;; READ-FILE-OCTETS / OCTETS= from test-film.lisp (same test package).

(in-package #:raylisp/test)

(def-suite render
  :description "end-to-end render loop: geometry, shading, background, output."
  :in raylisp)

(in-suite render)

(test render-sphere-with-normal-shader
  "A unit sphere at (0,0,-2) r=0.5 under the default camera, shaded by
   NORMAL-AS-COLOR: the frame center hits near the +Z pole (blue ~1, R ~0.5),
   red grows toward +x, green grows toward the top (the render's y-flip), and
   the corner falls through to a dimmer sky."
  (let* ((film   (film 256 144))
         (cam    (camera-default-at-origin (film-aspect film)))
         (mat    (material (vec3 1.0 1.0 1.0) :shader +normal-as-color+))
         (sphere (shape-sphere (vec3 0.0 0.0 -2.0) 0.5 mat))
         (scn    (scene cam (list sphere) '())))
    (render scn film)
    (let ((center (film-pixel film 128 72))
          (right  (film-pixel film 138 72))
          (left   (film-pixel film 118 72))
          (up     (film-pixel film 128 62))
          (down   (film-pixel film 128 82))
          (corner (film-pixel film 0 0)))
      (is (> (vec3-z center) 0.9))                      ; near +Z pole -> blue ~1
      (is (< (abs (- (vec3-x center) 0.5)) 0.06))       ; R ~0.5 at the pole
      (is (> (vec3-x right) (vec3-x center)))           ; +x normal -> more red
      (is (< (vec3-x left)  (vec3-x center)))
      (is (> (vec3-y up)    (vec3-y center)))           ; y-flip: top -> +y -> more green
      (is (< (vec3-y down)  (vec3-y center)))
      (is (< (vec3-z corner) (vec3-z center))))))       ; corner is sky, not the pole

(test render-sphere-with-lambertian-shader
  "A red sphere on a gray ground plane, lit from the upper-right.  Checks the
   diffuse model end to end: the lit side outshines the dark side (which falls
   to ~black with no ambient), red dominates the sphere, the sky is blue, and
   the ground reads as lit gray."
  (let* ((film   (film 256 144))
         (cam    (camera-default-at-origin (film-aspect film)))
         (sphere (shape-sphere (vec3 0.0 0.0 -2.0) 0.5 (material (vec3 0.9 0.3 0.3))))
         (ground (shape-plane -0.5 (material (vec3 0.6 0.6 0.6))))
         (light  (point-light (vec3 3.0 3.0 1.0) (vec3 1.0 1.0 1.0)))
         (scn    (scene cam (list sphere ground) (list light))))
    (render scn film)
    (let ((center (film-pixel film 128 72))
          (lit    (film-pixel film 138 62))   ; world +x/+y side (toward light)
          (dark   (film-pixel film 118 82))   ; world -x/-y side (away from light)
          (sky    (film-pixel film 0 0))
          (ground-px (film-pixel film 255 143)))
      ;; sphere center is reddish
      (is (> (vec3-x center) (vec3-y center)))
      (is (> (vec3-x center) (vec3-z center)))
      ;; lit side brighter than the dark side
      (is (> (vec3-x lit) (vec3-x dark)))
      ;; dark side faces away -> cos <= 0 -> ~black (no ambient)
      (is (< (vec-length dark) 0.05))
      ;; red albedo dominates at the lit point
      (is (> (vec3-x lit) (vec3-y lit)))
      (is (> (vec3-x lit) (vec3-z lit)))
      ;; sky is blue-dominant
      (is (> (vec3-z sky) (vec3-x sky)))
      ;; ground is lit gray: R ~ B, and not black
      (is (< (abs (- (vec3-x ground-px) (vec3-z ground-px))) 0.1))
      (is (> (vec3-x ground-px) 0.05)))))

(test render-writes-a-readable-ppm-file
  "The whole pipeline to disk: render a small scene, save P6, and confirm the
   file's header and byte count."
  (let* ((film (film 64 36))
         (cam  (camera-default-at-origin (film-aspect film)))
         (scn  (scene cam
                      (list (shape-sphere (vec3 0.0 0.0 -2.0) 0.5 (material (vec3 0.9 0.3 0.3))))
                      (list (point-light (vec3 3.0 3.0 1.0) (vec3 1.0 1.0 1.0))))))
    (render scn film)
    (uiop:with-temporary-file (:pathname path :type "ppm")
      (film-save-ppm film path)
      (let* ((bytes  (read-file-octets path))
             (header (format nil "P6~%64 36~%255~%")))
        (is (octets= (subseq bytes 0 (length header)) header))
        (is (= (length bytes) (+ (length header) (* 64 36 3))))))))

;;; --- recursive integrator: reflection ------------------------------------
;;;
;;; These drive RADIANCE directly (with a hand-built ray and the scene's own
;;; MAX-DEPTH), mirroring render.rs's unit tests for the recursion, rather than
;;; going through the whole pixel loop.

(defun rotated-plane (translation axis degrees material)
  "The canonical plane (y = 0, normal +Y) placed by TRANSLATION then rotated
DEGREES about AXIS — the parity analog of render.rs's
`Mat4::from_translation(..) * Mat4::from_rotation_*(..)` tilted walls."
  (make-shape (mat4-mul (mat4-from-translation translation)
                        (mat4-from-quat (quat-from-axis-angle axis (deg degrees))))
              +plane+ material))

(test zero-reflectivity-matches-direct-shading-only
  "Regression guard for the recursion refactor: a material with the default
   (zero) reflectivity and transparency must take the early-out and return
   *exactly* what SHADE alone produces — no recursive bounce.  This keeps every
   pre-recursion render test a free regression harness."
  (let* ((sphere (shape-sphere (vec3 0.0 0.0 -2.0) 0.5 (material (vec3 0.9 0.3 0.3))))
         (light  (point-light (vec3 3.0 3.0 1.0) (vec3 1.0 1.0 1.0)))
         (cam    (camera-default-at-origin 1.0))
         (scn    (scene cam (list sphere) (list light) :ambient (vec3 0.1 0.1 0.1)))
         (ray    (ray (vec3 0.0 0.0 0.0) (vec3 0.0 0.0 -1.0)))
         (hit    (scene-intersect scn ray)))
    (is (vec~= (shade +lambertian+ scn ray hit)
               (radiance scn ray (scene-max-depth scn))))))

(test mirror-reflects-known-color-into-predictable-ray
  "A 45°-tilted mirror (reflectivity 1) at (0,0,-2) bounces a straight -Z ray
   up +Y into a target sphere.  Ambient-only lighting makes the sphere's shade
   exactly ambient*albedo; the mirror's black albedo * (1-k=0) suppresses its
   own local term, so the result is exactly the target color."
  (let* ((mirror (rotated-plane (vec3 0.0 0.0 -2.0) (vec3 1.0 0.0 0.0) 45.0
                                (material (vec3 0.0 0.0 0.0)
                                          :reflectivity (vec3 1.0 1.0 1.0))))
         (target-color (vec3 0.8 0.2 0.9))
         (target (shape-sphere (vec3 0.0 5.0 -2.0) 1.0 (material target-color)))
         (cam    (camera-default-at-origin 1.0))
         (scn    (scene cam (list mirror target) '() :ambient (vec3 1.0 1.0 1.0)))
         (ray    (ray (vec3 0.0 0.0 0.0) (vec3 0.0 0.0 -1.0)))
         (got    (radiance scn ray (scene-max-depth scn))))
    (is (vec~= target-color got 1e-4))))

(test two-facing-mirrors-terminate-without-overflow
  "Two parallel mirrors (reflectivity 1) facing each other; a ray fired between
   them bounces forever in principle.  The MAX-DEPTH cap must cut it off: with
   no lights or ambient every local term is black, so the recursion bottoms out
   at depth 0 and returns black (rather than stack-overflowing)."
  (let* ((mirror-mat (material (vec3 0.0 0.0 0.0) :reflectivity (vec3 1.0 1.0 1.0)))
         (left   (rotated-plane (vec3 -1.0 0.0 0.0) (vec3 0.0 0.0 1.0) -90.0 mirror-mat))
         (right  (rotated-plane (vec3  1.0 0.0 0.0) (vec3 0.0 0.0 1.0)  90.0 mirror-mat))
         (cam    (camera-default-at-origin 1.0))
         (scn    (scene cam (list left right) '()))
         (ray    (ray (vec3 0.0 0.0 0.0) (vec3 1.0 0.0 0.0)))
         (got    (radiance scn ray (scene-max-depth scn))))
    (is (color-zero-p got))))

;;; --- recursive integrator: refraction & dispersion -----------------------

(test refract-dir-bends-toward-normal-matching-snells-law
  "Entering denser glass (ior 1.5) at 45°.  Oracle is Snell's law by hand,
   independent of REFRACT-DIR's formula — checks the physics, not self-agreement."
  (let* ((ior      1.5)
         (theta-i  (deg 45.0))
         (normal   (vec3 0.0 1.0 0.0))
         (incident (vec3 (sin theta-i) (- (cos theta-i)) 0.0))
         (got      (refract-dir incident normal ior))
         (theta-t  (asin (/ (sin theta-i) ior)))
         (expected (vec3 (sin theta-t) (- (cos theta-t)) 0.0)))
    (is (not (null got)))
    (is (vec~= expected got))
    (is (< theta-t theta-i))))              ; denser medium bends toward normal

(test refract-dir-returns-nil-past-critical-angle
  "Exiting glass (ior 1.5) at 60°, past the critical angle (~41.8°): total
   internal reflection, so REFRACT-DIR returns NIL rather than a transmitted ray.
   A positive NORMAL·INCIDENT marks the exiting case."
  (let* ((ior      1.5)
         (theta-i  (deg 60.0))
         (normal   (vec3 0.0 1.0 0.0))
         (incident (vec3 (sin theta-i) (cos theta-i) 0.0)))
    (is (null (refract-dir incident normal ior)))))

(test dispersion-iors-green-channel-matches-input-ior
  "By construction (A solved so n(LAMBDA_D) = ior) the green/reference channel
   reproduces the input IOR exactly, whatever the Abbe number."
  (multiple-value-bind (r g b) (dispersion-iors 1.517 64.17)
    (declare (ignore r b))
    (is (~= 1.517 g 1e-4))))

(test dispersion-iors-orders-channels-by-wavelength
  "Normal dispersion: blue bends more than red (higher IOR).  Checked against
   real BK7 crown glass (published n_C ~1.5143, n_F ~1.5224)."
  (multiple-value-bind (r g b) (dispersion-iors 1.517 64.17)
    (is (< r g))
    (is (< g b))
    (is (~= 1.5143 r 1e-3))
    (is (~= 1.5224 b 1e-3))))

(test dispersion-iors-lower-abbe-number-means-more-spread
  "Flint glass (Abbe ~36, more dispersive) splits its channels wider than crown
   glass (Abbe ~64) at the same base IOR."
  (multiple-value-bind (rc gc bc) (dispersion-iors 1.517 64.17)
    (declare (ignore gc))
    (multiple-value-bind (rf gf bf) (dispersion-iors 1.517 36.0)
      (declare (ignore gf))
      (is (> (- bf rf) (- bc rc))))))

(test glass-plane-refracts-known-color-into-predictable-ray
  "A glass plane (transparency 1) facing the camera head-on at (0,0,-2).  At
   normal incidence Snell's law bends nothing, so a straight -Z ray passes
   through undeflected and picks up the target sphere behind it — the refraction
   analog of the mirror test."
  (let* ((glass  (rotated-plane (vec3 0.0 0.0 -2.0) (vec3 1.0 0.0 0.0) 90.0
                                (material (vec3 0.0 0.0 0.0)
                                          :transparency (vec3 1.0 1.0 1.0) :ior 1.5)))
         (target-color (vec3 0.8 0.2 0.9))
         (target (shape-sphere (vec3 0.0 0.0 -5.0) 1.0 (material target-color)))
         (cam    (camera-default-at-origin 1.0))
         (scn    (scene cam (list glass target) '() :ambient (vec3 1.0 1.0 1.0)))
         (ray    (ray (vec3 0.0 0.0 0.0) (vec3 0.0 0.0 -1.0)))
         (got    (radiance scn ray (scene-max-depth scn))))
    (is (vec~= target-color got 1e-4))))

(test dispersion-splits-refracted-ray-into-per-channel-directions
  "A horizontal glass plane at y=-2 hit at 45°, with nothing behind it, so the
   refracted rays fly into open sky — SKY-COLOR is then a free per-channel
   oracle.  An extreme Abbe number (5.0) gives a large, easy-to-assert split;
   each result channel should match SKY-COLOR at that channel's own
   independently-derived (Snell-by-hand) refracted direction."
  (let* ((ior     1.5)
         (abbe    5.0)
         (glass   (shape-plane -2.0 (material (vec3 0.0 0.0 0.0)
                                              :transparency (vec3 1.0 1.0 1.0)
                                              :ior ior :abbe-number abbe)))
         (cam     (camera-default-at-origin 1.0))
         (scn     (scene cam (list glass) '()))
         (theta-i (deg 45.0))
         (ray     (ray (vec3 0.0 0.0 0.0) (vec3 (sin theta-i) (- (cos theta-i)) 0.0)))
         (got     (radiance scn ray (scene-max-depth scn))))
    (multiple-value-bind (ior-r ior-g ior-b) (dispersion-iors ior abbe)
      (flet ((expected-channel (channel-ior accessor)
               (let* ((theta-t (asin (/ (sin theta-i) channel-ior)))
                      (dir (vec3 (sin theta-t) (- (cos theta-t)) 0.0)))
                 (funcall accessor (sky-color scn (ray (vec3 0.0 0.0 0.0) dir))))))
        (let ((expected (color (expected-channel ior-r #'vec3-x)
                               (expected-channel ior-g #'vec3-y)
                               (expected-channel ior-b #'vec3-z))))
          (is (vec~= expected got 1e-3))
          ;; Sanity: the channels really did take different paths.
          (is (> (abs (- (vec3-x expected) (vec3-z expected))) 0.1)))))))
