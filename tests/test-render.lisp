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
