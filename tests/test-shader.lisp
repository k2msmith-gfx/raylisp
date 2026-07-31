;;;; tests/test-shader.lisp — unit tests for the shading models.
;;;;
;;;; The heart of this increment: NORMAL-AS-COLOR (debug) and LAMBERTIAN
;;;; (diffuse + shadow rays + ambient floor), tested on hand-built hits and
;;;; scenes rather than via a full render.

(in-package #:raylisp/test)

(def-suite shader
  :description "normal-as-color and lambertian shading."
  :in raylisp)

(in-suite shader)

(defun a-hit (normal &optional (material (material (vec3 0.8 0.2 0.2))))
  "A hit at the origin with the given NORMAL and MATERIAL (t and point are
irrelevant to most shading checks)."
  (hit 1.0 (vec3 0.0 0.0 0.0) normal material))

;;; --- normal-as-color -------------------------------------------------------

(test normal-as-color-maps-normal-into-rgb
  "Each normal component maps from [-1,1] to [0,1]: N -> 0.5*(N+1)."
  (is (vec~= (vec3 0.5 0.5 1.0)
             (shade +normal-as-color+ nil nil (a-hit (vec3 0.0 0.0 1.0)))))
  (is (vec~= (vec3 1.0 0.5 0.5)
             (shade +normal-as-color+ nil nil (a-hit (vec3 1.0 0.0 0.0)))))
  (is (vec~= (vec3 0.5 0.5 0.0)
             (shade +normal-as-color+ nil nil (a-hit (vec3 0.0 0.0 -1.0))))))

;;; --- lambertian ------------------------------------------------------------

(test lambertian-head-on-light-yields-albedo
  "Surface facing straight at a white light (cos theta = 1) reflects its full
   albedo (no ambient, no occluders)."
  (let* ((light (point-light (vec3 0.0 5.0 0.0) (vec3 1.0 1.0 1.0)))
         (scn   (scene nil '() (list light)))
         (color (shade +lambertian+ scn nil (a-hit (vec3 0.0 1.0 0.0)))))
    (is (vec~= (vec3 0.8 0.2 0.2) color))))

(test lambertian-tints-light-by-albedo-and-intensity
  "The diffuse term is albedo * intensity * cos: a dim colored light scales
   and tints the result."
  (let* ((light (point-light (vec3 0.0 5.0 0.0) (vec3 0.5 0.5 0.5)))
         (scn   (scene nil '() (list light)))
         (color (shade +lambertian+ scn nil
                       (a-hit (vec3 0.0 1.0 0.0) (material (vec3 1.0 0.4 0.2))))))
    ;; (1.0 0.4 0.2) * 0.5 * 1.0
    (is (vec~= (vec3 0.5 0.2 0.1) color))))

(test lambertian-cosine-falloff-dims-oblique-light
  "A light at a glancing angle contributes less than a head-on one."
  (let* ((light (point-light (vec3 0.0 5.0 0.0) (vec3 1.0 1.0 1.0)))
         (scn   (scene nil '() (list light)))
         ;; normal tilted 45 deg toward +x: cos theta with the +Y light is ~0.707
         (tilted (normalize (vec3 1.0 1.0 0.0)))
         (head   (vec3-x (shade +lambertian+ scn nil (a-hit (vec3 0.0 1.0 0.0)))))
         (obliq  (vec3-x (shade +lambertian+ scn nil (a-hit tilted)))))
    (is (< obliq head))
    (is (~= (* 0.8 (/ (sqrt 2.0) 2.0)) obliq))))   ; albedo.x * cos45

(test lambertian-back-facing-surface-is-unlit
  "A surface whose normal faces away from the only light (cos theta <= 0) gets
   no diffuse term; with no ambient it is black."
  (let* ((light (point-light (vec3 0.0 5.0 0.0) (vec3 1.0 1.0 1.0)))
         (scn   (scene nil '() (list light)))
         (color (shade +lambertian+ scn nil (a-hit (vec3 0.0 -1.0 0.0)))))
    (is (vec~= +black+ color))))

(test lambertian-ambient-floor-lifts-unlit-surfaces
  "Scene ambient * albedo is added even where no light reaches — the only
   contribution on a back-facing surface."
  (let* ((scn   (scene nil '() '() :ambient (vec3 0.2 0.2 0.2)))
         (color (shade +lambertian+ scn nil
                       (a-hit (vec3 0.0 -1.0 0.0) (material (vec3 0.5 0.5 0.5))))))
    (is (vec~= (vec3 0.1 0.1 0.1) color))))         ; 0.2 * 0.5

(test lambertian-shadow-ray-drops-occluded-light
  "An occluder between the surface and the light zeroes that light's diffuse
   term; with no ambient, the point falls to black."
  (let* ((light    (point-light (vec3 0.0 5.0 0.0) (vec3 1.0 1.0 1.0)))
         ;; blocker sphere centered on the segment from the hit (origin) to the
         ;; light: along dir (0,5,0) the light is at t=1; the sphere at (0,2,0)
         ;; r=1 is crossed around t=0.4, inside (1e-3, 1).
         (blocker  (shape-sphere (vec3 0.0 2.0 0.0) 1.0 (material (vec3 1.0 1.0 1.0))))
         (scn      (scene nil (list blocker) (list light)))
         (lit      (shade +lambertian+ (scene nil '() (list light)) nil
                          (a-hit (vec3 0.0 1.0 0.0))))
         (shadowed (shade +lambertian+ scn nil (a-hit (vec3 0.0 1.0 0.0)))))
    (is (vec~= (vec3 0.8 0.2 0.2) lit))             ; unobstructed control
    (is (vec~= +black+ shadowed))))                 ; same hit, now in shadow
