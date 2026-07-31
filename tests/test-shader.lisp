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

;;; --- phong & blinn-phong ---------------------------------------------------

(test phong-adds-a-white-specular-over-diffuse
  "Normal, light, and view all aligned along +Y (R.V = 1): diffuse = albedo and
   the Phong specular adds material-specular exactly on top."
  (let* ((light (point-light (vec3 0.0 5.0 0.0) (vec3 1.0 1.0 1.0)))
         (scn   (scene nil '() (list light)))
         (mat   (material (vec3 0.8 0.2 0.2) :specular (vec3 1.0 1.0 1.0) :shininess 32.0))
         (h     (hit 1.0 (vec3 0.0 0.0 0.0) (vec3 0.0 1.0 0.0) mat))
         ;; Camera overhead looking straight down: view-dir = +Y.
         (view  (ray (vec3 0.0 5.0 0.0) (vec3 0.0 -1.0 0.0))))
    ;; diffuse (0.8 0.2 0.2) + white specular (1 1 1)
    (is (vec~= (vec3 1.8 1.2 1.2) (shade +phong+ scn view h)))))

(test blinn-phong-adds-a-white-specular-over-diffuse
  "Same aligned geometry (N.H = 1): Blinn-Phong likewise lands albedo + specular."
  (let* ((light (point-light (vec3 0.0 5.0 0.0) (vec3 1.0 1.0 1.0)))
         (scn   (scene nil '() (list light)))
         (mat   (material (vec3 0.8 0.2 0.2) :specular (vec3 1.0 1.0 1.0) :shininess 32.0))
         (h     (hit 1.0 (vec3 0.0 0.0 0.0) (vec3 0.0 1.0 0.0) mat))
         (view  (ray (vec3 0.0 5.0 0.0) (vec3 0.0 -1.0 0.0))))
    (is (vec~= (vec3 1.8 1.2 1.2) (shade +blinn-phong+ scn view h)))))

(test specular-highlight-is-not-tinted-by-albedo
  "The highlight takes material-specular, not albedo: a red-albedo surface with
   zero blue still gets a full white specular lift in its blue channel."
  (let* ((light (point-light (vec3 0.0 5.0 0.0) (vec3 1.0 1.0 1.0)))
         (scn   (scene nil '() (list light)))
         (mat   (material (vec3 0.8 0.2 0.0) :specular (vec3 1.0 1.0 1.0) :shininess 32.0))
         (h     (hit 1.0 (vec3 0.0 0.0 0.0) (vec3 0.0 1.0 0.0) mat))
         (view  (ray (vec3 0.0 5.0 0.0) (vec3 0.0 -1.0 0.0))))
    ;; blue: 0 diffuse + 1.0 specular = 1.0, despite the albedo having no blue
    (is (~= 1.0 (vec3-z (shade +phong+ scn view h))))))

(test back-facing-surface-gets-no-specular
  "cos theta <= 0 skips the light entirely (diffuse and specular), leaving only
   the ambient floor — black here."
  (let* ((light (point-light (vec3 0.0 5.0 0.0) (vec3 1.0 1.0 1.0)))
         (scn   (scene nil '() (list light)))
         (mat   (material (vec3 0.8 0.2 0.2) :specular (vec3 1.0 1.0 1.0)))
         (h     (hit 1.0 (vec3 0.0 0.0 0.0) (vec3 0.0 -1.0 0.0) mat))
         (view  (ray (vec3 0.0 5.0 0.0) (vec3 0.0 -1.0 0.0))))
    (is (vec~= +black+ (shade +phong+ scn view h)))
    (is (vec~= +black+ (shade +blinn-phong+ scn view h)))))

(test blinn-phong-highlight-is-wider-than-phong-at-the-same-angle
  "At an off-mirror view angle both add a white specular, but Blinn-Phong's N.H
   lobe is wider than Phong's R.V lobe, so it stays brighter.  L = (0.6,0.8,0),
   V = +Y; blue albedo is 0 so the z channel is pure specular."
  (let* ((light (point-light (vec3 3.0 4.0 0.0) (vec3 1.0 1.0 1.0)))
         (scn   (scene nil '() (list light)))
         (mat   (material (vec3 0.8 0.2 0.0) :specular (vec3 1.0 1.0 1.0) :shininess 32.0))
         (h     (hit 1.0 (vec3 0.0 0.0 0.0) (vec3 0.0 1.0 0.0) mat))
         (view  (ray (vec3 0.0 5.0 0.0) (vec3 0.0 -1.0 0.0)))
         (p (vec3-z (shade +phong+ scn view h)))
         (b (vec3-z (shade +blinn-phong+ scn view h))))
    (is (> p 0.0))
    (is (> b p))))
