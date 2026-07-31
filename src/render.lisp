;;;; src/render.lisp
;;;;
;;;; The render loop: walk every pixel of a FILM, shoot a camera ray, and write
;;;; a color.  Mirrors the direct-lighting core of ~/devel/ray/src/render.rs.
;;;;
;;;; One sample per pixel (no anti-aliasing).  Each hit is shaded by its own
;;;; material's shader (SHADE); ray misses shade as a vertical sky gradient.
;;;; The Rust RADIANCE also recurses through mirror reflections and refraction
;;;; (keyed off material reflectivity/transparency); that integrator — and the
;;;; Rayon-parallel pixel loop — are later increments.  This loop is a plain
;;;; serial double loop doing direct lighting only.

(in-package #:raylisp)

(defun sky-color (scene ray)
  "Background color for a ray that hits nothing: a vertical lerp between the
scene's SKY-BOTTOM (horizon) and SKY-TOP (zenith), driven by the ray
direction's y component."
  (let* ((dir (normalize (ray-direction ray)))
         (a   (* 0.5f0 (+ (vec3-y dir) 1.0f0))))     ; map [-1, 1] -> [0, 1]
    (v+ (v* (scene-sky-bottom scene) (- 1.0f0 a))
        (v* (scene-sky-top scene) a))))

(defun radiance (scene ray)
  "The color seen along RAY: the closest hit shaded by its material's shader,
or the sky color on a miss.  A material's NIL shader resolves to the default
+LAMBERTIAN+."
  (let ((hit (scene-intersect scene ray)))
    (if hit
        (let* ((mat (hit-material hit))
               (shader (or (and (material-p mat) (material-shader mat))
                           +lambertian+)))
          (shade shader scene ray hit))
        (sky-color scene ray))))

(defun render (scene film)
  "Render SCENE into FILM, one sample per pixel.  Returns FILM."
  (let* ((cam   (scene-camera scene))
         (w     (film-width film))
         (h     (film-height film))
         (inv-w (/ 1.0f0 (float w 1.0f0)))
         (inv-h (/ 1.0f0 (float h 1.0f0))))
    (dotimes (y h)
      (dotimes (x w)
        ;; Sample at the pixel center; flip y because the film has (0, 0) at
        ;; the top-left while the camera's t = 0 is the bottom of the image.
        (let* ((s   (* (+ x 0.5f0) inv-w))
               (tt  (- 1.0f0 (* (+ y 0.5f0) inv-h)))
               (ray (camera-ray cam s tt)))
          (film-set-pixel film x y (radiance scene ray))))))
  film)
