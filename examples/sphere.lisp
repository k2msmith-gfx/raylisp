;;;; examples/sphere.lisp
;;;;
;;;; A tiny standalone demo: a red sphere on a gray ground plane, lit from the
;;;; upper-right by a single point light, rendered through the default camera
;;;; and written to a viewable PPM.  This is the LAMBERTIAN render-test scene
;;;; without the assertions — the smallest end-to-end use of the pipeline.
;;;;
;;;; Run it from the repo root with:
;;;;
;;;;     sbcl --non-interactive --load examples/sphere.lisp
;;;;
;;;; It writes examples/sphere.ppm (P6).  Open it directly, or convert with
;;;; ImageMagick: `magick examples/sphere.ppm examples/sphere.png`.

(require :asdf)
(asdf:load-system "raylisp")

(defpackage #:raylisp-demo
  (:use #:cl #:raylisp))

(in-package #:raylisp-demo)

(defun render-demo (&optional (path "examples/sphere.ppm"))
  "Render the demo scene and save it to PATH.  Returns the pathname written."
  (let* ((film   (film 512 288))
         (cam    (camera-default-at-origin (film-aspect film)))
         (sphere (shape-sphere (vec3 0.0 0.0 -2.0) 0.5
                               (material (vec3 0.9 0.3 0.3))))
         (ground (shape-plane -0.5 (material (vec3 0.6 0.6 0.6))))
         (light  (point-light (vec3 3.0 3.0 1.0) (vec3 1.0 1.0 1.0)))
         (scene  (scene cam (list sphere ground) (list light))))
    (render scene film)
    (film-save-ppm film path)
    (format t "~&Wrote ~A (~Dx~D)~%"
            path (film-width film) (film-height film))
    path))

(render-demo)
