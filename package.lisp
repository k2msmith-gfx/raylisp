;;;; package.lisp

(defpackage #:raylisp
  (:use #:cl)
  (:export #:vec3 #:vec3-x #:vec3-y #:vec3-z
           #:v+ #:v- #:v* #:vmul #:dot #:cross
           #:length-squared #:vec-length #:normalize #:normalize-or-zero
           #:reflect #:refract
           ;; quat
           #:quat #:quat-x #:quat-y #:quat-z #:quat-w #:quat-from-axis-angle
           ;; mat4
           #:mat4 #:mref #:mat4-identity #:mat4-from-translation
           #:mat4-from-scale #:mat4-from-quat #:mat4-mul #:mat4-inverse
           #:mat4-from-scale-rotation-translation
           #:transform-point #:transform-vector #:transform-normal
           ;; ray
           #:ray #:ray-origin #:ray-direction #:ray-at #:ray-transform
           ;; aabb
           #:aabb #:aabb-min #:aabb-max #:aabb-empty #:aabb-contains
           #:aabb-corners #:aabb-from-points #:aabb-transformed #:aabb-union
           #:aabb-centroid #:aabb-surface-area #:aabb-hit
           ;; geometry protocol + hit records
           #:geometry #:intersect-local #:occluded-local #:local-bounds
           #:is-infinite-p
           #:local-hit #:local-hit-tt #:local-hit-point #:local-hit-normal
           #:hit #:hit-tt #:hit-point #:hit-normal #:hit-material
           ;; sphere
           #:sphere #:+sphere+
           ;; plane
           #:plane #:+plane+ #:+plane-up+
           ;; rect
           #:rect #:+rect+
           ;; cuboid
           #:cuboid #:+cuboid+
           ;; shape
           #:shape #:make-shape #:shape-world-from-local #:shape-local-from-world
           #:shape-bounds #:shape-geometry #:shape-material #:shape-infinite-p
           #:shape-intersect #:shape-hit-local #:shape-finish-hit
           #:shape-occluded #:shape-sphere #:shape-plane
           ;; color
           #:color #:+black+ #:color-zero-p
           ;; camera
           #:camera #:camera-origin #:camera-ray #:camera-default-at-origin
           ;; film
           #:film #:film-width #:film-height #:film-aspect
           #:film-pixel #:film-set-pixel #:film-clear #:film-pixels
           #:film-to-ppm #:film-save-ppm
           ;; light
           #:light #:light-position #:light-intensity #:point-light #:spot-light
           ;; material
           #:material #:material-albedo #:material-specular #:material-shininess
           #:material-reflectivity #:material-transparency #:material-ior
           #:material-abbe-number #:material-shader #:material-p
           ;; scene
           #:scene #:scene-camera #:scene-shapes #:scene-lights #:scene-ambient
           #:scene-sky-bottom #:scene-sky-top #:scene-max-depth
           #:+default-max-depth+ #:scene-intersect #:scene-occluded
           ;; shader
           #:shader #:shade #:normal-as-color #:+normal-as-color+
           #:lambertian #:+lambertian+ #:phong #:+phong+
           #:blinn-phong #:+blinn-phong+
           ;; render
           #:render #:render-parallel #:radiance #:refracted-radiance
           #:refract-dir #:dispersion-iors #:sky-color
           ;; scenes
           #:demo-scene))
