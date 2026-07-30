;;;; package.lisp

(defpackage #:raylisp
  (:use #:cl)
  (:export #:vec3 #:vec3-x #:vec3-y #:vec3-z
           #:v+ #:v- #:v* #:dot #:cross
           #:length-squared #:vec-length #:normalize
           ;; quat
           #:quat #:quat-x #:quat-y #:quat-z #:quat-w #:quat-from-axis-angle
           ;; mat4
           #:mat4 #:mref #:mat4-identity #:mat4-from-translation
           #:mat4-from-scale #:mat4-from-quat #:mat4-mul #:mat4-inverse
           #:transform-point #:transform-vector
           ;; ray
           #:ray #:ray-origin #:ray-direction #:ray-at #:ray-transform))
