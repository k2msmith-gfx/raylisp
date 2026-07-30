;;;; package.lisp

(defpackage #:raylisp
  (:use #:cl)
  (:export #:vec3 #:vec3-x #:vec3-y #:vec3-z
           #:v+ #:v- #:v* #:dot #:cross
           #:length-squared #:vec-length #:normalize
           ;; ray
           #:ray #:ray-origin #:ray-direction #:ray-at))
