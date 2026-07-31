;;;; tests/test-material.lisp — unit tests for the material bundle.

(in-package #:raylisp/test)

(def-suite material
  :description "material construction and defaults."
  :in raylisp)

(in-suite material)

(test material-defaults-to-plastic-lambertian
  "A bare material keeps the given albedo, a neutral 0.5 specular, shininess
   32, and a NIL shader (meaning the renderer's default, Lambertian)."
  (let ((m (material (vec3 0.9 0.3 0.3))))
    (is (vec~= (vec3 0.9 0.3 0.3) (material-albedo m)))
    (is (vec~= (vec3 0.5 0.5 0.5) (material-specular m)))
    (is (~= 32.0 (material-shininess m)))
    (is (null (material-shader m)))))

(test material-accepts-explicit-shader-and-specular
  (let ((m (material (vec3 1.0 1.0 1.0)
                     :specular (vec3 1.0 1.0 1.0)
                     :shininess 128.0
                     :shader +normal-as-color+)))
    (is (vec~= (vec3 1.0 1.0 1.0) (material-specular m)))
    (is (~= 128.0 (material-shininess m)))
    (is (eq +normal-as-color+ (material-shader m)))))
