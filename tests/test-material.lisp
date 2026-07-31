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

(test material-defaults-to-opaque-non-reflective
  "A bare material takes the recursive-integrator early-out: black reflectivity
   and transparency (so RADIANCE returns local shading only), a glass IOR of
   1.5, and no dispersion."
  (let ((m (material (vec3 0.9 0.3 0.3))))
    (is (color-zero-p (material-reflectivity m)))
    (is (color-zero-p (material-transparency m)))
    (is (~= 1.5 (material-ior m)))
    (is (null (material-abbe-number m)))))

(test material-accepts-reflection-and-refraction-params
  "Reflectivity, transparency, ior, and abbe-number are carried through."
  (let ((m (material (vec3 0.0 0.0 0.0)
                     :reflectivity (vec3 0.9 0.9 0.9)
                     :transparency (vec3 1.0 1.0 1.0)
                     :ior 1.33
                     :abbe-number 36.0)))
    (is (vec~= (vec3 0.9 0.9 0.9) (material-reflectivity m)))
    (is (vec~= (vec3 1.0 1.0 1.0) (material-transparency m)))
    (is (~= 1.33 (material-ior m)))
    (is (~= 36.0 (material-abbe-number m)))))
