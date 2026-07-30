;;;; raylisp.asd

(asdf:defsystem "raylisp"
  :description "A Common Lisp raytracer experiment (SBCL)."
  :author "Kevin Smith"
  :license "MIT"
  :version "0.0.1"
  :depends-on ("alexandria")
  :serial t
  :components ((:file "package")
               (:module "src"
                :serial t
                :components ((:file "vec3")))))
