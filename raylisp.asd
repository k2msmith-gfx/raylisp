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
                :components ((:file "vec3")
                             (:file "quat")
                             (:file "mat4")
                             (:file "ray")
                             (:file "aabb")
                             (:file "geometry")
                             (:file "sphere")
                             (:file "plane")
                             (:file "rect")
                             (:file "cuboid")
                             (:file "shape")
                             (:file "color")
                             (:file "camera")
                             (:file "film")
                             (:file "light")
                             (:file "material")
                             ;; Scene queries, shaders and integrator: one
                             ;; file compiled as one block, so calls among
                             ;; them are direct and pass floats in registers
                             ;; (see the head of the file).  SBCL only honours
                             ;; block compilation when asked to.
                             (:file "render"
                              :around-compile
                              (lambda (compile)
                                (let ((sb-ext:*block-compile-default* t))
                                  (funcall compile))))
                             (:file "scenes"))))
  ;; `(asdf:test-system "raylisp")` is our `cargo test`: it loads and runs the
  ;; companion test system below.
  :in-order-to ((test-op (test-op "raylisp/test"))))

(asdf:defsystem "raylisp/test"
  :description "FiveAM tests for raylisp — one suite per source module."
  :depends-on ("raylisp" "fiveam")
  :serial t
  :components ((:module "tests"
                :serial t
                :components ((:file "package")
                             (:file "test-vec3")
                             (:file "test-quat")
                             (:file "test-mat4")
                             (:file "test-ray")
                             (:file "test-aabb")
                             (:file "test-sphere")
                             (:file "test-plane")
                             (:file "test-rect")
                             (:file "test-cuboid")
                             (:file "test-shape")
                             (:file "test-camera")
                             (:file "test-film")
                             (:file "test-light")
                             (:file "test-material")
                             (:file "test-scene")
                             (:file "test-shader")
                             (:file "test-render")
                             (:file "test-scenes"))))
  ;; Run the whole suite and signal a non-zero exit / test failure to ASDF, so
  ;; `asdf:test-system` fails loudly when a test fails (like a red `cargo test`).
  :perform (test-op (op c)
             (unless (uiop:symbol-call :fiveam :run!
                       (uiop:find-symbol* :raylisp :raylisp/test))
               (error "raylisp test suite failed"))))
