;;;; tests/test-scenes.lisp — smoke test for the built-in demo scene.
;;;;
;;;; The demo scene is the shared benchmark/parity fixture (mirrors
;;;; ~/devel/ray/src/scenes.rs).  Its exact look is eyeballed, not asserted, so
;;;; this just pins the structure — shape/light counts and that it renders to a
;;;; non-blank frame through the full recursive pipeline.

(in-package #:raylisp/test)

(def-suite scenes
  :description "the built-in demo scene builds and renders."
  :in raylisp)

(in-suite scenes)

(test demo-scene-has-the-expected-structure
  "Nine shapes (six spheres + ground + backdrop + box) and three lights."
  (let ((scn (demo-scene (/ 16.0 9.0))))
    (is (= 9 (length (scene-shapes scn))))
    (is (= 3 (length (scene-lights scn))))
    (is (not (null (scene-camera scn))))))

(test demo-scene-renders-a-non-blank-frame
  "A small render of the demo scene produces a frame with real variation — not
   uniformly black (nothing hit) or a single flat color."
  (let* ((film (film 80 45))
         (scn  (demo-scene (film-aspect film))))
    (render scn film)
    (let ((first (film-pixel film 0 0))
          (any-different nil)
          (any-lit nil))
      (dotimes (y (film-height film))
        (dotimes (x (film-width film))
          (let ((px (film-pixel film x y)))
            (unless (vec~= first px 1e-4) (setf any-different t))
            (when (> (vec-length px) 0.05) (setf any-lit t)))))
      (is-true any-lit)          ; something was actually lit / hit
      (is-true any-different))))  ; the frame isn't one flat color
