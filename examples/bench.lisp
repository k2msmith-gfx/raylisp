;;;; examples/bench.lisp
;;;;
;;;; Render-time benchmark, the Lisp counterpart to the Rust `ray` binary's
;;;; timed `main` (src/main.rs): render the shared DEMO-SCENE at 1280x720, time
;;;; only the render loop, and report megapixels/second.
;;;;
;;;; Run from the repo root with:
;;;;
;;;;     sbcl --non-interactive --load examples/bench.lisp
;;;;
;;;; Fairness notes:
;;;;   * We PROCLAIM (optimize speed) *before* loading, then force a recompile,
;;;;     so the whole system is compiled under the fast policy (the project's
;;;;     default, safe policy is much slower).
;;;;   * raylisp's RENDER is a serial pixel loop; the Rust RENDER is Rayon-
;;;;     parallel across all cores.  Compare against the Rust binary run with
;;;;     RAYON_NUM_THREADS=1 for a single-core, apples-to-apples number.

(proclaim '(optimize (speed 3) (safety 1) (debug 0)))

(require :asdf)
;; :force t so every file recompiles under the optimize proclamation above.
(asdf:load-system "raylisp" :force t)

(in-package #:raylisp)

(defun run-bench (&key (width 1280) (height 720)
                       (path "examples/demo.ppm"))
  "Render DEMO-SCENE at WIDTH x HEIGHT, timing only RENDER, and report Mpix/s."
  (let* ((film  (film width height))
         (scene (demo-scene (film-aspect film)))
         (pixels (* width height)))
    ;; Time only the render loop, matching the Rust harness.
    (let* ((start   (get-internal-real-time))
           (_       (render scene film))
           (elapsed (/ (- (get-internal-real-time) start)
                       (float internal-time-units-per-second 1.0d0)))
           (mpix/s  (/ (/ pixels elapsed) 1.0d6)))
      (declare (ignore _))
      (format t "~&rendered ~Dx~D (~D px) in ~,3Fs (~,2F Mpix/s)~%"
              width height pixels elapsed mpix/s)
      (film-save-ppm film path)
      (format t "wrote ~A~%" path)
      mpix/s)))

(run-bench)
