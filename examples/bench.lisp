;;;; examples/bench.lisp
;;;;
;;;; Render-time benchmark, the Lisp counterpart to the Rust `ray` binary's
;;;; timed `main`: render the shared DEMO-SCENE at 1280x720, time only the
;;;; render loop, and report megapixels/second, megabytes allocated and time
;;;; spent in the garbage collector.  This is the script behind the figures in
;;;; docs/performance-history.md.
;;;;
;;;; Run from the repo root with:
;;;;
;;;;     sbcl --non-interactive --load examples/bench.lisp
;;;;
;;;; Fairness notes:
;;;;   * We PROCLAIM (optimize speed) *before* loading, then force a recompile,
;;;;     so the whole system is compiled under the fast policy (the project's
;;;;     default, safe policy is much slower).
;;;;   * Each figure is the best of five renders, after one warm-up render.
;;;;   * "serial" is RENDER, one thread: compare it against the Rust binary run
;;;;     with RAYON_NUM_THREADS=1.  "parallel" is RENDER-PARALLEL, row-striped
;;;;     across every online CPU: compare it against the Rust binary's default.

(proclaim '(optimize (speed 3) (safety 1) (debug 0)))

(require :asdf)
;; :force t so every file recompiles under the optimize proclamation above.
(asdf:load-system "raylisp" :force t)

(in-package #:raylisp)

(defun time-one (fn pixels)
  "Call FN once; return (Mpix/s seconds MB-consed GC-seconds)."
  (let* ((bytes0 (sb-ext:get-bytes-consed))
         (gc0    sb-ext:*gc-run-time*)
         (start  (get-internal-real-time)))
    (funcall fn)
    (let ((elapsed (/ (- (get-internal-real-time) start)
                      (float internal-time-units-per-second 1.0d0))))
      (list (/ pixels elapsed 1.0d6)
            elapsed
            (/ (- (sb-ext:get-bytes-consed) bytes0) 1.0d6)
            (/ (- sb-ext:*gc-run-time* gc0)
               (float internal-time-units-per-second 1.0d0))))))

(defun best-of (n label fn pixels)
  "Run FN N times and print the fastest run's figures under LABEL."
  (let ((best nil))
    (dotimes (i n)
      (let ((r (time-one fn pixels)))
        (when (or (null best) (> (first r) (first best))) (setf best r))))
    (format t "~&~10A ~6,2F Mpix/s  ~6,3F s  ~8,1F MB consed  ~5,3F s GC~%"
            label (first best) (second best) (third best) (fourth best))
    (first best)))

(defun run-bench (&key (width 1280) (height 720)
                       (path "examples/demo.ppm"))
  "Render DEMO-SCENE at WIDTH x HEIGHT, serially and in parallel, timing only
the render, then write the image to PATH."
  (let* ((film   (film width height))
         (scene  (demo-scene (film-aspect film)))
         (pixels (* width height)))
    (render scene film)                 ; warm-up
    (best-of 5 "serial"   (lambda () (render scene film)) pixels)
    (best-of 5 "parallel" (lambda () (render-parallel scene film)) pixels)
    (render scene film)
    (film-save-ppm film path)
    (format t "wrote ~A~%" path)))

(run-bench)
