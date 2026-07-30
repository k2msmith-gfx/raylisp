;;;; tests/package.lisp
;;;;
;;;; FiveAM test harness for raylisp.  Structure mirrors the Rust project's
;;;; per-file `#[cfg(test)] mod tests`: a root suite RAYLISP with one child
;;;; suite per source module (vec3, ray, ...).  Run everything with
;;;;
;;;;   (asdf:test-system "raylisp")     ; the `cargo test` analog, from a shell
;;;;   (raylisp/test:run-tests)         ; or interactively from Sly
;;;;   (fiveam:run! 'raylisp/test::vec3); or just one module's suite

(defpackage #:raylisp/test
  (:use #:cl #:fiveam #:raylisp)
  (:export #:run-tests))

(in-package #:raylisp/test)

;;; Root suite; each module file defines its own suite :in RAYLISP.
(def-suite raylisp
  :description "All raylisp tests.")

(defun run-tests ()
  "Run the whole raylisp suite (interactive entry point for Sly)."
  (run! 'raylisp))

;;; --- float comparison helpers (single-float precision) --------------------

(defparameter +eps+ 1e-5
  "Absolute tolerance for single-float comparisons in tests.")

(defun ~= (a b &optional (eps +eps+))
  "True when scalars A and B agree to within EPS."
  (< (abs (- a b)) eps))

(defun vec~= (a b &optional (eps +eps+))
  "True when vec3s A and B agree component-wise to within EPS."
  (and (~= (vec3-x a) (vec3-x b) eps)
       (~= (vec3-y a) (vec3-y b) eps)
       (~= (vec3-z a) (vec3-z b) eps)))

(defun mat~= (a b &optional (eps +eps+))
  "True when mat4s A and B agree element-wise to within EPS."
  (loop for i below 4 always
        (loop for j below 4 always (~= (mref a i j) (mref b i j) eps))))

(defun deg (d)
  "D degrees in radians, as a single-float."
  (coerce (* d (/ pi 180)) 'single-float))

;;; --- IEEE infinities (the Rust f32::INFINITY / NEG_INFINITY) --------------

(defparameter +inf+ sb-ext:single-float-positive-infinity
  "Single-float +infinity — the Rust `f32::INFINITY` used as an open t_max.")

(defparameter +ninf+ sb-ext:single-float-negative-infinity
  "Single-float -infinity — the Rust `f32::NEG_INFINITY`.")
