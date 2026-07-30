;;;; tests/test-film.lisp — unit tests for the film buffer + PPM output.
;;;;
;;;; Mirrors the dependency-free tests in ~/devel/ray/src/film.rs (the PNG- and
;;;; annotation-based tests are dropped along with that tech), plus a real
;;;; file-write round-trip and a camera+film integration render.

(in-package #:raylisp/test)

(def-suite film
  :description "film buffer: pixels, clear, aspect, PPM encode + save."
  :in raylisp)

(in-suite film)

(defun read-file-octets (path)
  "Read PATH as a fresh (unsigned-byte 8) vector."
  (with-open-file (in path :element-type '(unsigned-byte 8))
    (let ((buf (make-array (file-length in) :element-type '(unsigned-byte 8))))
      (read-sequence buf in)
      buf)))

(defun octets= (bytes string)
  "True when the octet vector BYTES equals STRING's char codes (ASCII)."
  (and (= (length bytes) (length string))
       (loop for i below (length string)
             always (= (aref bytes i) (char-code (char string i))))))

(test new-film-is-black
  (let ((film (film 4 3)))
    (is (= 4 (film-width film)))
    (is (= 3 (film-height film)))
    (is (= 12 (length (film-pixels film))))
    (is (every (lambda (p) (vec~= p +black+)) (film-pixels film)))))

(test set-and-get-pixel-roundtrip
  (let ((film (film 8 8))
        (red (color 1.0 0.0 0.0)))
    (film-set-pixel film 3 5 red)
    (is (vec~= red (film-pixel film 3 5)))
    ;; neighbors stay black
    (is (vec~= +black+ (film-pixel film 2 5)))
    (is (vec~= +black+ (film-pixel film 4 5)))
    (is (vec~= +black+ (film-pixel film 3 4)))))

(test clear-overwrites-all-pixels
  (let ((film (film 2 2))
        (gray (color 0.5 0.5 0.5)))
    (film-set-pixel film 0 0 (color 1.0 0.0 0.0))
    (film-clear film gray)
    (is (every (lambda (p) (vec~= p gray)) (film-pixels film)))))

(test aspect-matches-resolution
  (is (~= (/ 16.0 9.0) (film-aspect (film 1920 1080)))))

(test out-of-bounds-signals-error
  "Reading past the edge signals an error (the Rust `#[should_panic]`)."
  (signals error (film-pixel (film 2 2) 2 0)))

(test to-ppm-has-p6-header-and-rgb-bytes
  "P6 header, then 3 quantized RGB bytes per pixel, row-major."
  (let ((film (film 2 1)))
    (film-set-pixel film 0 0 (color 1.0 0.0 0.0))   ; red   -> 255 0 0
    (film-set-pixel film 1 0 (color 0.0 1.0 0.0))   ; green -> 0 255 0
    (let* ((ppm (film-to-ppm film))
           (header (format nil "P6~%2 1~%255~%"))
           (hlen (length header)))
      (is (octets= (subseq ppm 0 hlen) header))
      (is (equalp (subseq ppm hlen) #(255 0 0 0 255 0))))))

(test to-u8-clamps-hdr-and-quantizes
  "Components below 0 clamp to 0, above 1 clamp to 255; 0.5 rounds half-up."
  (let ((film (film 3 1)))
    (film-set-pixel film 0 0 (color -1.0 0.5 2.0))  ; -> 0 128 255
    (film-set-pixel film 1 0 (color 0.1 0.1 0.1))   ; -> 26 26 26 (25.5 half-up)
    (film-set-pixel film 2 0 (color 1.0 1.0 1.0))   ; -> 255 255 255
    (let* ((ppm (film-to-ppm film))
           (body (subseq ppm (length (format nil "P6~%3 1~%255~%")))))
      (is (equalp body #(0 128 255  26 26 26  255 255 255))))))

(test save-ppm-writes-a-readable-p6-file
  "Write a real file, read it back, and check the header + pixel bytes."
  (let ((film (film 2 1)))
    (film-set-pixel film 0 0 (color 1.0 0.0 0.0))
    (film-set-pixel film 1 0 (color 0.0 0.0 1.0))
    (uiop:with-temporary-file (:pathname path :type "ppm")
      (is (equal path (film-save-ppm film path)))
      (let* ((bytes (read-file-octets path))
             (header (format nil "P6~%2 1~%255~%"))
             (hlen (length header)))
        (is (octets= (subseq bytes 0 hlen) header))
        (is (equalp (subseq bytes hlen) #(255 0 0 0 0 255)))))))

(test camera-sky-gradient-fills-film-vertically
  "Integration: render a Ray-Tracing-in-One-Weekend sky lerp through the
   default camera into the film.  The result runs vertically (top bluer than
   bottom) and is flat horizontally."
  (let* ((film (film 64 32))
         (cam (camera-default-at-origin (film-aspect film)))
         (bottom (color 0.4 0.5 0.7))   ; dusky horizon
         (top    (color 0.08 0.18 0.5)) ; deep dusk sky
         (w (film-width film))
         (h (film-height film)))
    (dotimes (y h)
      (dotimes (x w)
        ;; sample at pixel center; flip y since film (0,0) is top but the
        ;; camera's t=0 is the bottom of the image.
        (let* ((s (/ (+ x 0.5) (float w 1.0)))
               (tt (- 1.0 (/ (+ y 0.5) (float h 1.0))))
               (dir (normalize (ray-direction (camera-ray cam s tt))))
               (a (* 0.5 (+ (vec3-y dir) 1.0)))              ; [-1,1] -> [0,1]
               (c (v+ (v* bottom (- 1.0 a)) (v* top a))))
          (film-set-pixel film x y c)))
      )
    (let* ((mx (floor w 2))
           (topc (film-pixel film mx 0))
           (botc (film-pixel film mx (1- h))))
      ;; R falls off looking up into the sky (whiter horizon -> bluer zenith)
      (is (< (vec3-x topc) (vec3-x botc)))
      ;; blue dominates red at the top
      (is (> (vec3-z topc) (vec3-x topc)))
      ;; a single row is (near) constant — the gradient is purely vertical
      (let ((left  (film-pixel film 0 (floor h 2)))
            (right (film-pixel film (1- w) (floor h 2))))
        (is (vec~= left right 1e-4))))))
