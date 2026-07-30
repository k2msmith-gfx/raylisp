;;;; src/film.lisp
;;;;
;;;; The image buffer that rays render into.  Mirrors the core of
;;;; ~/devel/ray/src/film.rs.
;;;;
;;;; A FILM is a flat, row-major grid of COLOR (vec3) pixels: pixel (x, y) lives
;;;; at index y*width + x, with y = 0 at the TOP.  Components are linear and
;;;; HDR-friendly (may exceed 1.0); they're clamped to [0, 1] and quantized to
;;;; 8 bits only on the way out to a file.
;;;;
;;;; Output is binary PPM (P6): a tiny ASCII header plus raw RGB bytes, with no
;;;; compression and no external dependency.  The Rust film also encodes PNG
;;;; (via the `image` crate) and streams P6 over a socket to ray-studio; those
;;;; are deliberately out of scope for this spike (PNG would pull in an encoder
;;;; library; streaming/annotation pull in sockets and font rendering).  P6 is
;;;; readable by most image viewers and trivially decodable in tests.

(in-package #:raylisp)

(defstruct (film (:constructor %film (width height pixels))
                 (:conc-name film-))
  (width  0 :type fixnum)
  (height 0 :type fixnum)
  ;; Flat row-major buffer of COLORs, length width*height, (0,0) at top-left.
  (pixels #() :type simple-vector))

(defun film (width height)
  "Allocate a black WIDTH x HEIGHT film."
  (declare (type fixnum width height))
  (%film width height (make-array (* width height) :initial-element +black+)))

(defun film-aspect (film)
  "WIDTH / HEIGHT as a single-float — feeds straight into CAMERA."
  (/ (float (film-width film) 1.0f0) (float (film-height film) 1.0f0)))

(defun %film-index (film x y)
  "Row-major index of pixel (X, Y); signals an error if out of bounds."
  (declare (type fixnum x y))
  (let ((w (film-width film)) (h (film-height film)))
    (unless (and (<= 0 x) (< x w))
      (error "film x=~d out of bounds (width=~d)" x w))
    (unless (and (<= 0 y) (< y h))
      (error "film y=~d out of bounds (height=~d)" y h))
    (+ (* y w) x)))

(defun film-pixel (film x y)
  "Read pixel (X, Y).  Signals an error if out of bounds."
  (svref (film-pixels film) (%film-index film x y)))

(defun film-set-pixel (film x y color)
  "Write COLOR to pixel (X, Y).  Signals an error if out of bounds."
  (setf (svref (film-pixels film) (%film-index film x y)) color))

(defun film-clear (film color)
  "Overwrite every pixel with COLOR."
  (fill (film-pixels film) color)
  film)

(declaim (inline to-u8))
(defun to-u8 (c)
  "Tone-map one linear channel to an 8-bit value: clamp to [0, 1], scale to
255, round half-up (matching the Rust `(c.clamp(0,1) * 255).round()`)."
  (declare (type single-float c))
  (values (floor (+ (* (min 1.0f0 (max 0.0f0 c)) 255.0f0) 0.5f0))))

(defun film-to-ppm (film)
  "Encode FILM as a binary PPM (P6) and return it as an (unsigned-byte 8)
vector: the header `P6\\n<w> <h>\\n255\\n` followed by 3 quantized RGB bytes per
pixel, row-major top-down (the same layout PPM expects — no flip needed)."
  (let* ((w (film-width film))
         (h (film-height film))
         (header (format nil "P6~%~d ~d~%255~%" w h))
         (hlen (length header))
         (n (* w h))
         (out (make-array (+ hlen (* 3 n)) :element-type '(unsigned-byte 8)))
         (px (film-pixels film)))
    (dotimes (i hlen)
      (setf (aref out i) (char-code (char header i))))
    (let ((idx hlen))
      (dotimes (p n)
        (let ((c (svref px p)))
          (setf (aref out idx)       (to-u8 (vec3-x c))
                (aref out (+ idx 1))  (to-u8 (vec3-y c))
                (aref out (+ idx 2))  (to-u8 (vec3-z c)))
          (incf idx 3))))
    out))

(defun film-save-ppm (film path)
  "Encode FILM as binary PPM (P6) and write it to PATH, returning PATH.
Overwrites any existing file."
  (with-open-file (out path :direction :output
                            :element-type '(unsigned-byte 8)
                            :if-exists :supersede
                            :if-does-not-exist :create)
    (write-sequence (film-to-ppm film) out))
  path)

(defmethod print-object ((film film) stream)
  (print-unreadable-object (film stream :type t)
    (format stream "~dx~d (~d pixels)"
            (film-width film) (film-height film)
            (length (film-pixels film)))))
