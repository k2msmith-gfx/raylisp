;;;; src/film.lisp
;;;;
;;;; The image buffer that rays render into.  Mirrors the core of
;;;; ~/devel/ray/src/film.rs.
;;;;
;;;; A FILM is a flat, row-major grid of RGB pixels: pixel (x, y) lives at
;;;; index y*width + x, with y = 0 at the TOP.  Components are linear and
;;;; HDR-friendly (may exceed 1.0); they're clamped to [0, 1] and quantized to
;;;; 8 bits only on the way out to a file.
;;;;
;;;; The pixels are stored as one specialized single-float array, three floats
;;;; per pixel, not as a vector of COLOR objects: the renderer then writes a
;;;; pixel without allocating a color for it.  FILM-PIXEL / FILM-PIXELS hand
;;;; back fresh COLORs for callers that want them.
;;;;
;;;; Output is binary PPM (P6): a tiny ASCII header plus raw RGB bytes, with no
;;;; compression and no external dependency.  The Rust film also encodes PNG
;;;; (via the `image` crate) and streams P6 over a socket to ray-studio; those
;;;; are deliberately out of scope for this spike (PNG would pull in an encoder
;;;; library; streaming/annotation pull in sockets and font rendering).  P6 is
;;;; readable by most image viewers and trivially decodable in tests.

(in-package #:raylisp)

(deftype film-store () '(simple-array single-float (*)))

(defstruct (film (:constructor %film (width height data))
                 (:conc-name film-))
  (width  0 :type fixnum)
  (height 0 :type fixnum)
  ;; Flat row-major r,g,b floats, length 3*width*height, (0,0) at top-left.
  (data (make-array 0 :element-type 'single-float) :type film-store))

(defun film (width height)
  "Allocate a black WIDTH x HEIGHT film."
  (declare (type fixnum width height))
  (%film width height (make-array (* 3 width height)
                                  :element-type 'single-float
                                  :initial-element 0.0f0)))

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
  "Read pixel (X, Y) as a fresh COLOR.  Signals an error if out of bounds."
  (let ((data (film-data film))
        (i (* 3 (the fixnum (%film-index film x y)))))
    (color (aref data i) (aref data (+ i 1)) (aref data (+ i 2)))))

(defun %film-set-rgb (film x y r g b)
  "Write the color (R G B) to pixel (X, Y) — the renderer's form of
FILM-SET-PIXEL, taking the channels as floats.  Signals an error if out of
bounds."
  (declare (type single-float r g b))
  (let ((data (film-data film))
        (i (* 3 (the fixnum (%film-index film x y)))))
    (setf (aref data i) r
          (aref data (+ i 1)) g
          (aref data (+ i 2)) b)
    nil))

(defun film-set-pixel (film x y color)
  "Write COLOR to pixel (X, Y).  Signals an error if out of bounds."
  (%film-set-rgb film x y (vec3-x color) (vec3-y color) (vec3-z color))
  color)

(defun film-pixels (film)
  "Every pixel of FILM as a fresh row-major vector of COLORs."
  (let* ((data (film-data film))
         (n (* (film-width film) (film-height film)))
         (out (make-array n)))
    (dotimes (p n out)
      (let ((i (* 3 p)))
        (setf (svref out p)
              (color (aref data i) (aref data (+ i 1)) (aref data (+ i 2))))))))

(defun film-clear (film color)
  "Overwrite every pixel with COLOR."
  (let ((data (film-data film))
        (r (vec3-x color)) (g (vec3-y color)) (b (vec3-z color)))
    (loop for i fixnum from 0 below (length data) by 3
          do (setf (aref data i) r
                   (aref data (+ i 1)) g
                   (aref data (+ i 2)) b)))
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
         (data (film-data film)))
    (dotimes (i hlen)
      (setf (aref out i) (char-code (char header i))))
    (let ((idx hlen))
      ;; DATA and the PPM body are both r,g,b row-major: quantize straight across.
      (dotimes (i (* 3 n))
        (setf (aref out idx) (to-u8 (aref data i)))
        (incf idx)))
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
            (* (film-width film) (film-height film)))))
