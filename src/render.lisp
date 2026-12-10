;;;; src/render.lisp
;;;;
;;;; The render loop and the recursive integrator: walk every pixel of a FILM,
;;;; shoot a camera ray, and follow it through mirror reflections and
;;;; refractions.  Mirrors ~/devel/ray/src/render.rs.
;;;;
;;;;   L(P) = local_direct_lighting(P)
;;;;          + reflectivity · L(reflected ray)
;;;;          + transparency  · L(refracted ray)
;;;;
;;;; The first term is the hit material's own shader (SHADE) — direct lighting
;;;; is unchanged by the recursion, and each hit picks its own shading model.
;;;; The second and third terms live entirely here, keyed off the material's
;;;; REFLECTIVITY and TRANSPARENCY, so shaders don't need to know about either.
;;;;
;;;; One sample per pixel (no anti-aliasing) and a plain serial double loop; the
;;;; Rust version's Rayon-parallel pixel loop is a later increment.

(in-package #:raylisp)

(defconstant +bounce-eps+ 1e-3
  "Distance to nudge a spawned ray's origin off the surface, so it doesn't
immediately re-hit the surface it left through floating-point error.")

(deftype rgb-values ()
  "The return type of the scalar color functions: three floats, no object."
  '(values single-float single-float single-float &optional))

(deftype ftype-floats (n &rest more)
  "A function type taking N single-floats after one leading argument of any
type, then MORE, and returning RGB-VALUES."
  `(function (t ,@(make-list n :initial-element 'single-float) ,@more)
             rgb-values))

(declaim (ftype (ftype-floats 3) %sky-rgb)
         (ftype (ftype-floats 6 fixnum) %radiance)
         (ftype (function (t t single-float single-float single-float
                             single-float single-float single-float
                             single-float single-float single-float fixnum)
                          rgb-values)
                %refracted-rgb))

;;; The integrator passes colors up the recursion as (VALUES R G B) rather than
;;; as COLOR objects.  A color returned from a function would have to be heap-
;;; allocated — once per ray, per bounce — whereas three single-floats come back
;;; in registers.  Each %-function below is that scalar form; the plain-named
;;; function beside it (SKY-COLOR, RADIANCE, ...) wraps the result in a COLOR
;;; for tests and the REPL.
;;;
;;; Rays and vectors go DOWN the recursion the same way: a ray is two vectors
;;; (origin, then direction) and a vector is three floats (see DEFUN/V in
;;; vec3.lisp), so the integrator builds no RAY or VEC3 at all.

(defun/v %sky-rgb (scene (vec d))
  "Background color, as (VALUES R G B), for a ray with direction D that hits
nothing: a vertical lerp between the scene's SKY-BOTTOM (horizon) and SKY-TOP
(zenith), driven by the unit direction's y component."
  (vlet ((unit (%normalize (vec d)))
         (lo   (vec3-values (scene-sky-bottom scene)))
         (hi   (vec3-values (scene-sky-top scene))))
    (let ((a (* 0.5f0 (+ unit.y 1.0f0))))            ; map [-1, 1] -> [0, 1]
      (values (+ (* lo.x (- 1.0f0 a)) (* hi.x a))
              (+ (* lo.y (- 1.0f0 a)) (* hi.y a))
              (+ (* lo.z (- 1.0f0 a)) (* hi.z a))))))

(defun sky-color (scene ray)
  "Background COLOR for a ray that hits nothing (see %SKY-RGB)."
  (vlet ((d (vec3-values (ray-direction ray))))
    (multiple-value-call #'color (vcall %sky-rgb scene (vec d)))))

(declaim (inline %refract-dir))
(defun/v %refract-dir ((vec i) (vec n) ior)
  "Refract the unit incident direction I through a surface with outward unit
normal N, given IOR (relative to air).  Returns (VALUES OK X Y Z): the
refracted direction, with OK false on total internal reflection.

Entering vs. exiting the medium is inferred from the sign of NORMAL·INCIDENT
rather than tracked as ray state: a negative dot means the ray arrives from
outside (flip nothing, ratio 1/ior), a positive one means it's leaving from
inside (flip the normal, ratio ior).  The standard trick for solid,
non-overlapping dielectrics; it does not handle nested transparent objects."
  (declare (type single-float ior))
  (let ((entering (< (vcall %dot (vec n) (vec i)) 0.0f0)))
    (vlet ((flipped   (%v* (vec n) -1.0f0))
           (refracted (if entering
                          (vcall %refract (vec i) (vec n) (/ 1.0f0 ior)) ; air -> material
                          (vcall %refract (vec i) (vec flipped) ior))))  ; material -> air
      ;; %REFRACT's sentinel for total internal reflection is the zero vector.
      (if (vcall %zero-p (vec refracted))
          (values nil 0.0f0 0.0f0 0.0f0)
          (vcall values t (vec refracted))))))

(defun refract-dir (incident normal ior)
  "The refracted direction as a vec3, or NIL on total internal reflection (see
%REFRACT-DIR)."
  (vlet ((i (vec3-values incident))
         (n (vec3-values normal)))
    (multiple-value-bind (ok x y z) (vcall %refract-dir (vec i) (vec n) ior)
      (when ok (vec3 x y z)))))

;; Standard reference wavelengths (micrometres) defining the Abbe number:
;; C (red), d (yellow/green — where a plain IOR is implicitly quoted), F (blue).
(defconstant +lambda-c+ 0.6563f0)
(defconstant +lambda-d+ 0.5876f0)
(defconstant +lambda-f+ 0.4861f0)

(defun dispersion-iors (ior abbe-number)
  "Estimate per-channel (VALUES R G B) indices of refraction from a base IOR
(quoted at the green/yellow reference wavelength) and an ABBE-NUMBER (lower =
more dispersion).  Fits Cauchy's two-term n(λ) = A + B/λ² to those two known
quantities, then evaluates it at the three reference wavelengths — the standard
way to get plausible per-channel IORs without full Sellmeier coefficients."
  (let* ((b (/ (- ior 1.0f0)
               (* abbe-number (- (/ 1.0f0 (* +lambda-f+ +lambda-f+))
                                 (/ 1.0f0 (* +lambda-c+ +lambda-c+))))))
         (a (- ior (/ b (* +lambda-d+ +lambda-d+)))))
    (flet ((n (lambda) (+ a (/ b (* lambda lambda)))))
      (values (n +lambda-c+) (n +lambda-d+) (n +lambda-f+)))))

(defun/v %radiance (scene (vec o) (vec d) depth)
  "The color seen along the ray with origin O and direction D, as (VALUES R G B):
the closest hit's local shading, layered with the mirror-reflection and
refraction terms above, or the sky color on a miss.  A material's NIL shader
resolves to the default +LAMBERTIAN+.  DEPTH counts remaining bounces and hits
zero for deep recursion (facing mirrors, light trapped in glass), contributing
nothing further rather than recursing forever.

Allocates nothing: the ray arrives as six floats, the hit comes back from
%SCENE-HIT as scalars, the color leaves as three values, and every vector in
between is three float variables."
  (if (zerop depth)
      (values 0.0f0 0.0f0 0.0f0)
      ;; The hit point P and unit normal N, bound as vectors.
      (multiple-value-bind (shape tt p.x p.y p.z n.x n.y n.z)
          (vcall %scene-hit scene (vec o) (vec d))
        (declare (ignore tt))
        (if (null shape)
            (vcall %sky-rgb scene (vec d))
            (let* ((mat    (shape-material shape))
                   (shader (or (and (material-p mat) (material-shader mat))
                               +lambertian+))
                   (k (if (material-p mat) (material-reflectivity mat) +black+))
                   (tr (if (material-p mat) (material-transparency mat) +black+)))
              ;; The local term is the running color: unboxed r/g/b that the
              ;; per-term blends below update in place.
              (multiple-value-bind (cr cg cb)
                  (vcall %shade shader scene (vec d) (vec p) (vec n) mat)
                (declare (type single-float cr cg cb))
                (if (and (color-zero-p k) (color-zero-p tr))
                    (values cr cg cb)
                    ;; REFLECT/REFRACT need a unit incident vector; ray directions
                    ;; are non-unit by policy elsewhere, so normalize locally.
                    (vlet ((incident (%normalize (vec d))))
                      ;; MACROLET (not FLET) so the accumulator stays as plain
                      ;; locals: closing over mutable CR/CG/CB in a real closure
                      ;; could box them into heap value cells.
                      (macrolet ((blend (weight incoming)
                                   ;; color = color·(1 - w) + w·incoming, per channel.
                                   ;; w = 1 shows only INCOMING, 0 only the existing
                                   ;; color; keeps output energy from exceeding either.
                                   `(vlet ((w  (vec3-values ,weight))
                                           (in ,incoming))
                                      (setf cr (+ (* cr (- 1.0f0 w.x)) (* w.x in.x))
                                            cg (+ (* cg (- 1.0f0 w.y)) (* w.y in.y))
                                            cb (+ (* cb (- 1.0f0 w.z)) (* w.z in.z))))))
                        (unless (color-zero-p k)
                          ;; The reflected ray leaves from just off the surface,
                          ;; nudged along the normal.
                          (vlet ((reflected (%reflect (vec incident) (vec n)))
                                 (nudge     (%v* (vec n) +bounce-eps+))
                                 (origin    (%v+ (vec p) (vec nudge))))
                            (blend k (%radiance scene (vec origin) (vec reflected)
                                                (1- depth)))))
                        (unless (color-zero-p tr)
                          (blend tr (%refracted-rgb scene mat (vec incident)
                                                    (vec n) (vec p) depth)))
                        (values cr cg cb))))))))))

(defun radiance (scene ray depth)
  "The COLOR seen along RAY (see %RADIANCE, which the renderer calls directly)."
  (vlet ((o (vec3-values (ray-origin ray)))
         (d (vec3-values (ray-direction ray))))
    (multiple-value-call #'color (vcall %radiance scene (vec o) (vec d) depth))))

(defun/v %refracted-rgb (scene mat (vec i) (vec n) (vec p) depth)
  "The incoming color, as (VALUES R G B), for MAT's refraction term at the point
P with unit normal N and unit incident direction I: trace the refracted ray
(offset along the *refracted* direction, since it crosses to the far side of
the surface), falling back to a total-internal-reflection bounce where
refraction is impossible.  With an ABBE-NUMBER, trace three independent
per-channel rays with slightly different IORs — the physical divergence that
produces color separation — and take one channel from each."
  (flet ((bounce (dx dy dz)
           ;; The color along direction (DX DY DZ), from just off the surface
           ;; on the side that direction leaves by.
           (vlet ((nudge  (%v* (vec dx dy dz) +bounce-eps+))
                  (origin (%v+ (vec p) (vec nudge))))
             (vcall %radiance scene (vec origin) (vec dx dy dz) (1- depth)))))
    (declare (inline bounce))
    ;; Total internal reflection: 100% of the light that would have transmitted
    ;; instead reflects, regardless of the material's authored REFLECTIVITY.
    ;; Without this fallback, TIR silently drops to dim local shading — which
    ;; is what turns thin glass edges solid black.  The bounce is offset along
    ;; the *reflected* direction (it stays on the incident side of the surface).
    (flet ((tir-reflect ()
             (vlet ((reflected (%reflect (vec i) (vec n))))
               (vcall bounce (vec reflected))))
           (trace-channel (channel-ior)
             ;; (VALUES OK R G B): OK is false on total internal reflection.
             (multiple-value-bind (ok x y z)
                 (vcall %refract-dir (vec i) (vec n) channel-ior)
               (if ok
                   (multiple-value-bind (r g b) (bounce x y z)
                     (values t r g b))
                   (values nil 0.0f0 0.0f0 0.0f0)))))
      (let ((abbe (material-abbe-number mat))
            (ior  (material-ior mat)))
        (if abbe
            (multiple-value-bind (ior-r ior-g ior-b) (dispersion-iors ior abbe)
              (declare (type single-float ior-r ior-g ior-b))
              ;; One ray per channel, each contributing only its own channel.
              (multiple-value-bind (ok-r r) (trace-channel ior-r)
                (multiple-value-bind (ok-g r2 g) (trace-channel ior-g)
                  (declare (ignore r2))
                  (multiple-value-bind (ok-b r3 g3 b) (trace-channel ior-b)
                    (declare (ignore r3 g3))
                    (if (and ok-r ok-g ok-b)
                        (values r g b)
                        ;; A channel that hit TIR takes its component from the
                        ;; TIR-reflection ray instead.  The reflected direction
                        ;; doesn't depend on wavelength, so every such channel
                        ;; shares this one ray.
                        (multiple-value-bind (tir-r tir-g tir-b) (tir-reflect)
                          (values (if ok-r r tir-r)
                                  (if ok-g g tir-g)
                                  (if ok-b b tir-b))))))))
            (multiple-value-bind (ok r g b) (trace-channel ior)
              (if ok
                  (values r g b)
                  (tir-reflect))))))))

(defun refracted-radiance (scene mat incident normal point depth)
  "The incoming COLOR for MAT's refraction term (see %REFRACTED-RGB)."
  (vlet ((i (vec3-values incident))
         (n (vec3-values normal))
         (p (vec3-values point)))
    (multiple-value-call #'color
      (vcall %refracted-rgb scene mat (vec i) (vec n) (vec p) depth))))

(defun %render-row (scene film cam depth y w inv-w inv-h)
  "Render scanline Y of FILM (all W pixels), one sample each.  The caller must
have float traps masked (see RENDER) — this is the shared inner loop of the
serial and parallel renderers."
  (declare (type fixnum y w) (type single-float inv-w inv-h))
  ;; Flip y because the film has (0, 0) at the top-left while the camera's t = 0
  ;; is the bottom of the image.
  (let ((tt (- 1.0f0 (* (+ y 0.5f0) inv-h))))
    ;; Every primary ray starts at the camera, so read its origin once per row.
    (vlet ((o (vec3-values (camera-origin cam))))
      (dotimes (x w)
        ;; Sample at the pixel center.  The primary ray is six floats and the
        ;; color comes back as three, which go straight into the film's float
        ;; buffer.
        (let ((s (* (+ x 0.5f0) inv-w)))
          (vlet ((d (%camera-dir cam s tt)))
            (multiple-value-bind (r g b) (vcall %radiance scene (vec o) (vec d) depth)
              (%film-set-rgb film x y r g b))))))))

(defun render (scene film)
  "Render SCENE into FILM serially, one sample per pixel.  Returns FILM.

Float traps are masked once for the whole loop rather than per intersection: the
CUBOID slab test relies on axis-parallel rays producing 1/0 = inf and boundary
grazes producing 0*inf = NaN (discarded by its strict comparisons), and doing
the FP-state save/restore per ray made it ~15% of render time.  Masking here
keeps every ray's geometry queries trap-free with a single save/restore."
  (sb-int:with-float-traps-masked (:invalid :divide-by-zero :overflow)
    (let* ((cam   (scene-camera scene))
           (depth (scene-max-depth scene))
           (w     (film-width film))
           (h     (film-height film))
           (inv-w (/ 1.0f0 (float w 1.0f0)))
           (inv-h (/ 1.0f0 (float h 1.0f0))))
      (dotimes (y h)
        (%render-row scene film cam depth y w inv-w inv-h))))
  film)

(defun %online-cpus ()
  "Number of online CPUs, or 4 if it can't be determined."
  (or (ignore-errors
        (let ((n (sb-alien:alien-funcall
                  (sb-alien:extern-alien "sysconf"
                                         (function sb-alien:long sb-alien:int))
                  #+darwin 58 #+linux 84 #-(or darwin linux) -1))) ; _SC_NPROCESSORS_ONLN
          (when (plusp n) n)))
      4))

(defun render-parallel (scene film &key (threads (%online-cpus)))
  "Render SCENE into FILM across THREADS worker threads.  Returns FILM.

Embarrassingly parallel: SCENE is read-only during a render and every pixel is
written by exactly one thread, so no locking is needed.  Workers pull rows one
at a time from a shared atomic counter rather than owning a fixed share, so a
slow worker (an efficiency core, or one stuck on the rows crossing the glass
sphere's deep dispersion recursion) simply takes fewer rows instead of holding
up the frame while the others sit idle.

Float traps are masked *per worker*: the FP trap mask is thread-local, so each
thread must establish it (see RENDER for why the CUBOID needs it)."
  (let* ((cam   (scene-camera scene))
         (depth (scene-max-depth scene))
         (w     (film-width film))
         (h     (film-height film))
         (inv-w (/ 1.0f0 (float w 1.0f0)))
         (inv-h (/ 1.0f0 (float h 1.0f0)))
         (n     (max 1 (min threads h)))
         ;; The next unclaimed row, in the CAR so ATOMIC-INCF can reach it.
         (next  (list 0)))
    (declare (type fixnum h))
    (flet ((worker ()
             (sb-int:with-float-traps-masked (:invalid :divide-by-zero :overflow)
               ;; ATOMIC-INCF returns the value before the increment.
               (loop for y fixnum = (sb-ext:atomic-incf (car next))
                     while (< y h) do
                       (%render-row scene film cam depth y w inv-w inv-h)))))
      (let ((workers (loop for tid below n
                           collect (sb-thread:make-thread
                                    #'worker
                                    :name (format nil "raylisp-render-~d" tid)))))
        (mapc #'sb-thread:join-thread workers))))
  film)
