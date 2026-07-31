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

(defun sky-color (scene ray)
  "Background color for a ray that hits nothing: a vertical lerp between the
scene's SKY-BOTTOM (horizon) and SKY-TOP (zenith), driven by the ray
direction's y component."
  (let* ((dir (normalize (ray-direction ray)))
         (a   (* 0.5f0 (+ (vec3-y dir) 1.0f0))))     ; map [-1, 1] -> [0, 1]
    (declare (dynamic-extent dir))
    (v+ (v* (scene-sky-bottom scene) (- 1.0f0 a))
        (v* (scene-sky-top scene) a))))

(defun refract-dir (incident normal ior)
  "Refract unit INCIDENT direction through a surface with outward unit NORMAL,
given IOR (relative to air).  Returns the refracted direction, or NIL on total
internal reflection.

Entering vs. exiting the medium is inferred from the sign of NORMAL·INCIDENT
rather than tracked as ray state: a negative dot means the ray arrives from
outside (flip nothing, ratio 1/ior), a positive one means it's leaving from
inside (flip the normal, ratio ior).  The standard trick for solid,
non-overlapping dielectrics; it does not handle nested transparent objects."
  (let ((cos-i (dot normal incident)))
    (multiple-value-bind (oriented-normal eta)
        (if (< cos-i 0.0f0)
            (values normal (/ 1.0f0 ior))       ; entering: air -> material
            (values (v* normal -1.0f0) ior))    ; exiting:  material -> air
      (let ((refracted (refract incident oriented-normal eta)))
        (if (color-zero-p refracted) nil refracted)))))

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

(defun radiance (scene ray depth)
  "The color seen along RAY: the closest hit's local shading, layered with the
mirror-reflection and refraction terms above, or the sky color on a miss.  A
material's NIL shader resolves to the default +LAMBERTIAN+.  DEPTH counts
remaining bounces and hits zero for deep recursion (facing mirrors, light
trapped in glass), contributing nothing further rather than recursing forever."
  (if (zerop depth)
      +black+
      (let ((hit (scene-intersect scene ray)))
        (if (null hit)
            (sky-color scene ray)
            (let* ((mat    (hit-material hit))
                   (shader (or (and (material-p mat) (material-shader mat))
                               +lambertian+))
                   (local  (shade shader scene ray hit))
                   (k (if (material-p mat) (material-reflectivity mat) +black+))
                   (tr (if (material-p mat) (material-transparency mat) +black+)))
              (if (and (color-zero-p k) (color-zero-p tr))
                  local
                  ;; REFLECT/REFRACT need a unit incident vector; ray directions
                  ;; are non-unit by policy elsewhere, so normalize locally.
                  (let* ((incident (normalize (ray-direction ray)))
                         (normal   (hit-normal hit))
                         (point    (hit-point hit))
                         ;; Unboxed r/g/b accumulator: only the final color
                         ;; escapes, so the per-term blends need not cons.
                         (cr (vec3-x local)) (cg (vec3-y local)) (cb (vec3-z local)))
                    ;; INCIDENT is read here and by REFRACTED-RADIANCE but never
                    ;; retained, so it stacks.
                    (declare (dynamic-extent incident) (type single-float cr cg cb))
                    ;; MACROLET (not FLET) so the accumulator stays as plain
                    ;; locals: closing over mutable CR/CG/CB in a real closure
                    ;; could box them into heap value cells.
                    (macrolet ((blend (weight incoming)
                                 ;; color = color·(1 - w) + w·incoming, per channel.
                                 ;; w = 1 shows only INCOMING, 0 only the existing
                                 ;; color; keeps output energy from exceeding either.
                                 `(let ((w ,weight) (in ,incoming))
                                    (setf cr (+ (* cr (- 1.0f0 (vec3-x w))) (* (vec3-x w) (vec3-x in)))
                                          cg (+ (* cg (- 1.0f0 (vec3-y w))) (* (vec3-y w) (vec3-y in)))
                                          cb (+ (* cb (- 1.0f0 (vec3-z w))) (* (vec3-z w) (vec3-z in)))))))
                      (unless (color-zero-p k)
                        ;; The reflected ray is confined to the recursive call it
                        ;; feeds, so it and its endpoints are stack-allocated.
                        (let* ((rdir   (reflect incident normal))
                               (origin (v+ point (v* normal +bounce-eps+)))
                               (rray   (ray origin rdir)))
                          (declare (dynamic-extent rdir origin rray))
                          (blend k (radiance scene rray (1- depth)))))
                      (unless (color-zero-p tr)
                        (blend tr (refracted-radiance
                                   scene mat incident normal point depth)))
                      (vec3 cr cg cb)))))))))

(defun refracted-radiance (scene mat incident normal point depth)
  "The incoming color for MAT's refraction term: trace the refracted ray (offset
along the *refracted* direction, since it crosses to the far side of the
surface), falling back to a total-internal-reflection bounce where refraction
is impossible.  With an ABBE-NUMBER, trace three independent per-channel rays
with slightly different IORs — the physical divergence that produces color
separation — and take one channel from each."
  (let ((tir nil)
        (tir-computed nil))
    ;; Total internal reflection: 100% of the light that would have transmitted
    ;; instead reflects, regardless of the material's authored REFLECTIVITY.
    ;; Without this fallback, TIR silently drops to dim local shading — which is
    ;; what turns thin glass edges solid black.  Computed lazily and cached: the
    ;; reflected direction doesn't depend on wavelength, so dispersive channels
    ;; that all TIR share one ray.  Offset along the *reflected* direction (the
    ;; reflection stays on the incident side of the surface).
    (flet ((tir-reflect ()
             (unless tir-computed
               ;; The bounce ray is confined to the recursive call, so it stacks.
               (let* ((rdir   (reflect incident normal))
                      (origin (v+ point (v* rdir +bounce-eps+)))
                      (rray   (ray origin rdir)))
                 (declare (dynamic-extent rdir origin rray))
                 (setf tir (radiance scene rray (1- depth))
                       tir-computed t)))
             tir)
           (trace-channel (channel-ior)
             (let ((dir (refract-dir incident normal channel-ior)))
               (when dir
                 (let* ((origin (v+ point (v* dir +bounce-eps+)))
                        (rray   (ray origin dir)))
                   (declare (dynamic-extent origin rray))
                   (radiance scene rray (1- depth)))))))
      (let ((abbe (material-abbe-number mat))
            (ior  (material-ior mat)))
        (if abbe
            (multiple-value-bind (ior-r ior-g ior-b) (dispersion-iors ior abbe)
              ;; One ray per channel; a channel that hits TIR takes its
              ;; component from the shared TIR-reflection ray instead.
              (flet ((chan (channel-ior accessor)
                       (funcall accessor (or (trace-channel channel-ior)
                                             (tir-reflect)))))
                (color (chan ior-r #'vec3-x)
                       (chan ior-g #'vec3-y)
                       (chan ior-b #'vec3-z))))
            (or (trace-channel ior) (tir-reflect)))))))

(defun %render-row (scene film cam depth y w inv-w inv-h)
  "Render scanline Y of FILM (all W pixels), one sample each.  The caller must
have float traps masked (see RENDER) — this is the shared inner loop of the
serial and parallel renderers."
  (declare (type fixnum y w) (type single-float inv-w inv-h))
  ;; Flip y because the film has (0, 0) at the top-left while the camera's t = 0
  ;; is the bottom of the image.
  (let ((tt (- 1.0f0 (* (+ y 0.5f0) inv-h))))
    (dotimes (x w)
      ;; Sample at the pixel center.  The primary ray is read by RADIANCE but
      ;; never retained, so — with CAMERA-RAY inlined — it stacks.
      (let* ((s   (* (+ x 0.5f0) inv-w))
             (ray (camera-ray cam s tt)))
        (declare (dynamic-extent ray))
        (film-set-pixel film x y (radiance scene ray depth))))))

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
written by exactly one thread, so no locking is needed.  Rows are striped across
workers (y = tid, tid+threads, ...) rather than split into contiguous bands, so
the uneven per-row cost (rows crossing the glass sphere's deep dispersion
recursion are far heavier) spreads evenly instead of stalling on one band.

Float traps are masked *per worker*: the FP trap mask is thread-local, so each
thread must establish it (see RENDER for why the CUBOID needs it)."
  (let* ((cam   (scene-camera scene))
         (depth (scene-max-depth scene))
         (w     (film-width film))
         (h     (film-height film))
         (inv-w (/ 1.0f0 (float w 1.0f0)))
         (inv-h (/ 1.0f0 (float h 1.0f0)))
         (n     (max 1 (min threads h))))
    (flet ((worker (tid)
             (sb-int:with-float-traps-masked (:invalid :divide-by-zero :overflow)
               (loop for y fixnum from tid below h by n do
                 (%render-row scene film cam depth y w inv-w inv-h)))))
      (let ((workers (loop for tid below n
                           collect (sb-thread:make-thread
                                    #'worker :arguments (list tid)
                                    :name (format nil "raylisp-render-~d" tid)))))
        (mapc #'sb-thread:join-thread workers))))
  film)
