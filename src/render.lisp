;;;; src/render.lisp
;;;;
;;;; Everything a ray passes through between the camera and the film, in three
;;;; parts: the SCENE and its closest-hit and any-hit queries, the SHADERS, and
;;;; the recursive integrator with the serial and parallel render loops.
;;;;
;;;; They share one file because the file is BLOCK COMPILED (see raylisp.asd):
;;;; SBCL compiles every function here as one unit, so a call between two of
;;;; them jumps straight to the code and passes its floats in registers.  An
;;;; ordinary call goes through the function's name and hands all but the first
;;;; few arguments over in memory — and on this path a call carries a ray, a
;;;; point and a normal, nine floats.  A block cannot span files, which is why
;;;; scene.lisp and shader.lisp were folded in here.
;;;;
;;;; The price: recompiling one function from this file at the REPL does not
;;;; reach its callers inside the block.  Reload the file instead.

(in-package #:raylisp)

;;;; ==========================================================================
;;;; Part 1: the scene
;;;; ==========================================================================
;;;;
;;;; The scene: a camera plus everything it can see.  Mirrors the core of
;;;; ~/devel/ray/src/scene.rs, minus the BVH.
;;;;
;;;; The Rust scene splits shapes into a BVH (finite bounds) and a flat list
;;;; (infinite shapes), for accelerated traversal.  Here we keep ALL shapes in
;;;; one flat list and test every ray against every shape — O(n) per ray, but
;;;; correct and simple.  A BVH is a later increment; when it lands, this is
;;;; where the finite/infinite split (using SHAPE-INFINITE-P) will live.

;; The original hardcoded sky palette, kept as defaults so a scene that doesn't
;; override the sky renders with the dusk gradient of the FILM gradient test.
(defparameter +default-sky-bottom+ (color 0.4f0 0.5f0 0.7f0)
  "Sky color at the horizon (ray direction y = -1).")
(defparameter +default-sky-top+ (color 0.08f0 0.18f0 0.5f0)
  "Sky color at the zenith (ray direction y = +1).")

(defconstant +default-max-depth+ 8
  "Default recursion cap for RADIANCE's reflection/refraction bounces.  Not
tunable-away: two facing mirrors would otherwise reflect each other forever.")

(defstruct (scene (:constructor %make-scene) (:conc-name scene-))
  (camera     nil :type (or null camera))
  (shapes     nil :type list)   ; every SHAPE, tested directly (no BVH yet)
  ;; The same shapes again, sorted by geometry type (filled in by SCENE).  The
  ;; ray queries walk these rather than SHAPES: within one vector every shape
  ;; has the same geometry, so its kernel is named outright and nothing is
  ;; dispatched per shape per ray.
  (spheres    #() :type simple-vector)
  (planes     #() :type simple-vector)
  (rects      #() :type simple-vector)
  (cuboids    #() :type simple-vector)
  (lights     nil :type list)   ; LIGHT instances
  ;; Environmental ambient light reaching every surface from every direction —
  ;; a non-physical stand-in for indirect bounce light.  A shader multiplies it
  ;; by the surface albedo and adds it as a floor.  Defaults to black (none).
  (ambient    +black+ :type vec3)
  (sky-bottom +default-sky-bottom+ :type vec3)
  (sky-top    +default-sky-top+    :type vec3)
  ;; Recursion cap for RADIANCE's mirror/refraction bounces.
  (max-depth  +default-max-depth+ :type (integer 0)))

(defun scene (camera shapes lights &key (ambient +black+)
                                        (sky-bottom +default-sky-bottom+)
                                        (sky-top +default-sky-top+)
                                        (max-depth +default-max-depth+))
  "A scene viewed through CAMERA, containing SHAPES lit by LIGHTS.  AMBIENT is
the environmental floor light; SKY-BOTTOM/SKY-TOP are the background gradient
endpoints (pass the same color twice for a flat background).  MAX-DEPTH caps
the reflection/refraction recursion in RADIANCE."
  (flet ((of-type (geometry-type)
           (coerce (remove-if-not (lambda (shape)
                                    (typep (shape-geometry shape) geometry-type))
                                  shapes)
                   'simple-vector)))
    (%make-scene :camera camera :shapes shapes :lights lights
                 :spheres (of-type 'sphere) :planes (of-type 'plane)
                 :rects (of-type 'rect) :cuboids (of-type 'cuboid)
                 :ambient ambient :sky-bottom sky-bottom :sky-top sky-top
                 :max-depth max-depth)))

(defmacro do-shapes-by-kernel ((shape hit-kernel occluded-kernel) scene
                               &body body)
  "Run BODY for every shape in SCENE, one geometry type at a time, with SHAPE
bound to the shape and HIT-KERNEL / OCCLUDED-KERNEL bound, as local macros, to
that type's two intersection kernels.  BODY is expanded once per type."
  (let ((group (gensym "GROUP")) (i (gensym "I")))
    `(progn
       ,@(loop for (accessor hit occluded)
                 in '((scene-spheres %sphere-hit %sphere-occluded-local)
                      (scene-planes  %plane-hit  %plane-occluded-local)
                      (scene-rects   %rect-hit   %rect-occluded-local)
                      (scene-cuboids %cuboid-hit %cuboid-occluded-local))
               collect `(let ((,group (,accessor ,scene)))
                          (dotimes (,i (length ,group))
                            (let ((,shape (svref ,group ,i)))
                              (macrolet ((,hit-kernel (&rest arguments)
                                           `(,',hit ,@arguments))
                                         (,occluded-kernel (&rest arguments)
                                           `(,',occluded ,@arguments)))
                                ,@body))))))))

;;; Both scene queries are inline: each has few call sites (%RADIANCE for the
;;; closest hit, the lit shaders for occlusion), and inlined they take the ray
;;; and return the hit in float registers, where a full call passes all but the
;;; first few arguments through memory.
(declaim (inline %scene-hit %scene-occluded))
(declaim (ftype (function (t single-float single-float single-float
                             single-float single-float single-float)
                          (values t single-float
                                  single-float single-float single-float
                                  single-float single-float single-float
                                  &optional))
                %scene-hit))
(defun/v %scene-hit (scene (vec o) (vec d))
  "The closest forward hit of the ray with origin O and direction D against any
shape in SCENE, as scalars:
(VALUES SHAPE TT PX PY PZ NX NY NZ) in world space, SHAPE being NIL on a full
miss.  Flat loop over every shape (no acceleration structure yet), one geometry
type at a time.  Allocates nothing: the running best is seven float locals, not
a hit record.

Compares shapes on their local hits and only lifts the winner up to world space
(%SHAPE-FINISH-HIT), so the losing shapes never pay for those transforms."
  (let ((best-shape nil)
        (best-tt 0.0f0)
        (bpx 0.0f0) (bpy 0.0f0) (bpz 0.0f0)
        (bnx 0.0f0) (bny 0.0f0) (bnz 0.0f0))
    (declare (type single-float best-tt bpx bpy bpz bnx bny bnz))
    ;; The ray arrives as six floats, so no shape reads it from memory.
    (do-shapes-by-kernel (shape hit-kernel occluded-kernel) scene
      (multiple-value-bind (tt px py pz nx ny nz)
          (vcall %shape-hit-by hit-kernel shape (vec o) (vec d))
        (when (and (> tt 0.0f0)
                   (or (null best-shape) (< tt best-tt)))
          (setf best-shape shape
                best-tt tt
                bpx px bpy py bpz pz
                bnx nx bny ny bnz nz))))
    (if best-shape
        (multiple-value-bind (px py pz nx ny nz)
            (%shape-finish-hit best-shape bpx bpy bpz bnx bny bnz)
          (values best-shape best-tt px py pz nx ny nz))
        (values nil 0.0f0 0.0f0 0.0f0 0.0f0 0.0f0 0.0f0 0.0f0))))

(defun scene-intersect (scene ray)
  "The closest forward hit of RAY against any shape in SCENE as a world-space
HIT, or NIL on a full miss.  The allocating convenience face of %SCENE-HIT."
  (multiple-value-bind (shape tt px py pz nx ny nz)
      (with-ray-components (ox oy oz dx dy dz) ray
        (%scene-hit scene ox oy oz dx dy dz))
    (when shape
      (hit tt (vec3 px py pz) (vec3 nx ny nz) (shape-material shape)))))

(declaim (ftype (function (t single-float single-float single-float
                             single-float single-float single-float
                             single-float single-float)
                          boolean)
                %scene-occluded))
(defun/v %scene-occluded (scene (vec o) (vec d) t-min t-max)
  "True when ANY shape in SCENE meets the ray with origin O and direction D at
a parameter t in (T-MIN, T-MAX).  Used for shadow rays: we only care that
something blocks the light, not which shape, so we stop at the first occluder."
  (do-shapes-by-kernel (shape hit-kernel occluded-kernel) scene
    (when (vcall %shape-occluded-by occluded-kernel shape (vec o) (vec d)
                 t-min t-max)
      (return-from %scene-occluded t)))
  nil)

(declaim (ftype (function (scene ray single-float single-float) boolean)
                scene-occluded))
(defun scene-occluded (scene ray t-min t-max)
  "True when ANY shape in SCENE intersects RAY at a parameter t in
(T-MIN, T-MAX).  The ray-taking face of %SCENE-OCCLUDED."
  (with-ray-components (ox oy oz dx dy dz) ray
    (%scene-occluded scene ox oy oz dx dy dz t-min t-max)))

;;;; ==========================================================================
;;;; Part 2: shading
;;;; ==========================================================================
;;;;
;;;; Surface shading.  Mirrors ~/devel/ray/src/shader.rs.
;;;;
;;;; A SHADER decides what color a ray-hit produces.  The render loop calls
;;;; SHADE whenever a ray hits a surface; the choice of shader controls the
;;;; look without the renderer caring.  Rust models this as a `Shader` trait
;;;; with a closed `ShaderKind` enum for dispatch; here it's the same pattern
;;;; we used for GEOMETRY and LIGHT — a base class SHADER plus a SHADE generic,
;;;; with one subclass per model.  Adding Phong/Blinn-Phong later is one class
;;;; + one SHADE method, no changes to the renderer or material.
;;;;
;;;; Two models today:
;;;;   NORMAL-AS-COLOR — debug viz: surface normal mapped to RGB, no lights.
;;;;   LAMBERTIAN      — cosine-weighted diffuse over every light, with shadow
;;;;                     rays and an ambient floor.  The smallest "real" model.

;; A tiny offset (in the shadow ray's own t parameter) away from the surface,
;; so a shadow ray doesn't immediately self-hit its origin surface through
;; floating-point error.  Too small -> "shadow acne"; too large -> the shadow
;; detaches ("Peter Panning").  1e-3 sits comfortably in the middle at our scale.
(declaim (type single-float +shadow-t-min+))
(defparameter +shadow-t-min+ 1e-3
  "Near cutoff for shadow rays, to avoid self-shadowing at the hit point.")

;; The workers take the hit as scalars — point P, unit normal N (three floats
;; each, see DEFUN/V in vec3.lisp) and the material — and return the color as
;; (VALUES R G B): both cross a function boundary, where a struct would have to
;; be heap-allocated.  Inside a worker they stay scalars too, so no vec3 or ray
;; is built per light.  A color bound by VLET has its red, green and blue in
;; .X .Y .Z, like any other vector.
;;
;; Like GEOMETRY, the shading models are a closed set of stateless DEFSTRUCT
;; singletons, so SHADE dispatches with ETYPECASE over per-type workers
;; (%SHADE-...) rather than a CLOS generic — the Rust `enum ShaderKind` + `match`
;; analog.  Structs give a sealed, direct-layout TYPEP; the dispatcher lives at
;; the end of this part, once every model is defined.

;;; --- NORMAL-AS-COLOR: debug visualization ---------------------------------

(defstruct (normal-as-color (:constructor make-normal-as-color))
  "Debug shader: maps the world-space normal into RGB by sending each component
from [-1, 1] into [0, 1].  Ignores lights.  A reliable canary for 'is the
intersection geometry right?'")

(defvar +normal-as-color+ (make-normal-as-color)
  "Shared stateless NORMAL-AS-COLOR instance.")

(defun %shade-normal-as-color (nx ny nz)
  ;; 0.5 * (N + 1)
  (declare (type single-float nx ny nz))
  (values (* (+ nx 1.0f0) 0.5f0)
          (* (+ ny 1.0f0) 0.5f0)
          (* (+ nz 1.0f0) 0.5f0)))

;;; --- the light loop shared by the lit models -------------------------------

(defmacro do-lit-lights ((intensity to-light cos-theta) (scene point normal)
                         &body body)
  "Run BODY once for each light in SCENE that actually reaches the surface at
vector POINT with unit normal vector NORMAL, with the vector INTENSITY bound to
the light's color there, the vector TO-LIGHT to the unit direction toward it
and COS-THETA to N.L.

Three kinds of light are skipped, cheapest test first: one the surface faces
away from, one whose own falloff has zeroed this point out (a spotlight outside
its cone), and one hidden behind an occluder."
  (let ((light (gensym "LIGHT")) (position (gensym "POSITION"))
        (span (gensym "SPAN")))
    `(dolist (,light (scene-lights ,scene))
       (vlet ((,position (vec3-values (light-position ,light)))
              (,span     (%v- (vec ,position) (vec ,point)))
              (,to-light (%normalize (vec ,span))))
         (let ((,cos-theta (vcall %dot (vec ,normal) (vec ,to-light))))
           ;; Back-face cull before the (expensive) shadow query.
           (when (> ,cos-theta 0.0f0)
             (vlet ((,intensity (%light-rgb ,light (vec ,point))))
               (unless (vcall %zero-p (vec ,intensity))
                 ;; Shadow ray with the UN-normalized direction (light - P): the
                 ;; light lands at exactly t = 1, so t-max = 1 rejects occluders
                 ;; that are actually beyond the light.
                 (unless (vcall %scene-occluded ,scene (vec ,point) (vec ,span)
                                +shadow-t-min+ 1.0f0)
                   ,@body)))))))))

;;; --- LAMBERTIAN: cosine-weighted diffuse ----------------------------------

(defstruct (lambertian (:constructor make-lambertian))
  "Lambertian diffuse over every light: for each light reaching the surface, add
albedo * intensity * max(0, N.L), plus a non-physical ambient floor (scene
ambient * albedo) that lifts deep shadows off pure black.  Fires a shadow ray
per light and drops occluded ones; back-face culls first.")

(defvar +lambertian+ (make-lambertian)
  "Shared stateless LAMBERTIAN instance — the default shading model.")

(defun/v %shade-lambertian (scene (vec p) (vec n) mat)
  (vlet ((albedo  (vec3-values (material-albedo mat)))
         (ambient (vec3-values (scene-ambient scene))))
    ;; Accumulate in unboxed r/g/b, which stay in registers and leave as three
    ;; values.
    ;; Ambient floor — environmental light * this surface's albedo.
    (let ((r (* ambient.x albedo.x))
          (g (* ambient.y albedo.y))
          (b (* ambient.z albedo.z)))
      (declare (type single-float r g b))
      (do-lit-lights (light to-light cos-theta) (scene p n)
        ;; color += albedo * intensity * cos-theta, per channel
        (incf r (* albedo.x light.x cos-theta))
        (incf g (* albedo.y light.y cos-theta))
        (incf b (* albedo.z light.z cos-theta)))
      (values r g b))))

;;; --- PHONG: diffuse + reflection-vector specular --------------------------

(defstruct (phong (:constructor make-phong))
  "Phong shading: everything LAMBERTIAN does (ambient floor, per-light diffuse,
shadow rays, back-face culling) plus a view-dependent specular highlight —
material-specular * intensity * max(0, R.V)^shininess, where R is the light
direction reflected about the normal and V points back toward the camera.  The
highlight is NOT tinted by albedo (a red plastic ball shows a white glint).")

(defvar +phong+ (make-phong)
  "Shared stateless PHONG instance.")

(defun/v %shade-phong (scene (vec d) (vec p) (vec n) mat)
  (vlet ((albedo   (vec3-values (material-albedo mat)))
         (specular (vec3-values (material-specular mat)))
         (ambient  (vec3-values (scene-ambient scene)))
         ;; Back toward the camera; the ray direction D may be non-unit and
         ;; points into the scene, hence flip and normalize.
         (back     (%v* (vec d) -1.0f0))
         (view     (%normalize (vec back))))
    ;; Unboxed r/g/b accumulator (see %SHADE-LAMBERTIAN).
    (let ((shininess (material-shininess mat))
          (r (* ambient.x albedo.x))
          (g (* ambient.y albedo.y))
          (b (* ambient.z albedo.z)))
      (declare (type single-float r g b))
      (do-lit-lights (light to-light cos-theta) (scene p n)
        ;; Diffuse — identical to Lambertian.
        (incf r (* albedo.x light.x cos-theta))
        (incf g (* albedo.y light.y cos-theta))
        (incf b (* albedo.z light.z cos-theta))
        ;; Specular — reflect the incoming beam (-L) about the normal and
        ;; measure alignment with the view direction.
        (vlet ((incoming  (%v* (vec to-light) -1.0f0))
               (reflected (%reflect (vec incoming) (vec n))))
          (let ((spec (expt (max 0.0f0 (vcall %dot (vec reflected) (vec view)))
                            shininess)))
            (incf r (* specular.x light.x spec))
            (incf g (* specular.y light.y spec))
            (incf b (* specular.z light.z spec)))))
      (values r g b))))

;;; --- BLINN-PHONG: diffuse + half-vector specular --------------------------

(defstruct (blinn-phong (:constructor make-blinn-phong))
  "Blinn-Phong shading: like PHONG, but the specular term uses the half-vector
H (the normalized sum of view and light directions) — material-specular *
intensity * max(0, N.H)^shininess.  N.H peaks when the normal bisects the
eye/light angle, a cheaper stand-in for Phong's R.V that skips the per-light
reflection vector.  Its lobe is wider than Phong's at the same exponent.")

(defvar +blinn-phong+ (make-blinn-phong)
  "Shared stateless BLINN-PHONG instance.")

(defun/v %shade-blinn-phong (scene (vec d) (vec p) (vec n) mat)
  (vlet ((albedo   (vec3-values (material-albedo mat)))
         (specular (vec3-values (material-specular mat)))
         (ambient  (vec3-values (scene-ambient scene)))
         ;; Unit vector back toward the camera (see %SHADE-PHONG).
         (back     (%v* (vec d) -1.0f0))
         (view     (%normalize (vec back))))
    ;; Unboxed r/g/b accumulator (see %SHADE-LAMBERTIAN).
    (let ((shininess (material-shininess mat))
          (r (* ambient.x albedo.x))
          (g (* ambient.y albedo.y))
          (b (* ambient.z albedo.z)))
      (declare (type single-float r g b))
      (do-lit-lights (light to-light cos-theta) (scene p n)
        ;; Diffuse — identical to Lambertian.
        (incf r (* albedo.x light.x cos-theta))
        (incf g (* albedo.y light.y cos-theta))
        (incf b (* albedo.z light.z cos-theta))
        ;; Specular — half-vector between view and light directions.
        (vlet ((half-raw (%v+ (vec view) (vec to-light)))
               (half     (%normalize (vec half-raw))))
          (let ((spec (expt (max 0.0f0 (vcall %dot (vec n) (vec half)))
                            shininess)))
            (incf r (* specular.x light.x spec))
            (incf g (* specular.y light.y spec))
            (incf b (* specular.z light.z spec)))))
      (values r g b))))

;;; --- closed-set shader dispatch -------------------------------------------

(declaim (ftype (function (t t single-float single-float single-float
                            single-float single-float single-float
                            single-float single-float single-float t)
                          (values single-float single-float single-float
                                  &optional))
                %shade))
(defun/v %shade (shader scene (vec d) (vec p) (vec n) mat)
  "The color, as (VALUES R G B), of a world-space hit at point P with unit
normal N and material MAT under SHADER, given the enclosing SCENE and the
direction D of the incoming ray.  Dispatches over the closed set of shading
models.  Allocates nothing."
  (etypecase shader
    (lambertian      (vcall %shade-lambertian scene (vec p) (vec n) mat))
    (phong           (vcall %shade-phong scene (vec d) (vec p) (vec n) mat))
    (blinn-phong     (vcall %shade-blinn-phong scene (vec d) (vec p) (vec n) mat))
    (normal-as-color (vcall %shade-normal-as-color (vec n)))))

(defun shade (shader scene ray hit)
  "The COLOR of HIT (a world-space ray-surface intersection) under SHADER, given
the enclosing SCENE and incoming RAY.  The allocating convenience face of
%SHADE, which the renderer calls directly.  RAY may be NIL for a shader that
ignores the view direction (LAMBERTIAN, NORMAL-AS-COLOR)."
  (vlet ((d (vec3-values (if ray (ray-direction ray) +black+)))
         (p (vec3-values (hit-point hit)))
         (n (vec3-values (hit-normal hit))))
    (multiple-value-call #'color
      (vcall %shade shader scene (vec d) (vec p) (vec n) (hit-material hit)))))

;;;; ==========================================================================
;;;; Part 3: the integrator and the render loops
;;;; ==========================================================================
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
