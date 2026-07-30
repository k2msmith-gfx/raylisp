# raylisp

An experimental raytracer written in **Common Lisp** (SBCL), developed
interactively from Doom Emacs + Sly.

This is a spike / playground — the companion to [`ray`](../ray) — starting from a
bare vector library and growing outward.

## Dev environment (Nix)

The dev shell provides SBCL with its Lisp dependencies pinned by nixpkgs (no
`~/quicklisp` bootstrap required — add libraries in `flake.nix` under
`sbcl.withPackages`):

```sh
nix develop        # or: direnv allow   (an .envrc with `use flake` is provided)
```

`CL_SOURCE_REGISTRY` is set to the project root so ASDF finds `raylisp.asd` from
anywhere in the tree.

## Editing (Doom Emacs + Sly)

For Sly to use the flake's SBCL (with `alexandria` and `CL_SOURCE_REGISTRY`),
Emacs must launch it *inside* the dev-shell environment. Two ways:

- **direnv (recommended):** enable Doom's `:tools direnv` module (it is
  currently commented out in `init.el`), then `direnv allow` here. `M-x sly`
  from any project file then inherits the flake env automatically.
- **Or launch Emacs from the shell:** `nix develop` then start Emacs from that
  shell, so the whole session inherits the env.

Without one of these, `M-x sly` starts the *system* SBCL, which lacks
`alexandria` and the source registry, and the load will fail.

```
M-x sly           ; starts SBCL under Sly
```

Then, at the REPL:

```lisp
(asdf:load-system "raylisp")
(in-package :raylisp)
(normalize (vec3 1.0 2.0 2.0))
```

Numbers are **single-float** (`f32`), to stay apples-to-apples with the Rust /
glam `Vec3<f32>` implementation this project is benchmarked against.

## Testing

Tests use [FiveAM](https://github.com/lispci/fiveam), structured like the Rust
project's per-file `#[cfg(test)] mod tests`: a root suite `RAYLISP` with one
child suite per source module. The `cargo test` analog is `asdf:test-system`:

```sh
# From a shell (fails with non-zero status on any red test):
sbcl --non-interactive \
     --eval '(require :asdf)' \
     --eval '(asdf:test-system "raylisp")'
```

Interactively from Sly:

```lisp
(raylisp/test:run-tests)            ; whole suite
(fiveam:run! 'raylisp/test::vec3)   ; just one module
```

## Layout

```
flake.nix          Nix dev shell (SBCL + alexandria + fiveam)
.envrc             direnv: use flake
raylisp.asd        ASDF systems: raylisp + raylisp/test
package.lisp       the RAYLISP package
src/vec3.lisp      single-float 3-vector (the seed)
src/quat.lisp      quaternion: from-axis-angle
src/mat4.lisp      column-major 4x4 matrix (translate/scale/quat, inverse, normal)
src/ray.lisp       ray: origin + direction, ray-at, ray-transform, print-object
src/aabb.lisp      axis-aligned bounding box (corners, transform, slab hit)
src/geometry.lisp  the Geometry protocol (CLOS generics) + hit/local-hit records
src/sphere.lisp    canonical unit sphere (intersect/occlude/bounds)
src/plane.lisp     canonical infinite xz-plane (the first unbounded geometry)
src/shape.lisp     places a Geometry in the world by an affine transform
src/color.lisp     Color = Vec3 alias (linear RGB) + +black+
src/camera.lisp    pinhole camera: viewport ray generation
src/film.lisp      image buffer + binary PPM (P6) file output
tests/             FiveAM suites (one file per source module)
```
