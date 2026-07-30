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
(normalize (vec3 1d0 2d0 2d0))
```

## Layout

```
flake.nix        Nix dev shell (SBCL + deps)
.envrc           direnv: use flake
raylisp.asd      ASDF system definition
package.lisp     the RAYLISP package
src/vec3.lisp    double-float 3-vector (the seed)
```
