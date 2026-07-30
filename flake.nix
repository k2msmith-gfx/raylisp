{
  description = "raylisp — a Common Lisp raytracer experiment (SBCL)";

  inputs = {
    nixpkgs.url = "github:nixos/nixpkgs/nixos-26.05";
    flake-utils.url = "github:numtide/flake-utils";
  };

  outputs = { self, nixpkgs, flake-utils }:
    flake-utils.lib.eachDefaultSystem (system:
      let
        pkgs = nixpkgs.legacyPackages.${system};

        # SBCL with its ASDF systems provided reproducibly by nixpkgs — no
        # ~/quicklisp bootstrap needed.  Add libraries to this list; they become
        # loadable via (asdf:load-system ...) or (require ...) in the REPL.
        sbcl' = pkgs.sbcl.withPackages (ps: with ps; [
          alexandria
          fiveam      # test framework (the `cargo test` analog lives in tests/)
        ]);
      in {
        devShells.default = pkgs.mkShell {
          packages = [ sbcl' ];

          # Let ASDF find raylisp.asd when SBCL starts from anywhere in the tree.
          # No trailing ":" — the sbcl.withPackages wrapper already appends the
          # "inherit defaults" marker, and ASDF permits only one.
          shellHook = ''
            export CL_SOURCE_REGISTRY="$PWD//"
          '';
        };
      });
}
