{
  description = "Static bash dependency checker";

  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixpkgs-unstable";
    flake-utils.url = "github:numtide/flake-utils";
  };

  outputs = { self, nixpkgs, flake-utils }:
    flake-utils.lib.eachDefaultSystem (system:
      let
        pkgs = nixpkgs.legacyPackages.${system};

        # Pick a GHC version that has language-bash in nixpkgs.
        # language-bash is available in haskellPackages (GHC default).
        hpkgs = pkgs.haskellPackages;

        bash-dep-check = hpkgs.developPackage {
          root = ./.;
          # language-bash is already in haskellPackages; no overrides needed.
        };
      in
      {
        packages.default = bash-dep-check;

        apps.default = {
          type = "app";
          program = "${bash-dep-check}/bin/bash-dep-check";
        };

        devShells.default = pkgs.mkShell {
          inputsFrom = [ bash-dep-check ];
          packages = [
            hpkgs.cabal-install
            hpkgs.haskell-language-server
            pkgs.bashInteractive
          ];
        };
      });
}
