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

        bash-dependencies = hpkgs.developPackage {
          root = ./.;
          # language-bash is already in haskellPackages; no overrides needed.
        };
      in
      {
        packages.default = bash-dependencies;

        apps.default = {
          type = "app";
          program = "${bash-dependencies}/bin/bash-dependencies";
        };

        devShells.default = pkgs.mkShell {
          inputsFrom = [ bash-dependencies ];
          packages = [
            hpkgs.cabal-install
            hpkgs.haskell-language-server
            pkgs.bashInteractive
          ];
        };
      });
}
