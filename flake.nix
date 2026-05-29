{
  inputs = { flake-utils.url = "github:numtide/flake-utils"; };

  outputs = { self, nixpkgs, flake-utils }:
    flake-utils.lib.eachDefaultSystem (system:
      with import nixpkgs { inherit system; };
      with self.packages.${system};
      {
        packages.default = haskellPackages.callCabal2nix "" ./. {};
        devShells.default = default.env;
      }
    );
}
