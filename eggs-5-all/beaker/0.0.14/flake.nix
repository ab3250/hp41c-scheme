{
  inputs = {
    flake-utils.url = "github:numtide/flake-utils";
  };

  outputs = { self, nixpkgs, flake-utils }:
    flake-utils.lib.eachDefaultSystem (system: {
      defaultPackage = import ./beaker.nix {
        pkgs = nixpkgs.legacyPackages.${system};
      };
    });
}
