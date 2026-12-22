{
  inputs = {
    utils.url = "github:numtide/flake-utils";
  };

  outputs = { self, nixpkgs, utils }:

  utils.lib.eachDefaultSystem (system:
    let
      pkgs = import nixpkgs { inherit system; };
      beaker = import ./beaker.nix { inherit pkgs; };
      helpers = import ./default.nix { inherit pkgs; };
    in {
      packages = helpers // { default = beaker; };
    });
}
