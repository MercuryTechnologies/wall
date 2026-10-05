{
  description = "Another brick in the wall";

  inputs = {
    nixpkgs.url = "nixpkgs/nixpkgs-unstable";
    flake-utils.url = "github:numtide/flake-utils";
  };

  outputs = {
    self,
    nixpkgs,
    flake-utils,
    ...
  }:
    flake-utils.lib.eachSystem ["x86_64-linux" "x86_64-darwin" "aarch64-darwin"] (system: let
      pkgs = import nixpkgs {
        inherit system;
        config.allowBroken = true;
      };
      wall = pkgs.callPackage ./wall.nix {};
    in {
      devShell = import ./shell.nix {
        inherit pkgs;
      };
      defaultPackage = wall;
      packages = flake-utils.lib.flattenTree {
        inherit wall;
      };
      checks = {
        hlint =
          pkgs.runCommand "hlint" {
            nativeBuildInputs = [pkgs.haskellPackages.hlint];
          }
          ''
            hlint ${self}
            touch $out
          '';
        test = pkgs.haskell.lib.doCheck wall;
      };
    });
}
