{
  description = "Another brick in the wall";

  inputs = {
    nixpkgs.url = "nixpkgs/nixpkgs-unstable";
  };

  outputs = {
    self,
    nixpkgs,
    ...
  }: let
    supportedSystems = [
      "x86_64-linux"
      "x86_64-darwin"
      "aarch64-darwin"
    ];

    forAllSystems = function:
      nixpkgs.lib.genAttrs supportedSystems
      (system:
        function (import nixpkgs {
          inherit system;
          config.allowBroken = true;
        }));
  in {
    devShells = forAllSystems (pkgs: {
      default = import ./shell.nix {inherit pkgs;};
    });

    packages = forAllSystems (pkgs: let
      wall = pkgs.callPackage ./wall.nix {};
    in {
      inherit wall;
      default = wall;
    });

    checks = forAllSystems (pkgs: let
      wall = pkgs.callPackage ./wall.nix {};
    in {
      hlint =
        pkgs.runCommand "hlint" {
          nativeBuildInputs = [pkgs.haskellPackages.hlint];
        } ''
          hlint ${self}
          touch $out
        '';
      test = pkgs.haskell.lib.doCheck wall;
    });
  };
}
