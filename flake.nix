{
  description = "Another brick in the wall";

  inputs = {
    nixpkgs.url = "nixpkgs/nixpkgs-unstable";
  };

  outputs =
    {
      self,
      nixpkgs,
      ...
    }:
    let
      supportedSystems = [
        "x86_64-linux"
        "x86_64-darwin"
        "aarch64-darwin"
      ];

      forAllSystems =
        function:
        nixpkgs.lib.genAttrs supportedSystems (
          system:
          function (
            import nixpkgs {
              inherit system;
              config.allowBroken = true;
            }
          )
        );
    in
    {
      devShells = forAllSystems (pkgs: {
        default = import ./shell.nix { inherit pkgs; };
      });

      formatter = forAllSystems (pkgs: pkgs.nixfmt);

      packages = forAllSystems (
        pkgs:
        let
          wall = pkgs.callPackage ./wall.nix { };
          wall-graphula = pkgs.callPackage ./wall-graphula.nix { };
        in
        {
          inherit wall wall-graphula;
          default = wall;
        }
      );

      checks = forAllSystems (
        pkgs:
        let
          wall = pkgs.callPackage ./wall.nix { };
          wall-graphula = pkgs.callPackage ./wall-graphula.nix { };
        in
        {
          hlint =
            pkgs.runCommand "hlint"
              {
                nativeBuildInputs = [ pkgs.haskellPackages.hlint ];
              }
              ''
                hlint --hint ${./.hlint.yaml} ${self}
                touch $out
              '';
          format =
            pkgs.runCommand "format"
              {
                nativeBuildInputs = [
                  pkgs.haskellPackages.fourmolu
                  pkgs.nixfmt
                  pkgs.findutils
                ];
              }
              ''
                cd ${self}
                find src test wall-graphula/src wall-graphula/test wall-graphula/app -name '*.hs' -exec fourmolu --mode check {} +
                nixfmt --check .
                touch $out
              '';
          test = pkgs.haskell.lib.doCheck wall;
          test-wall-graphula = pkgs.haskell.lib.doCheck wall-graphula;
          lint-no-db =
            pkgs.runCommand "lint-no-db"
              {
                nativeBuildInputs = [ wall-graphula ];
              }
              ''
                printf '{"name":"empty","laid":[]}' > empty.wall.json
                WALL_DB=./should-not-exist.db wall-graphula lint empty.wall.json
                test ! -e should-not-exist.db
                touch $out
              '';
        }
      );
    };
}
