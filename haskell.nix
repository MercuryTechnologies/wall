{ pkgs, ... }:
pkgs.haskell.packages.ghc910.extend (
  final: prev: {
    wall = final.callCabal2nix "wall" ./. { };
    wall-graphula = final.callCabal2nix "wall-graphula" ./wall-graphula { };
    wall-demo = final.callCabal2nix "wall-demo" ./wall-demo { };
  }
)
