{ pkgs, ... }:
let
  haskell = pkgs.callPackage ./haskell.nix { };
in
haskell.wall-graphula
