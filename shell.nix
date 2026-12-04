{ pkgs, ... }:
let
  haskell = pkgs.callPackage ./haskell.nix { };
in
haskell.shellFor {
  packages = p: [
    p.wall
    p.wall-graphula
    p.wall-demo
  ];
  nativeBuildInputs = with pkgs; [
    haskellPackages.cabal-install
    haskellPackages.ghcid
    haskellPackages.hlint
    haskellPackages.hpack
    haskellPackages.fourmolu
    haskellPackages.haskell-language-server
    nixfmt
  ];
  withHoogle = true;
}
