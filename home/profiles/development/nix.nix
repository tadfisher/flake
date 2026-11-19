{ pkgs, ... }:

{
  home.packages = with pkgs; [
    binutils
    nix-prefetch-github
    nix-prefetch-scripts
    nox
    patchelf
    nixfmt
  ];
}
