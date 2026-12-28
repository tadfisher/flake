{ pkgs, ... }:

{
  home.packages = with pkgs; [
    binutils
    nix-prefetch-github
    nix-prefetch-scripts
    patchelf
    nixfmt
  ];
}
