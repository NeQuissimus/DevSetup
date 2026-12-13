{ inputs, pkgs, ... }:
{
  imports = [
    ./firefox.nix
    ./generic.nix
    ./git.nix
    ./kitty.nix
    ./niri.nix
    #    ./omp.nix
    ./vscodium.nix
    ./zellij.nix
    ./zsh.nix
  ];
}
