{ pkgs, ... }:

pkgs.writeShellApplication {
  name = "udm-se-bootstrap";
  runtimeInputs = [
    pkgs.python3
    pkgs.nix
  ];
  text = ''
    exec python3 ${./main.py} "$@"
  '';
}
