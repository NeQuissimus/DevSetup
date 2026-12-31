{
  pkgs,
  lib,
  terranix,
  ...
}:

let
  opentofu = pkgs.stdenv.mkDerivation {
    pname = "opentofu";
    version = "1.13.0";
    src = pkgs.fetchurl {
      url = "https://github.com/opentofu/opentofu/releases/download/v1.13.0/tofu_1.13.0_linux_amd64.tar.gz";
      sha256 = "1yqly83jkcxrp08yjax3a0kgf0dq68iwlam76dv4xsjxr1zv630z";
    };
    unpackPhase = ''
      tar -xzf $src
    '';
    sourceRoot = ".";
    dontConfigure = true;
    buildPhase = "true";
    installPhase = ''
      mkdir -p $out/bin
      install -m755 ./tofu $out/bin/tofu
    '';
    meta = {
      mainProgram = "tofu";
      platforms = [ "x86_64-linux" ];
    };
  };
in
pkgs.writeShellApplication {
  name = "udm-se-terranix";
  runtimeInputs = [
    pkgs.python3
    pkgs.nix
    opentofu
  ];
  text = ''
    export UDM_SE_TERRANIX_MODULE=${../../terranix/udm-se.nix}
    export UDM_SE_TERRANIX_FLAKE="path:${terranix}"
    exec python3 ${./main.py} "$@"
  '';
}
