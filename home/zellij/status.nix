{ pkgs, ... }:

let
  version = "0.25.0";
in
pkgs.stdenvNoCC.mkDerivation (finalAttrs: {
  inherit version;

  pname = "zellij-zjstatus";

  src = pkgs.fetchurl {
    url = "https://github.com/dj95/zjstatus/releases/download/v${version}/zjstatus.wasm";
    sha256 = "sha256-KCzqshnlbhkIyfrDOQckH+bD4e99hfqrPl9DjO+HuP4=";
  };

  phases = [
    "installPhase"
    "patchPhase"
  ];

  installPhase = ''
    mkdir -p "$out/share/zellij/"
    install -Dm0644 $src "$out/share/zellij/zjstatus.wasm"
  '';
})
