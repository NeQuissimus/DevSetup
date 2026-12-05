{ pkgs, config, lib, ... }:
{
  environment.systemPackages = [
    pkgs.strata
  ];

  programs.omp.enable = true;

  services.strata = {
    enable = false;
#    family = "coder";
#    model = "IQ1_M";
    openFirewall = true;
    port = 8080;
    vision = "off";
  };

  # Load the model lazily (first request loads it) and unload it after an idle
  # period, instead of loading it into RAM at service start. The strata.nix
  # module's prefetch writes config.json at ExecStartPre; strata-serve reads
  # lazy_load / idle_unload_s straight from that file, so we merge them in
  # right before the server starts.
  systemd.services.strata.serviceConfig.ExecStart = lib.mkForce (pkgs.writeShellScript "strata-serve-lazy" ''
    cfg="$STATE_DIRECTORY/config.json"
    if [ -f "$cfg" ]; then
      tmp="$(${pkgs.coreutils}/bin/mktemp)"
      ${pkgs.jq}/bin/jq '. + {lazy_load: true, idle_unload_s: 600}' "$cfg" > "$tmp"
      ${pkgs.coreutils}/bin/mv "$tmp" "$cfg"
    fi
    exec ${pkgs.strata}/bin/strata-serve --engine strata --config "$cfg" --port ${toString config.services.strata.port}
  '');
}
