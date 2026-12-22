{
  config,
  lib,
  pkgs,
  ...
}:

let
  base = ../.;
in
{
  # The Raspberry Pi uses u-boot and its nixpkgs lacks bootCounting.
  boot.loader.systemd-boot = lib.optionalAttrs (config.networking.hostName != "rpi4b") {
    bootCounting.enable = config.boot.loader.systemd-boot.enable;
  };

  nix = {
    channel.enable = false;
    daemonCPUSchedPolicy = lib.mkDefault "batch";
    daemonIOSchedClass = lib.mkDefault "idle";
    daemonIOSchedPriority = lib.mkDefault 7;

    extraOptions = ''
      binary-caches-parallel-connections = 20
      connect-timeout = 10
      experimental-features = nix-command flakes
    '';

    gc = {
      automatic = true;
      dates = "20:00";
      options = "--delete-older-than 14d";
    };

    nrBuildUsers = 4;

    optimise = {
      automatic = true;
      dates = [ "20:30" ];
    };

    settings = {
      accept-flake-config = true;
      allowed-users = [
        "nequi"
        "root"
        "@wheel"
      ];
      #      auto-allocate-uids = true;
      auto-optimise-store = true;
      builders-use-substitutes = true;
      connect-timeout = 5;
      cores = 4;

      experimental-features = [
        "auto-allocate-uids"
        "blake3-hashes"
        "cgroups"
        "flakes"
        "nix-command"
      ];

      fallback = true;
      keep-derivations = false;
      keep-outputs = false;
      max-free = lib.mkDefault (20000 * 1024 * 1024);
      max-jobs = 1;
      min-free = lib.mkDefault (10000 * 1024 * 1024);
      require-sigs = true;
      sandbox = true;
      substituters = [ "https://cache.nixos.org" ];

      trusted-public-keys = [
        "cache.nixos.org-1:6NCHdD59X431o0gWypbMrAURkbJ16ZPMQFGspcDShjY="
        "nix-community.cachix.org-1:mB9FSh9qf2dCimDSUo8Zy7bkq5CX+/rkCWyvRCYg3Fs="
        "numtide.cachix.org-1:2ps1kLBUWjxIneOy1Ik6cQjb41X0iXVXeHigGmycPPE="
      ];

      trusted-substituters = [
        "https://nix-community.cachix.org"
        "https://numtide.cachix.org"
        "https://cache.nixos.org/"
      ];

      trusted-users = [
        "root"
        "@wheel"
      ];
    };
  };

  nixpkgs = {
    hostPlatform = lib.mkDefault "x86_64-linux";
    config.allowUnfree = true;
  };

  system.stateVersion = lib.mkDefault "26.11";

  systemd = {
    oomd.enable = false;

    services = {
      nix-gc.serviceConfig = {
        CPUSchedulingPolicy = "batch";
        IOSchedulingClass = "idle";
        IOSchedulingPriority = 7;
      };

      nix-store-verify = {
        description = "Verify and repair the Nix store";
        wants = [ "network-online.target" ];
        after = [ "network-online.target" ];
        path = [
          config.nix.package
          pkgs.coreutils
        ];

        serviceConfig = {
          Type = "oneshot";
          Nice = 19;
          IOSchedulingClass = "idle";
          ExecStart = "${config.nix.package}/bin/nix-store --verify --check-contents --repair";
        };
      };
    };

    timers.nix-store-verify = {
      wantedBy = [ "timers.target" ];
      timerConfig = {
        OnCalendar = "Mon 03:30";
        Persistent = true;
        RandomizedDelaySec = "1h";
      };
    };
  };
}
