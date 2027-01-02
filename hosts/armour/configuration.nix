{
  inputs,
  config,
  pkgs,
  lib,
  ipv4Address,
  ...
}:
let
  bambu = pkgs.bambu-studio.override {
    withNvidiaGLWorkaround = true;
  };

  awakenedpoetrade = pkgs.awakened-poe-trade.overrideAttrs (oldAttrs: {
    postFixup = ''
      makeWrapper ${lib.getExe pkgs.electron} $out/bin/awakened-poe-trade \
        --add-flags "$out/share/awakened-poe-trade/resources/app.asar --no-sandbox --disable-gpu --force-device-scale-factor=1 --ozone-platform=x11 --no-overlay" \
        --prefix LD_LIBRARY_PATH : "${
          lib.makeLibraryPath [
            pkgs.libxtst
            pkgs.libxt
          ]
        }" \
    '';
  });
in
{
  imports = [
    ./hardware.nix

    ../../nixos/brave.nix
    (import ../../nixos/kernel.nix {
      inherit pkgs lib config;
      modlistFile = ./modlist.txt;
      baseKernelPackages = pkgs.cachyosKernels.linuxPackages-cachyos-latest;
    })
    #    ../../nixos/llama-swap.nix
    ../../nixos/logs.nix
    ../../nixos/networking.nix
    ../../nixos/niri.nix
    ../../nixos/nix.nix
    ../../nixos/nixos-diet.nix
    ../../nixos/security.nix
    ../../nixos/ssh.nix
    ../../nixos/steam.nix
    ../../nixos/time.nix
    ../../nixos/users.nix
    ../../nixos/udm-se.nix
    ../../nixos/zsh.nix
  ];

  boot = {
    kernelModules = [
      "nvidia"
      "nvidia_modeset"
      "nvidia_drm"
      "nvidia_uvm"
    ];

    kernelParams = [
      "loglevel=3"
      "quiet"
      "splash"
    ];

    loader = {
      efi.canTouchEfiVariables = true;
      systemd-boot.enable = true;
    };
  };

  environment.systemPackages =
    (with pkgs; [
      git
      kdePackages.dolphin
      kdePackages.qtsvg
      nvtop
      omp
      prismlauncher
      tor-browser
      vlc
    ])
    ++ [
      #      awakenedpoetrade
      bambu
      inputs.self.packages.x86_64-linux.udm-se-terranix
    ];

  hardware = {
    bluetooth.enable = true;

    graphics = {
      enable = true;
      enable32Bit = true;
      extraPackages = with pkgs; [
        mesa
      ];
    };

    nvidia = {
      modesetting.enable = true;
      open = false;
      package = config.boot.kernelPackages.nvidiaPackages.production;
    };
  };

  networking = {
    firewall.allowedTCPPorts = [
      12345
    ];

    hostName = "armour";
    useDHCP = true;
    usePredictableInterfaceNames = true;
  };

  systemd.network.wait-online.enable = lib.mkForce true;

  nixpkgs.overlays = [
    inputs.nix-cachyos-kernel.overlays.default
  ];

  security.lockKernelModules = false;

  services.udm-se-reconcile.enable = true;
  services.xserver.videoDrivers = [ "nvidia" ];

  system = {
    autoUpgrade.allowReboot = lib.mkForce false;
    stateVersion = lib.mkForce "26.11";
  };
}
