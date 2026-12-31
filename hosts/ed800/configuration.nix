{
  config,
  pkgs,
  lib,
  ipv4Address,
  ...
}:
let
  kodi = pkgs.kodi-wayland.withPackages (
    k: with k; [
      jellyfin
      netflix
      inputstream-adaptive
      inputstreamhelper
    ]
  );
in
{
  imports = [
    ./hardware.nix

    ../../nixos/logs.nix
    ../../nixos/kiwix.nix
    ../../nixos/networking.nix
    ../../nixos/nix.nix
    ../../nixos/nixos-diet.nix
    ../../nixos/security.nix
    ../../nixos/ssh.nix
    ../../nixos/time.nix
    ../../nixos/users.nix
    ../../nixos/zsh.nix
  ];

  environment = {
    # Fix with evtest /dev/input/eventN
    etc."udev/hwdb.d/90-firetvd-remote.hwdb".text = ''
      evdev:input:b0005v0171p*
       KEYBOARD_KEY_c0223=escape
       KEYBOARD_KEY_c0224=f1
    '';

    etc."xdg/kscreenlockerrc".text = ''
      [Daemon]
      Autolock=false
      LockOnResume=false
      RequirePassword=false
      Timeout=0
    '';

    etc."xdg/powerdevilrc".text = ''
      [AC][Display]
      LockBeforeTurnOffDisplay=false

      [Battery][Display]
      LockBeforeTurnOffDisplay=false

      [LowBattery][Display]
      LockBeforeTurnOffDisplay=false
    '';

    systemPackages = with pkgs; [
      kdePackages.plasma-bigscreen
      kdePackages.kdeconnect-kde
      kodi
    ];
  };

  networking = {
    hostName = "ed800";
    firewall.extraCommands = ''
      iptables -w -A nixos-fw -p tcp -s 10.102.0.37 -d 10.0.0.61 --dport 8082 -j nixos-fw-accept
    '';

    interfaces.eno0.useDHCP = true;
    interfaces.wlp0s20f0u4i2.useDHCP = true;

    networkmanager = {
      enable = true;
      wifi.backend = "iwd";
    };

    usePredictableInterfaceNames = true;

    wireless.iwd.enable = true;
  };

  nixpkgs = {
    config.allowUnfreePredicate =
      pkg:
      builtins.elem (lib.getName pkg) [
        "widevine-cdm"
        "google-chrome"
      ];

    overlays = [
      (final: prev: {
        kdePackages = prev.kdePackages // {
          plasma-bigscreen = prev.kdePackages.plasma-bigscreen.overrideAttrs (old: {
            buildInputs = (old.buildInputs or [ ]) ++ [ prev.kdePackages.plasma-nm ];
            preFixup = (old.preFixup or "") + ''
              wrapQtApp $out/bin/plasma-bigscreen-wayland \
                --prefix QML2_IMPORT_PATH : "${prev.kdePackages.plasma-nm}/lib/qt-6/qml"
            '';
          });
        };
      })
    ];
  };

  programs.kdeconnect.enable = true;

  security = {
    rtkit.enable = true;
    pam.services.kde.allowNullPassword = true;
  };

  services = {
    desktopManager.plasma6.enable = true;

    displayManager = {
      autoLogin.enable = true;
      autoLogin.user = "tv";

      sddm = {
        enable = true;
        wayland.enable = true;
      };

      sessionPackages = [ pkgs.kdePackages.plasma-bigscreen ];
      defaultSession = "plasma-bigscreen-wayland";
    };

    flatpak.enable = true;

    openssh.enable = true;

    pipewire = {
      enable = true;
      alsa.enable = true;
      pulse.enable = true;
    };
  };

  system = {
    autoUpgrade.allowReboot = lib.mkForce false;
    stateVersion = lib.mkForce "26.11";
  };

  systemd.tmpfiles.rules = [
    "d /home/tv/.kodi/cdm 0755 tv users -"
    "L+ /home/tv/.kodi/cdm/libwidevinecdm.so - - - - ${pkgs.widevine-cdm}/share/google/chrome/WidevineCdm/_platform_specific/linux_x64/libwidevinecdm.so"
    "L+ /home/tv/.kodi/cdm/manifest.json - - - - ${pkgs.widevine-cdm}/share/google/chrome/WidevineCdm/manifest.json"
  ];

  users.users.tv = {
    isNormalUser = true;
    extraGroups = [
      "input"
      "uinput"
    ];
  };

  virtualisation.waydroid = {
    enable = true;
    package = pkgs.waydroid-nftables;
  };

  xdg.portal.configPackages = [ pkgs.kdePackages.plasma-bigscreen ];
}
