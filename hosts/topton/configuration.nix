{
  config,
  pkgs,
  lib,
  ipv4Address,
  ...
}:

{
  imports = [
    ./hardware.nix

    ../../nixos/logs.nix
    ../../nixos/nix.nix
    ../../nixos/nixos-diet.nix
    ../../nixos/security.nix
    ../../nixos/ssh.nix
    ../../nixos/users.nix
    ../../nixos/zfs.nix
    ../../nixos/zsh.nix
  ];

  boot = {
    kernelModules = [
      "coretemp"
      "cpuid"
      "spd5118"
    ];

    kernelParams = [
      "pcie_aspm=off"
      "pcie_port_pm=off"
    ];

    loader = {
      efi.canTouchEfiVariables = true;
      systemd-boot.enable = true;
    };
  };

  console.keyMap = "us";

  documentation.nixos.enable = false;

  environment = {
    etc = {
      "fuse.conf".text = ''
        user_allow_other
      '';

      "machine-id".source = "/nix/persist/etc/machine-id";
      "gocryptfs".source = "/nix/persist/etc/gocryptfs";

      "ssh/ssh_host_rsa_key".source = "/nix/persist/etc/ssh/ssh_host_rsa_key";
      "ssh/ssh_host_rsa_key.pub".source = "/nix/persist/etc/ssh/ssh_host_rsa_key.pub";
      "ssh/ssh_host_ed25519_key".source = "/nix/persist/etc/ssh/ssh_host_ed25519_key";
      "ssh/ssh_host_ed25519_key.pub".source = "/nix/persist/etc/ssh/ssh_host_ed25519_key.pub";

      "sysconfig/lm_sensors".text = ''
        HWMON_MODULES="coretemp"
      '';
    };
  };

  hardware.cpu.intel.updateMicrocode = true;
  hardware.enableAllFirmware = true;

  hardware.graphics = {
    enable = true;
    extraPackages = with pkgs; [
      intel-compute-runtime
      intel-media-driver
      intel-ocl
      vpl-gpu-rt
    ];
  };

  home-manager.useUserPackages = lib.mkForce false;

  i18n = {
    defaultLocale = "en_US.UTF-8";
  };

  networking = {
    firewall = {
      allowPing = true;

      allowedTCPPorts = [ 9002 ];

      allowedUDPPorts = [ ];

      enable = true;
    };

    hostName = "topton";
    hostId = "a1b204e6";

    interfaces."enp4s0" = {
      ipv4.addresses = [
        {
          address = ipv4Address;
          prefixLength = 16;
        }
      ];
    };
  };

  nixpkgs.config.packageOverrides = pkgs: {
    intel-vaapi-driver = pkgs.intel-vaapi-driver.override { enableHybridCodec = true; };
  };

  powerManagement = {
    cpuFreqGovernor = "powersave";
    powertop.enable = true;
  };

  programs.htop.enable = true;

  services = {
    immich = {
      enable = true;
      host = "0.0.0.0";
      mediaLocation = "/mnt/immich";
      openFirewall = true;
    };

    jellyfin = {
      enable = true;
      openFirewall = true;
    };

    logrotate.checkConfig = false;

    ntp = {
      enable = true;
      servers = [
        "0.ca.pool.ntp.org"
        "1.ca.pool.ntp.org"
        "2.ca.pool.ntp.org"
        "3.ca.pool.ntp.org"
      ];
    };

    openssh.enable = true;

    sanoid = {
      datasets."tank/immich_enc".useTemplate = [ "backup" ];
      enable = true;
    };

    smartd.enable = true;

    thermald.enable = true;
  };

  system.stateVersion = "24.11";

  users = {
    users = {
      jellyfin.uid = 996;
      immich.uid = 997;
    };

    groups = {
      jellyfin.gid = 996;
      immich.gid = 997;
    };
  };

  systemd = {
    services = {
      gcs-backup = {
        description = "GCS Backup - Sync EncFS images to Google Cloud Storage";
        wants = [ "network-online.target" ];
        after = [ "network-online.target" ];

        serviceConfig = {
          Type = "oneshot";
          User = "root";
          Environment = "HOME=/root";
          ExecStart = ''
            ${pkgs.google-cloud-sdk}/bin/gcloud auth activate-service-account \
              --key-file /etc/gcs/serviceaccount.json && \
            ${pkgs.google-cloud-sdk}/bin/gcloud storage rsync \
              /tank/immich_enc gs://nequi-nas-i/ --recursive --ignore-timestamps
          '';
        };
      };

      immich_enc = {
        after = [ "tank-immich_enc.mount" ];
        before = [
          "immich-server.service"
          "immich-machine-learning.service"
        ];

        description = "Mount immich volume";
        path = with pkgs; [ util-linux ];

        serviceConfig = {
          ExecStart = ''${lib.getBin pkgs.gocryptfs}/bin/gocryptfs -passfile /etc/gocryptfs -allow_other "/tank/immich_enc" "/mnt/immich"'';

          Type = "forking";
        };

        requiredBy = [
          "immich-server.service"
          "immich-machine-learning.service"
        ];
      };

      jellyfin.environment.LIBVA_DRIVER_NAME = "iHD";
    };

    timers.gcs-backup = {
      description = "Monthly GCS Backup Timer";

      timerConfig = {
        OnCalendar = "*-*-1 18:00:00";
        Persistent = true;
      };

      wantedBy = [ "timers.target" ];
    };

    tmpfiles.rules = [
      "d /mnt/immich 0700 immich immich"
      "d /etc/gcs 0700 root root"
    ];
  };

  time.timeZone = "America/Toronto";
}
