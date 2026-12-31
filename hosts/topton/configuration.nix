{
  config,
  pkgs,
  lib,
  ipv4Address,
  ...
}:

let
  domains = (import ../../nixos/domains.nix).domains;
  jellyfin_domain = domains.jellyfin_domain;
  immich_domain = domains.immich_domain;
  ha_domain = domains.ha_domain;
  kiwix_domain = domains.kiwix_domain;
  vaultwarden_domain = domains.vaultwarden_domain;
  vaultwarden_backup_recipient =
    builtins.head
      (import ../../secrets/agenix-rules.nix)."godaddy.age".publicKeys;
  access = import ../../nixos/access-control.nix;
in
{
  imports = [
    ./hardware.nix

    ../../nixos/acme.nix
    ../../nixos/logs.nix
    ../../nixos/nix.nix
    ../../nixos/nixos-diet.nix
    ../../nixos/security.nix
    ../../nixos/ssh.nix
    ../../nixos/users.nix
    ../../nixos/vaultwarden.nix
    ../../nixos/zfs.nix
    ../../nixos/zsh.nix
  ];

  age.secrets.gocryptfs = {
    file = ../../secrets/gocryptfs.age;
    owner = "root";
    group = "root";
    mode = "0400";
  };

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

      allowedTCPPorts = [
        443
      ];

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
    # Intel's original download is unavailable; this mirror has the same source NAR hash.
    intel-ocl = pkgs.intel-ocl.overrideAttrs (old: {
      src = pkgs.fetchzip {
        urls = [
          "https://github.com/gnull/intel-ocl/releases/download/5.0-63503/SRB5.0_linux64.zip"
        ];
        sha256 = "0qbp63l74s0i80ysh9ya8x7r79xkddbbz4378nms9i7a0kprg9p2";
        stripRoot = false;
      };
    });
  };

  powerManagement = {
    cpuFreqGovernor = "powersave";
    powertop.enable = true;
  };

  programs.htop.enable = true;

  security.acme.certs.${jellyfin_domain} = {
    domain = jellyfin_domain;
    extraDomainNames = [ immich_domain ];
    group = "nginx";
  };
  security.acme.certs.${ha_domain} = {
    domain = ha_domain;
    group = "nginx";
    extraLegoRunFlags = [ "--dns.propagation.wait=60s" ];
    extraLegoRenewFlags = [ "--dns.propagation.wait=60s" ];
  };
  security.acme.certs.${kiwix_domain} = {
    domain = kiwix_domain;
    group = "nginx";
    extraLegoRunFlags = [ "--dns.propagation.wait=60s" ];
    extraLegoRenewFlags = [ "--dns.propagation.wait=60s" ];
  };
  security.acme.certs.${vaultwarden_domain} = {
    domain = vaultwarden_domain;
    group = "nginx";
    extraLegoRunFlags = [ "--dns.propagation.wait=60s" ];
    extraLegoRenewFlags = [ "--dns.propagation.wait=60s" ];
  };

  services = {
    vaultwarden = {
      domain = vaultwarden_domain;
    };

    immich = {
      enable = true;
      host = "127.0.0.1";
      mediaLocation = "/mnt/immich";
      openFirewall = false;
    };

    jellyfin = {
      enable = true;
      openFirewall = false;
    };

    nginx = {
      enable = true;
      virtualHosts = {
        ${vaultwarden_domain} = {
          useACMEHost = vaultwarden_domain;
          onlySSL = true;
          locations."/" = {
            proxyPass = "http://127.0.0.1:8222";
            proxyWebsockets = true;
            recommendedProxySettings = true;
            extraConfig = ''
              ${access.nginxAcl access.web}
              client_max_body_size 50000M;
            '';
          };
        };
        ${jellyfin_domain} = {
          useACMEHost = jellyfin_domain;
          onlySSL = true;
          locations."/" = {
            proxyPass = "http://127.0.0.1:8096";
            proxyWebsockets = true;
            recommendedProxySettings = true;
            extraConfig = ''
              ${access.nginxAcl access.jellyfin}
              client_max_body_size 50000M;
            '';
          };
        };
        ${immich_domain} = {
          useACMEHost = jellyfin_domain;
          onlySSL = true;
          locations."/" = {
            proxyPass = "http://127.0.0.1:2283";
            proxyWebsockets = true;
            recommendedProxySettings = true;
            extraConfig = ''
              ${access.nginxAcl access.web}
              client_max_body_size 50000M;
              proxy_request_buffering off;
              proxy_read_timeout 600s;
              proxy_send_timeout 600s;
            '';
          };
        };
        ${ha_domain} = {
          useACMEHost = ha_domain;
          onlySSL = true;
          locations."/" = {
            proxyPass = "http://10.0.0.55:8123";
            proxyWebsockets = true;
            recommendedProxySettings = true;
          };
        };
        ${kiwix_domain} = {
          useACMEHost = kiwix_domain;
          onlySSL = true;
          locations."/" = {
            proxyPass = "http://10.0.0.61:8082";
            proxyWebsockets = true;
            recommendedProxySettings = true;
          };
        };
      };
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
      vaultwarden-backup = {
        description = "Encrypted compressed Vaultwarden backup to GCS";
        after = [
          "network-online.target"
          "etc-gcs.mount"
          "vaultwarden.service"
        ];
        wants = [ "network-online.target" ];
        requires = [ "etc-gcs.mount" ];

        serviceConfig = {
          Type = "oneshot";
          User = "root";
          TimeoutStartSec = "30min";
          Environment = [
            "HOME=/root"
            "VAULTWARDEN_BACKUP_RECIPIENT=${vaultwarden_backup_recipient}"
          ];
          ExecStart = "${pkgs.writeShellScript "vaultwarden-backup" (
            builtins.readFile ./vaultwarden-backup.sh
          )}";
        };

        path = with pkgs; [
          age
          coreutils
          google-cloud-sdk
          gnutar
          gzip
          systemd
        ];
      };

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
        after = [
          "tank-immich_enc.mount"
          "agenix-install-secrets.service"
          "agenix-chown.service"
        ];
        requires = [ "agenix-install-secrets.service" ];
        before = [
          "immich-server.service"
          "immich-machine-learning.service"
        ];

        description = "Mount immich volume";
        path = with pkgs; [ util-linux ];

        serviceConfig = {
          ExecStart = ''${lib.getBin pkgs.gocryptfs}/bin/gocryptfs -passfile ${config.age.secrets.gocryptfs.path} -allow_other "/tank/immich_enc" "/mnt/immich"'';

          Type = "forking";
        };

        requiredBy = [
          "immich-server.service"
          "immich-machine-learning.service"
        ];
      };

      jellyfin.environment.LIBVA_DRIVER_NAME = "iHD";
    };

    timers.vaultwarden-backup = {
      description = "Monthly encrypted Vaultwarden backup";
      timerConfig = {
        OnCalendar = "*-*-1 03:00:00";
        Persistent = true;
      };
      wantedBy = [ "timers.target" ];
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
