{
  config,
  lib,
  pkgs,
  inputs,
  ...
}:

let
  cfg = config.services.udm-se-reconcile;
  terranix = "${inputs.self.packages.x86_64-linux.udm-se-terranix}/bin/udm-se-terranix";
  commonArgs = lib.concatStringsSep " " [
    "--url ${lib.escapeShellArg cfg.url}"
    "--api-key-file ${lib.escapeShellArg config.age.secrets.udmApiKey.path}"
    "--inventory-file ${lib.escapeShellArg config.age.secrets.udmInventory.path}"
    "--desired-file ${lib.escapeShellArg config.age.secrets.udmDesired.path}"
    "--state-key-file ${lib.escapeShellArg config.age.secrets.udmStateKey.path}"
  ];
in
{
  options.services.udm-se-reconcile = {
    enable = lib.mkOption {
      type = lib.types.bool;
      default = false;
      description = "Enable daily UDM SE reconciliation on this host.";
    };
    url = lib.mkOption {
      type = lib.types.str;
      default = "https://10.0.0.2";
      description = "HTTPS URL of the UniFi console.";
    };
    apiKeyFile = lib.mkOption {
      type = lib.types.path;
      default = ../secrets/udm-api-key.age;
    };
    inventoryFile = lib.mkOption {
      type = lib.types.path;
      default = ../secrets/udm-inventory.nix.age;
    };
    desiredFile = lib.mkOption {
      type = lib.types.path;
      default = ../secrets/udm-desired.nix.age;
    };
    stateKeyFile = lib.mkOption {
      type = lib.types.path;
      default = ../secrets/udm-state-key.age;
    };
  };

  config = lib.mkIf cfg.enable {
    age.secrets = {
      udmApiKey = {
        file = cfg.apiKeyFile;
        owner = "root";
        group = "root";
        mode = "0400";
      };
      udmInventory = {
        file = cfg.inventoryFile;
        owner = "root";
        group = "root";
        mode = "0400";
      };
      udmDesired = {
        file = cfg.desiredFile;
        owner = "root";
        group = "root";
        mode = "0400";
      };
      udmStateKey = {
        file = cfg.stateKeyFile;
        owner = "root";
        group = "root";
        mode = "0400";
      };
    };
    age.identityPaths = [
      "/var/lib/agenix/recovery-pq.identity"
      "/var/lib/agenix/armour.identity"
    ];

    systemd.services.udm-se-reconcile = {
      description = "Plan and, only for an empty plan, apply UDM SE desired state";
      after = [
        "network-online.target"
        "agenix-install-secrets.service"
        "agenix-chown.service"
      ];
      requires = [ "agenix-install-secrets.service" ];
      wants = [ "network-online.target" ];
      serviceConfig = {
        Type = "oneshot";
        User = "root";
        Group = "root";
        # A non-empty plan exits 2 and prevents ExecStart from running.
        ExecStartPre = "${terranix} plan ${commonArgs}";
        ExecStart = "${terranix} apply ${commonArgs} --approve";
      };
    };

    systemd.timers.udm-se-reconcile = {
      wantedBy = [ "timers.target" ];
      timerConfig = {
        OnCalendar = "daily";
        Persistent = true;
      };
    };
  };
}
