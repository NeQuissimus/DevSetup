{ lib, ... }:
{
  networking = {
    firewall.logRefusedConnections = lib.mkDefault false;
    useNetworkd = lib.mkDefault true;
  };

  services.resolved.settings.Resolve.LLMNR = lib.mkDefault "false";

  systemd = {
    enableEmergencyMode = false;
    network.wait-online.enable = false;

    services = {
      NetworkManager-wait-online.enable = false;
      systemd-networkd.stopIfChanged = false;
      systemd-resolved.stopIfChanged = false;
    };

    settings.Manager = {
      KExecWatchdogSec = lib.mkDefault "1m";
      RebootWatchdogSec = lib.mkDefault "30s";
      RuntimeWatchdogSec = lib.mkDefault "15s";
    };

    sleep.settings.Sleep = {
      AllowHibernation = "no";
      AllowSuspend = "no";
    };
  };
}
