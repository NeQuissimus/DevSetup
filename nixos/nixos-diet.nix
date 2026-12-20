{ lib, ... }:
{
  boot = {
    loader = {
      grub.configurationLimit = 10;
      systemd-boot.configurationLimit = 10;
    };

    tmp.cleanOnBoot = lib.mkDefault true;
  };

  environment = {
    ldso32 = null;
  };

  systemd.sleep.settings.Sleep = {
    AllowHibernation = "no";
    AllowSuspend = "no";
  };
}
