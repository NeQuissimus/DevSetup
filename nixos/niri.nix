{ config, pkgs, ... }:
{
  environment.etc."nvidia/nvidia-application-profiles-rc.d/50-limit-free-buffer-pool-in-wayland-compositors.json".text =
    builtins.toJSON {
      rules = [
        {
          pattern = {
            feature = "procname";
            matches = "niri";
          };
          profile = "Limit Free Buffer Pool On Wayland Compositors";
        }
      ];
      profiles = [
        {
          name = "Limit Free Buffer Pool On Wayland Compositors";
          settings = [
            {
              key = "GLVidHeapReuseRatio";
              value = 0;
            }
          ];
        }
      ];
    };

  environment.systemPackages = with pkgs; [
    xwayland-satellite # xwayland support
  ];

  environment.sessionVariables.NIXOS_OZONE_WL = "1";

  programs.niri.enable = true;

  services = {
    displayManager.sddm.enable = false;

    greetd = {
      enable = true;
      settings = {
        default_session = {
          command = "${pkgs.tuigreet}/bin/tuigreet --time --background matrix --cmd ${pkgs.niri}/bin/niri-session --user-menu-max-uid=29999 --user-menu";
          user = "nequi";
        };
      };
    };
  };

  services.gnome.gcr-ssh-agent.enable = false;

  systemd.user.services.niri.enableDefaultPath = false;
}
