{
  config,
  pkgs,
  lib,
  ...
}:
let
  fuzzel_config = pkgs.fetchurl {
    url = "https://raw.githubusercontent.com/kuripa/oxocarbon-fuzzel/3b529479e8ba67d308af695e4015f5f25e654003/output/oxocarbon-dark.ini";
    sha256 = "sha256-P5osKUnDyVCSkiNkXQXaiXrMkqiBEqWo8Jr7DKVyrIs=";
  };

  colours = {
    dark = "#404041";
    accent = "#e6c17a";
    light = "#f6ede3";
  };

  wallpaper = builtins.fetchurl {
    url = "https://live.staticflickr.com/65535/55248904961_bf0319f2ea_5k.jpg";
    sha256 = "0h7jzzc8r61mgxbj7438a5zy8jdghhbnzb25ym5jhhjf076c1i63";
  };
in
{
  home = {
    file.".config/fuzzel/fuzzel.ini".source = fuzzel_config;
    file.".config/waybar/config".source = ./waybar/config.jsonc;

    packages = with pkgs; [
      oreo-cursors-plus
    ];

    sessionVariables.XCURSOR_PATH = "/etc/profiles/per-user/${config.home.username}/share/icons";
  };

  programs = {
    swaylock.enable = true;

    waybar = {
      enable = true;
      style = ./waybar/style.css;
    };
  };

  services.swayidle = {
    enable = true;

    events = {
      "after-resume" = "${pkgs.niri}/bin/niri msg action power-on-monitors";
      "before-sleep" = "${pkgs.swaylock}/bin/swaylock -fF -c 111111";
      "lock" = "${pkgs.swaylock}/bin/swaylock -fF -c 111111";
    };

    package = pkgs.swayidle;

    systemdTargets = [ "niri.service" ];

    timeouts = [
      {
        timeout = 120;
        command = "${pkgs.swaylock}/bin/swaylock -fF -c 111111";
      }
      {
        timeout = 600;
        command = "${pkgs.niri}/bin/niri msg action power-off-monitors";
      }
    ];
  };

  wayland.windowManager.niri = {
    enable = true;
    enableDefaultConfig = false;

    settings = {
      binds = {
        "Mod+Return" = {
          _props.repeat = false;
          spawn = [ "${pkgs.kitty}/bin/kitty" ];
        };
        "Mod+D" = {
          spawn = [ "${pkgs.fuzzel}/bin/fuzzel" ];
        };
        "Mod+Left" = {
          focus-column-left = { };
        };
        "Mod+Right" = {
          focus-column-right = { };
        };
        "Mod+Up" = {
          set-column-width = "+10%";
        };
        "Mod+Down" = {
          set-column-width = "-10%";
        };
        "Mod+Shift+Up" = {
          maximize-window-to-edges = { };
        };
        "Mod+Shift+Left" = {
          move-column-left = { };
        };
        "Mod+Shift+Right" = {
          move-column-right = { };
        };
      };

      cursor = {
        hide-after-inactive-ms = 5000;
        xcursor-theme = "oreo_spark_orange_cursors";
        xcursor-size = 48;
      };

      hotkey-overlay = {
        "skip-at-startup" = { };
      };

      input = {
        focus-follows-mouse = { };
      };

      layout = {
        background-color = colours.light;

        focus-ring = {
          active-color = colours.light;
          inactive-color = colours.dark;
          off = { };
          urgent-color = colours.accent;
          width = 5;
        };

        gaps = 5;
      };

      _children = [
        { spawn-at-startup = "${pkgs.awww}/bin/awww-daemon"; }
        {
          spawn-at-startup = [
            (lib.getExe pkgs.awww)
            "img"
            wallpaper
          ];
        }
        { spawn-at-startup = "${lib.getExe pkgs.waybar}"; }

        { prefer-no-csd = { }; }

        {
          window-rule._children = [
            {
              match._props = {
                app-id = "kitty";
              };
            }
            {
              background-effect = {
                xray = true;
                blur = true;
              };
            }
          ];
        }
        {
          window-rule._children = [
            {
              background-effect = {
                blur = true;
              };
            }
            { draw-border-with-background = false; }
          ];
        }
      ];
    };

    systemd.enable = true;
  };
}
