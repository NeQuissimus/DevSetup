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

  waybar_css = pkgs.fetchurl {
    url = "https://gist.githubusercontent.com/NeQuissimus/38d0f478a6316965dec987dc791fa359/raw/97385422d47303d1a58b95ee087c3c00689d675c/style.css";
    sha256 = "sha256-aDcs460yXHIgRuFfrrLcgLKKPoROwQmvbP9lbMKxinU=";
  };

  waybar_config = pkgs.fetchurl {
    url = "https://gist.githubusercontent.com/NeQuissimus/38d0f478a6316965dec987dc791fa359/raw/97385422d47303d1a58b95ee087c3c00689d675c/config.jsonc";
    sha256 = "sha256-87DtYsJSB77gxcfy9DW6W5dq+FIEkNIrdkT0yhBvyGA=";
  };

  waybar_config_patched =
    pkgs.runCommand "waybar-config-patched.jsonc"
      {
        nativeBuildInputs = [ pkgs.perl ];
        src = waybar_config;
      }
      ''
      cp $src config.jsonc
      chmod +w config.jsonc   # store paths are read-only, so work on a copy
      perl -CSD -i -pe 's/\x{E732}/\x{F313}/g' config.jsonc
      perl -CSD -i -pe 's{"on-click"\s*:\s*"swaylock -c 000000"}{"on-click": "${pkgs.swayidle}/bin/swayidle -w timeout 0 \x27${pkgs.swaylock}/bin/swaylock -f -c 000000\x27 timeout 30 \x27${pkgs.niri}/bin/niri msg action power-off-monitors\x27 resume \x27${pkgs.niri}/bin/niri msg action power-on-monitors\x27"}g' config.jsonc

      # Verification: fail the build unless patched properly.
      perl -CSD -0777 -ne 'exit((/\x{F313}/g) ? 0 : 1)' config.jsonc
      perl -CSD -0777 -ne 'exit((/\x{E732}/g) ? 1 : 0)' config.jsonc

      cp config.jsonc $out
      '';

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
    file.".config/waybar/config".source = waybar_config_patched;

    packages = with pkgs; [
      oreo-cursors-plus
    ];

    sessionVariables.XCURSOR_PATH = "/etc/profiles/per-user/${config.home.username}/share/icons";
  };

  programs.swaylock.enable = true;
  programs.waybar = {
    enable = true;
    style = waybar_css;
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
        "Mod+Shift+L" = {
  spawn-sh = "${pkgs.swayidle}/bin/swayidle -w timeout 1 '${pkgs.swaylock}/bin/swaylock -f -c 000000' timeout 31 '${pkgs.niri}/bin/niri msg action power-off-monitors' resume '${pkgs.niri}/bin/niri msg action power-on-monitors'";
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
