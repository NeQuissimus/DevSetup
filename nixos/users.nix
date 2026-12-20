{
  config,
  lib,
  pkgs,
  secrets,
  ...
}:

{
  services.userborn.enable = true;

  systemd = {
    user.services.emacs.unitConfig.ConditionGroup = "users";
  };

  users = {
    mutableUsers = false;

    groups = {
      docker = { };
    };

    users = {
      nequi = {
        extraGroups =
          [ ]
          ++ lib.optionals config.virtualisation.docker.enable [ "docker" ]
          ++ lib.optionals config.security.sudo.enable [ "wheel" ];
        isNormalUser = true;
        createHome = true;
        hashedPassword = "$y$j9T$QvWdq2CbXm3.tgecPS.q70$f5iFnjAhEKcvaJ3wkFSN2uVFY5Cmg4nf5qwQMXz47DA";
        name = "nequi";
        shell = pkgs.zsh;
        uid = 1000;
        openssh.authorizedKeys.keyFiles = [
          (builtins.fetchurl {
            url = "https://github.com/NeQuissimus.keys";
            sha256 = "sha256:09vdxnvdm63r92lhs2r95xxdwxh0g94divw6cygxbgvfpybz89k3";
          })
        ];
      };
    };
  };
}
