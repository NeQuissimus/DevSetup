{
  description = "NeQuissimus NixOS configurations";

  nixConfig = {
    trusted-substituters = [
      "https://cache.nixos.org/"
      "https://cache.nixos-cuda.org"
      "https://install.determinate.systems"
      "https://nixos-raspberrypi.cachix.org"
    ];

    trusted-public-keys = [
      "cache.flakehub.com-3:hJuILl5sVK4iKm86JzgdXW12Y2Hwd5G07qKtHTOcDCM="
      "cache.nixos.org-1:6NCHdD59X431o0gWypbMrAURkbJ16ZPMQFGspcDShjY="
      "cache.nixos-cuda.org:74DUi4Ye579gUqzH4ziL9IyiJBlDpMRn9MBN8oNan9M="
      "nixos-raspberrypi.cachix.org-1:4iMO9LXa8BqhU+Rpg6LQKiGa2lsNh/j2oiYLNOQ5sPI="
    ];
  };

  inputs = {
    agenix = {
      url = "github:ryantm/agenix";
      inputs.nixpkgs.follows = "nixpkgs-unstable";
    };
    determinate = {
      inputs.nixpkgs.follows = "nixpkgs-unstable";
      url = "https://flakehub.com/f/DeterminateSystems/determinate/*";
    };
    terranix = {
      url = "github:terranix/terranix/2.9.0";
      inputs.nixpkgs.follows = "nixpkgs-unstable";
    };
    home-manager = {
      inputs.nixpkgs.follows = "nixpkgs-unstable";
      url = "github:nix-community/home-manager";
    };
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-26.05";
    nixpkgs-unstable.url = "github:NixOS/nixpkgs/nixos-unstable";
    #nixpkgs-unstable.url = "github:NixOS/nixpkgs?ref=pull/548762/merge";
    nixos-raspberrypi.url = "github:nvmd/nixos-raspberrypi/main";
    nix-cachyos-kernel = {
      inputs.nixpkgs.follows = "nixpkgs-unstable";
      url = "github:xddxdd/nix-cachyos-kernel/release";
    };
    nixos-rk3588.url = "github:gnull/nixos-rk3588";
    #omp.url = "github:can1357/oh-my-pi";
  };

  outputs =
    inputs@{
      self,
      agenix,
      determinate,
      terranix,
      home-manager,
      nixpkgs,
      nixpkgs-unstable,
      nixos-raspberrypi,
      nix-cachyos-kernel,
      nixos-rk3588,
      ...
    }:
    let
      mkNixosSystem =
        host: ipv4Address:
        nixpkgs-unstable.lib.nixosSystem {
          system = "x86_64-linux";
          modules = [
            "${nixpkgs}/nixos/modules/profiles/minimal.nix"
            ./hosts/${host}/configuration.nix
            determinate.nixosModules.default
            agenix.nixosModules.default
            #inputs.omp.nixosModules.default
            home-manager.nixosModules.home-manager
            (
              { config, ... }:
              {
                home-manager.useGlobalPkgs = true;
                home-manager.useUserPackages = true;
                home-manager.users.nequi = ./home/_nequi.nix;
              }
            )
          ];
          specialArgs = { inherit ipv4Address inputs; };
        };
    in
    {
      packages.x86_64-linux.udm-se-terranix =
        nixpkgs-unstable.legacyPackages.x86_64-linux.callPackage ./pkgs/udm-se-terranix
          { inherit terranix; };
      packages.x86_64-linux.udm-se-bootstrap =
        nixpkgs-unstable.legacyPackages.x86_64-linux.callPackage ./pkgs/udm-se-bootstrap
          { };

      nixosConfigurations = {
        armour = mkNixosSystem "armour" "10.0.10.2";
        ed800 = mkNixosSystem "ed800" "10.0.0.61";
        topton = mkNixosSystem "topton" "10.102.0.37";

        rpi4b = nixos-raspberrypi.lib.nixosSystem {
          system = "aarch64-linux";
          specialArgs = {
            ipv4Address = "10.0.0.53";
            inherit inputs;
          };
          modules = [
            (
              { nixos-raspberrypi, ... }:
              {
                imports = with nixos-raspberrypi.nixosModules; [
                  raspberry-pi-4.base
                  trusted-nix-caches
                ];
              }
            )
            agenix.nixosModules.default
            ./hosts/rpi4b/configuration.nix
          ];
        };

        opi5plus =
          nixpkgs-unstable.lib.nixosSystem {
            system = "aarch64-linux";
            specialArgs = {
              ipv4Address = "10.0.0.54";
              rk3588 = {
                nixpkgs = nixpkgs-unstable;
                pkgsKernel = import nixpkgs-unstable { system = "aarch64-linux"; };
              };
            };
            modules = [
              nixos-rk3588.nixosModules.boards.orangepi5plus.core
              nixos-rk3588.nixosModules.boards.orangepi5plus.sd-image

              agenix.nixosModules.default
              ./hosts/opi5plus/configuration.nix
            ];
          }
          // {
            packages = {
              sdImage = self.nixosConfigurations.opi5plus.config.system.build.sdImage;
            };
          };
      };
    };
}
