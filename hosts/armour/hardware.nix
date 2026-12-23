{
  config,
  lib,
  pkgs,
  modulesPath,
  ...
}:

{
  boot = {
    extraModulePackages = [ ];

    initrd = {
      availableKernelModules = [
        "nvme"
        "xhci_pci"
        "ahci"
        "usb_storage"
        "usbhid"
        "sd_mod"
      ];
      
      kernelModules = [ ];
    };

    kernelModules = [ "kvm-amd" ];
  };

  fileSystems = {
    "/" = {
      device = "/dev/disk/by-uuid/2cd94a6f-1a78-48bf-96b6-8fede5944929";
      fsType = "btrfs";
      options = [
        "subvol=root"
        "compress=zstd"
      ];
    };

    "/boot" = {
      device = "/dev/disk/by-uuid/5BA1-C20D";
      fsType = "vfat";
      options = [
        "umask=0077"
      ];
    };
  
    "/home" = {
      device = "/dev/disk/by-uuid/2cd94a6f-1a78-48bf-96b6-8fede5944929";
      fsType = "btrfs";
      options = [
        "subvol=home"
        "compress=zstd"
      ];
    };
  
    "/nix" = {
      device = "/dev/disk/by-uuid/2cd94a6f-1a78-48bf-96b6-8fede5944929";
      fsType = "btrfs";
      options = [
        "subvol=nix"
        "compress=zstd"
        "noatime"
      ];
    };
  };

  hardware = {
    cpu.amd.updateMicrocode = lib.mkDefault config.hardware.enableRedistributableFirmware;
    enableRedistributableFirmware = lib.mkDefault true;
    logitech.wireless.enable = true; 
  };

  nixpkgs.hostPlatform = lib.mkDefault "x86_64-linux";

  programs.solaar.enable = true;

  swapDevices = [
    {
      device = "/dev/disk/by-uuid/153c5738-e6a9-4564-8536-7c51d6bbf267";
      options = [ "noatime" ];
    }
  ];
}
