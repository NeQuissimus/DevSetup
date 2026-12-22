# NixOS configuration

This repository is a Nix flake exposing NixOS configurations for each host.

## Machines

- `armour`     = Ryzen 7 5700X, RTX 4060, 48 GB RAM
- `ed800`      = HP EliteDesk 800 G4 Mini
- `opi5plus`   = Orange Pi 5 Plus
- `rpi4b`      = Raspberry Pi 4B
- `topton`     = Topton N8 N100

## Usage

```sh
sudo nixos-rebuild switch --flake .#<host>
```
