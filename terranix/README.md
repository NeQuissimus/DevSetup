# Editing the encrypted UDM inventory

`secrets/udm-inventory.nix.age` is age-encrypted with both `recovery_pq` and the armour PQ recipient. Run the following from the repository root.

## Decrypt and edit

```sh
umask 077
work=$(mktemp -d)

# Decrypt without printing the inventory.
nix shell github:NixOS/nixpkgs/nixos-unstable#age -c age --decrypt \
  -i /home/nequi/tmp/armour-pq.age.identity \
  -o "$work/udm-inventory.nix" \
  secrets/udm-inventory.nix.age

# Edit the Nix file.
"${EDITOR:-vi}" "$work/udm-inventory.nix"

# Validate Nix syntax without printing the contents.
nix eval --impure --json \
  --expr "import \"$work/udm-inventory.nix\"" >/dev/null
```

Replace `/home/nequi/tmp/armour-pq.age.identity` with your age identity if it is stored elsewhere. Do not print the identity or the decrypted inventory.

## Re-encrypt

Use exactly the recipients currently configured in `secrets/agenix-rules.nix`:

```sh
nix eval --impure --json \
  --expr '(import ./secrets/agenix-rules.nix)."udm-inventory.nix.age".publicKeys' |
  jq -r '.[]' > "$work/recipients"

nix shell github:NixOS/nixpkgs/nixos-unstable#age -c age \
  -R "$work/recipients" \
  -o secrets/udm-inventory.nix.age \
  "$work/udm-inventory.nix"

chmod 600 secrets/udm-inventory.nix.age
rm -rf "$work"
```

## Isolation name metadata

The encrypted inventory may contain `clientNames`, `iotNames`, and `vpnClientNames`. Isolation-enabled evaluation requires non-empty Client/IoT lists and exactly two VPN client names. Keep these lists in the encrypted inventory; do not copy them into plaintext module code or test fixtures.

## Regenerate desired state

Inventory changes also require regenerating and re-encrypting `secrets/udm-desired.nix.age`. Otherwise its generated client records, network IDs, and WiFi filters will reflect the old inventory.

Never commit the decrypted inventory or leave it in logs or the Nix store.
