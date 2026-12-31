from __future__ import annotations

import importlib.util
import json
from pathlib import Path
import subprocess
import tempfile
import unittest


ROOT = Path(__file__).resolve().parents[3]
SPEC = importlib.util.spec_from_file_location("udm_se_bootstrap", ROOT / "pkgs/udm-se-bootstrap/main.py")
bootstrap = importlib.util.module_from_spec(SPEC)
SPEC.loader.exec_module(bootstrap)


class BootstrapTests(unittest.TestCase):
    def test_inventory_row_generates_client_with_fixed_ip_and_dns(self):
        inventory = {
            "version": 1,
            "hosts": [
                {
                    "mac": "02:00:00:00:00:01",
                    "ip": "192.0.2.61",
                    "name": "Client One",
                    "hostname": "client-one.invalid",
                    "wifi": "Fixture-WiFi",
                }
            ],
        }
        desired = {
            "resource": {},
            "import": [],
            "locals": {"udm_se_network_ids": {"02:00:00:00:00:01": "net1"}},
        }
        with tempfile.TemporaryDirectory() as directory:
            desired_path = Path(directory) / "desired.nix"
            inventory_path = Path(directory) / "inventory.nix"
            desired_path.write_text(bootstrap.desired_module_text(desired))
            inventory_path.write_text(
                "{ version = 1; hosts = ["
                "{ mac = \"02:00:00:00:00:01\"; ip = \"192.0.2.61\"; "
                "name = \"Client One\"; hostname = \"client-one.invalid\"; wifi = \"Fixture-WiFi\"; }"
                "]; }"
            )
            expression = f"""
let t = builtins.getFlake "github:terranix/terranix/2.9.0";
in t.lib.evalTerranixConfiguration {{
  system = "x86_64-linux";
  modules = [ {ROOT / 'terranix/udm-se.nix'} ];
  extraArgs = {{
    desired = {json.dumps(str(desired_path))};
    inventory = import {json.dumps(str(inventory_path))};
    statePath = {json.dumps(str(Path(directory) / 'state'))};
  }};
}}
"""
            result = subprocess.run(
                ["nix", "eval", "--impure", "--json", "--expr", expression],
                capture_output=True,
                text=True,
                check=False,
            )
            self.assertEqual(result.returncode, 0, result.stderr)
            config = json.loads(result.stdout)["config"]
        client = config["resource"]["unifi_client"]["inventory_020000000001"]
        self.assertEqual(client["name"], "Client One")
        self.assertEqual(client["fixed_ip"], "192.0.2.61")
        self.assertEqual(client["fixed_ip_network_id"], "net1")
        self.assertEqual(client["local_dns_record"], "client-one.invalid")
        self.assertNotIn("hostname", client)

    def test_wifi_row_enables_allowlist_and_null_wifi_is_untouched(self):
        desired = {
            "resource": {
                "unifi_wlan": {
                    "wlan_default_one": {
                        "name": "Fixture-WiFi",
                        "security": "wpapsk",
                        "user_group_id": "group",
                        "mac_filter": {
                            "enabled": False,
                            "policy": "deny",
                            "list": ["02:00:00:00:00:03"],
                        },
                    },
                    "wlan_default_two": {
                        "name": "Other",
                        "security": "open",
                        "user_group_id": "group",
                        "mac_filter": {"enabled": False, "policy": "deny", "list": []},
                    },
                }
            },
            "import": [],
            "locals": {
                "udm_se_network_ids": {
                    "02:00:00:00:00:01": "net1",
                    "02:00:00:00:00:02": "net2",
                }
            },
        }
        with tempfile.TemporaryDirectory() as directory:
            desired_path = Path(directory) / "desired.nix"
            inventory_path = Path(directory) / "inventory.nix"
            desired_path.write_text(bootstrap.desired_module_text(desired))
            inventory_path.write_text(
                "{ version = 1; hosts = ["
                "{ mac = \"02:00:00:00:00:01\"; ip = \"192.0.2.61\"; name = \"One\"; hostname = \"one\"; wifi = \"Fixture-WiFi\"; } "
                "{ mac = \"02:00:00:00:00:02\"; ip = \"192.0.2.62\"; name = \"Two\"; hostname = \"two\"; wifi = null; }"
                "]; }"
            )
            expression = f"""
let t = builtins.getFlake "github:terranix/terranix/2.9.0";
in t.lib.evalTerranixConfiguration {{
  system = "x86_64-linux";
  modules = [ {ROOT / 'terranix/udm-se.nix'} ];
  extraArgs = {{
    desired = {json.dumps(str(desired_path))};
    inventory = import {json.dumps(str(inventory_path))};
    statePath = {json.dumps(str(Path(directory) / 'state'))};
  }};
}}
"""
            result = subprocess.run(
                ["nix", "eval", "--impure", "--json", "--expr", expression],
                capture_output=True,
                text=True,
                check=False,
            )
            self.assertEqual(result.returncode, 0, result.stderr)
            config = json.loads(result.stdout)["config"]
        wlans = config["resource"]["unifi_wlan"]
        self.assertEqual(
            wlans["wlan_default_one"]["mac_filter"],
            {
                "enabled": True,
                "policy": "allow",
                "list": ["02:00:00:00:00:03", "02:00:00:00:00:01"],
            },
        )
        self.assertEqual(
            wlans["wlan_default_two"]["mac_filter"],
            {"enabled": False, "policy": "deny", "list": []},
        )

    def test_unmapped_wireless_is_reported_without_mutation(self):
        exported = {
            "sites": [
                {
                    "site": {"id": "site", "internalReference": "default"},
                    "legacy": {
                        "rest/user": [
                            {"mac": "02:00:00:00:00:03", "is_wired": False},
                            {"mac": "02:00:00:00:00:01", "is_wired": False},
                        ]
                    },
                    "connected": [],
                }
            ]
        }
        inventory = {
            "version": 1,
            "hosts": [
                {
                    "mac": "02:00:00:00:00:01",
                    "ip": "192.0.2.61",
                    "name": "Known",
                    "hostname": "known",
                    "wifi": None,
                }
            ],
        }
        report = bootstrap.wireless_report(exported, inventory)
        self.assertEqual(report["unmapped_wireless"], ["02:00:00:00:00:03"])
        self.assertEqual(report["fatal_unmapped"], [])
        self.assertEqual(len(report["null_wifi"]), 1)

    def test_custom_firewall_rule_remains_in_desired_configuration(self):
        rule = {
            "_id": "rule1",
            "name": "allow test",
            "action": "accept",
            "ruleset": "LAN_IN",
            "rule_index": 2001,
            "protocol": "tcp",
            "dst_port": "443",
            "enabled": True,
        }
        exported = {
            "sites": [
                {
                    "site": {"id": "site", "internalReference": "default"},
                    "legacy": {
                        "rest/user": [],
                        "rest/wlanconf": [],
                        "rest/networkconf": [],
                        "rest/firewallrule": [rule],
                    },
                    "v2": {
                        "unifi_firewall_policy": [],
                        "unifi_firewall_zone": [],
                        "unifi_dns_record": [],
                    },
                    "resources": {
                        "unifi_client": [],
                        "unifi_wlan": [],
                        "unifi_network": [],
                        "unifi_wan": [],
                        "unifi_firewall_rule": [rule],
                        "unifi_firewall_policy": [],
                        "unifi_firewall_zone": [],
                        "unifi_dns_record": [],
                    },
                }
            ],
            "raw": {"sites": [], "legacy": {}, "v2": {}},
        }
        module = bootstrap.build_desired(exported)
        self.assertIn("unifi_firewall_rule", module["resource"])
        self.assertEqual(
            module["resource"]["unifi_firewall_rule"]["firewall_rule_default_rule1"]["dst_port"]
            if "dst_port" in module["resource"]["unifi_firewall_rule"]["firewall_rule_default_rule1"]
            else module["resource"]["unifi_firewall_rule"]["firewall_rule_default_rule1"]["destination"]["port"],
            "443",
        )
        self.assertNotIn("removed", module)

    def test_export_snapshot_omits_adoption_artifacts(self):
        wlan = bootstrap.map_wlan(
            {
                "_id": "wlan1",
                "name": "Fixture-WiFi",
                "security": "wpapsk",
                "usergroup_id": "group1",
                "bc_filter_list": [],
                "x_passphrase": "fixture-passphrase",
            }
        )
        self.assertNotIn("bc_filter_list", wlan)
        self.assertNotIn("passphrase_wo", wlan)
        self.assertNotIn("passphrase_wo_version", wlan)

        wan = bootstrap.map_wan(
            {
                "_id": "wan1",
                "name": "Internet 1",
                "type": "pppoe",
                "wan_ip_aliases": [],
                "x_wan_password": "fixture-password",
            }
        )
        self.assertNotIn("ip_aliases", wan)
        self.assertNotIn("password_wo", wan)
        self.assertNotIn("password_wo_version", wan)

        vpn = bootstrap.map_vpn_server(
            {
                "_id": "vpn1",
                "name": "Wireguard",
                "ip_subnet": "192.0.2.0/24",
                "radiusprofile_id": "radius1",
                "local_port": 51820,
            }
        )
        self.assertEqual(vpn["radiusprofile_id"], "radius1")
        self.assertEqual(vpn["wireguard"]["port"], 51820)
        self.assertNotIn("private_key_wo", vpn["wireguard"])
        self.assertNotIn("private_key_wo_version", vpn["wireguard"])

    def test_export_snapshot_preserves_disabled_client_fields(self):
        client = bootstrap.map_client(
            {
                "_id": "client1",
                "mac": "02:00:00:00:00:01",
                "use_fixedip": False,
                "fixed_ip": "192.0.2.10",
                "fixed_ap_enabled": False,
                "fixed_ap_mac": "02:00:00:00:00:02",
                "local_dns_record_enabled": False,
                "local_dns_record": "stale.invalid",
            }
        )
        self.assertEqual(client["fixed_ip"], "")
        self.assertNotIn("fixed_ap_mac", client)
        self.assertEqual(client["local_dns_record"], "")

        enabled = bootstrap.map_client(
            {
                "_id": "client2",
                "mac": "02:00:00:00:00:03",
                "use_fixedip": True,
                "fixed_ip": "192.0.2.11",
                "fixed_ap_enabled": True,
                "fixed_ap_mac": "02:00:00:00:00:04",
                "local_dns_record_enabled": True,
                "local_dns_record": "client.invalid",
            }
        )
        self.assertEqual(enabled["fixed_ip"], "192.0.2.11")
        self.assertEqual(enabled["fixed_ap_mac"], "02:00:00:00:00:04")
        self.assertEqual(enabled["local_dns_record"], "client.invalid")

    def test_duration_seconds_uses_go_duration_format(self):
        self.assertEqual(bootstrap.duration_seconds(86400), "24h0m0s")
        self.assertEqual(bootstrap.duration_seconds(3600), "1h0m0s")
        self.assertEqual(bootstrap.duration_seconds(60), "1m0s")
        self.assertEqual(bootstrap.duration_seconds(1), "1s")

    def test_inventory_preserves_existing_client_identity(self):
        desired = {
            "resource": {
                "unifi_client": {
                    "client_020000000001": {
                        "mac": "02:00:00:00:00:01",
                        "name": "Amazon Fire 7",
                        "fixed_ip": "192.0.2.61",
                        "fixed_ip_network_id": "net-existing",
                        "local_dns_record": "old.invalid",
                    }
                }
            },
            "import": [],
            "locals": {"udm_se_network_ids": {"02:00:00:00:00:01": "net-new"}},
        }
        with tempfile.TemporaryDirectory() as directory:
            desired_path = Path(directory) / "desired.nix"
            inventory_path = Path(directory) / "inventory.nix"
            desired_path.write_text(bootstrap.desired_module_text(desired))
            inventory_path.write_text(
                "{ version = 1; hosts = ["
                "{ mac = \"02:00:00:00:00:01\"; ip = \"192.0.2.61\"; "
                "name = \"Amazon Fire 7\"; hostname = \"amazon----fire-7.nequissimus.com\"; wifi = null; }"
                "]; }"
            )
            expression = f"""
let t = builtins.getFlake "github:terranix/terranix/2.9.0";
in t.lib.evalTerranixConfiguration {{
  system = "x86_64-linux";
  modules = [ {ROOT / 'terranix/udm-se.nix'} ];
  extraArgs = {{
    desired = {json.dumps(str(desired_path))};
    inventory = import {json.dumps(str(inventory_path))};
    statePath = {json.dumps(str(Path(directory) / 'state'))};
  }};
}}
"""
            result = subprocess.run(
                ["nix", "eval", "--impure", "--json", "--expr", expression],
                capture_output=True,
                text=True,
                check=False,
            )
            self.assertEqual(result.returncode, 0, result.stderr)
            config = json.loads(result.stdout)["config"]
        client = config["resource"]["unifi_client"]["inventory_020000000001"]
        self.assertEqual(client["name"], "Amazon Fire 7")
        self.assertEqual(client["fixed_ip_network_id"], "net-existing")
        self.assertEqual(client["local_dns_record"], "amazon-fire-7.nequissimus.com")
        self.assertNotIn("hostname", client)

    def test_inventory_rejects_duplicate_normalized_mac(self):
        with self.assertRaises(bootstrap.BootstrapError):
            bootstrap.validate_inventory(
                {
                    "version": 1,
                    "hosts": [
                        {"mac": "02:00:00:00:00:01", "ip": "192.0.2.61", "name": "One", "hostname": "one", "wifi": None},
                        {"mac": "02:00:00:00:00:01", "ip": "192.0.2.63", "name": "Two", "hostname": "two", "wifi": None},
                    ],
                }
            )


if __name__ == "__main__":
    unittest.main()
