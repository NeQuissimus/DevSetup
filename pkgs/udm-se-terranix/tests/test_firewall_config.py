from __future__ import annotations

import importlib.util
import json
from pathlib import Path
import sys
import tempfile
import unittest


sys.dont_write_bytecode = True
ROOT = Path(__file__).resolve().parents[3]


def load_module(name: str, path: Path):
    spec = importlib.util.spec_from_file_location(name, path)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


bootstrap = load_module("udm_se_firewall_bootstrap", ROOT / "pkgs/udm-se-bootstrap/main.py")
terranix = load_module("udm_se_firewall_terranix", ROOT / "pkgs/udm-se-terranix/main.py")

CLIENT_NAMES = [f"Synthetic Client {index:02d}" for index in range(1, 8)]
IOT_NAMES = [f"Synthetic IoT {index:03d}" for index in range(1, 48)]
DYNAMIC_IOT_NAME = IOT_NAMES[40]
BLOCKED_IOT_NAME = IOT_NAMES[0]
BLOCKED_CLIENT_NAME = CLIENT_NAMES[1]
VPN_CLIENT_NAMES = [CLIENT_NAMES[2], CLIENT_NAMES[3]]


def mac(index: int) -> str:
    return f"02:00:00:00:00:{index:02x}"


def nix_list(values):
    return "[ " + " ".join(json.dumps(value) for value in values) + " ]"


def client(name: str, index: int, *, fixed_ip: str | None = None, blocked: bool = False):
    return {
        "name": name,
        "mac": mac(index),
        "fixed_ip": fixed_ip if fixed_ip is not None else f"192.0.2.{10 + index}",
        "blocked": blocked,
        "site": "default",
    }


def no_internet_policy():
    return {
        "name": "No Internet",
        "action": "BLOCK",
        "site": "default",
        "enabled": True,
        "logging": True,
        "protocol": "all",
        "ip_version": "IPV4",
        "source": {
            "zone_id": "internal-zone",
            "matching_target": "CLIENT",
            "client_macs": [mac(200)],
        },
        "destination": {
            "zone_id": "external-zone",
            "matching_target": "ANY",
        },
    }


class FirewallConfigTests(unittest.TestCase):
    def setUp(self):
        self.temp = tempfile.TemporaryDirectory()
        self.work = Path(self.temp.name)

    def tearDown(self):
        self.temp.cleanup()

    def evaluate(self, shape: str, *, with_metadata: bool = True):
        clients = {}
        for index, name in enumerate(CLIENT_NAMES, 1):
            blocked = shape == "blocked" and name == BLOCKED_CLIENT_NAME
            clients[f"client_{index:02d}"] = client(name, index, blocked=blocked)
        for index, name in enumerate(IOT_NAMES, 101):
            fixed_ip = None if shape == "dynamic" and name == DYNAMIC_IOT_NAME else f"198.51.100.{index - 90}"
            if name == DYNAMIC_IOT_NAME and shape != "dynamic":
                fixed_ip = f"198.51.100.{index - 90}"
            blocked = shape == "blocked" and name == BLOCKED_IOT_NAME
            clients[f"iot_{index:03d}"] = client(name, index, fixed_ip=fixed_ip or "", blocked=blocked)
        if shape == "blocked":
            clients["vpn_blocked"] = client("Synthetic VPN blocked", 250, fixed_ip="192.0.2.250", blocked=True)

        no_internet = no_internet_policy()
        retired = {
            f"retired_{index}": {"name": name, "action": "ALLOW", "site": "default"}
            for index, name in enumerate(["Allow NAS", "VPN NAS", "Direct HA"], 1)
        }
        old_isolation = {
            "old_isolation": {
                "name": "Isolation: NAS to piholes",
                "action": "ALLOW",
                "site": "default",
            }
        }
        desired = {
            "resource": {
                "unifi_client": clients,
                "unifi_firewall_policy": {
                    "no_internet": no_internet,
                    **retired,
                    **old_isolation,
                },
                "unifi_firewall_group": {
                    "old_clients": {"name": "Clients", "type": "address-group", "members": []},
                    "other_group": {"name": "Other", "type": "address-group", "members": ["203.0.113.1"]},
                },
            },
            "import": [
                {"to": "unifi_firewall_policy.no_internet", "id": "default:no-internet"},
                {"to": "unifi_firewall_policy.retired_1", "id": "default:retired-1"},
                {"to": "unifi_firewall_policy.retired_2", "id": "default:retired-2"},
                {"to": "unifi_firewall_policy.retired_3", "id": "default:retired-3"},
                {"to": "unifi_firewall_policy.old_isolation", "id": "default:old-isolation"},
                {"to": "unifi_firewall_group.old_clients", "id": "old-clients"},
                {"to": "unifi_firewall_group.other_group", "id": "other-group"},
            ],
            "locals": {"udm_se_network_ids": {}, "udm_se_wlan_filters": {}},
        }
        desired_path = self.work / f"desired-{shape}.nix"
        inventory_path = self.work / f"inventory-{shape}.nix"
        desired_path.write_text(bootstrap.desired_module_text(desired))
        if with_metadata:
            inventory_path.write_text(
                "{ version = 1; hosts = [ ]; "
                f"clientNames = {nix_list(CLIENT_NAMES)}; "
                f"iotNames = {nix_list(IOT_NAMES)}; "
                f"vpnClientNames = {nix_list(VPN_CLIENT_NAMES)}; }}\n"
            )
        else:
            inventory_path.write_text("{ version = 1; hosts = [ ]; }\n")
        config = terranix.evaluate_configuration(
            module=ROOT / "terranix/udm-se.nix",
            flake="github:terranix/terranix/2.9.0",
            desired=desired_path,
            inventory=inventory_path,
            state_path=self.work / f"state-{shape}.tfstate",
        )
        return config, no_internet

    def policies(self, config):
        return config["resource"]["unifi_firewall_policy"]

    def test_fixed_shape_groups_zones_and_preservation(self):
        config, no_internet = self.evaluate("fixed")
        groups = config["resource"]["unifi_firewall_group"]
        self.assertEqual(groups["clients"]["name"], "Clients")
        self.assertEqual(groups["iot"]["name"], "IoT")
        self.assertIn("192.168.3.2", groups["clients"]["members"])
        self.assertIn("192.168.3.3", groups["clients"]["members"])
        self.assertNotIn("192.168.3.0/24", groups["clients"]["members"])
        self.assertIn("198.51.100.51", groups["iot"]["members"])
        self.assertEqual(config["data"]["unifi_firewall_zone"]["nas"]["name"], "NAS")
        topton = self.policies(config)["isolation_allow_clients_to_topton"]
        self.assertEqual(topton["destination"]["zone_id"], "${data.unifi_firewall_zone.nas.id}")
        self.assertNotIn("client_macs", self.policies(config)["isolation_allow_nas_to_piholes"]["source"])
        self.assertNotIn("regions", self.policies(config)["isolation_allow_nas_to_piholes"]["source"])
        self.assertNotIn("web_domains", self.policies(config)["isolation_allow_nas_to_piholes"]["source"])
        self.assertEqual(self.policies(config)["no_internet"], no_internet)
        self.assertNotIn("old_isolation", self.policies(config))
        self.assertNotIn("retired_1", self.policies(config))
        self.assertNotIn("old_clients", groups)
        self.assertEqual(groups["other_group"]["name"], "Other")
        imports = {entry["to"] for entry in config["import"]}
        self.assertIn("unifi_firewall_policy.no_internet", imports)
        self.assertNotIn("unifi_firewall_policy.old_isolation", imports)
        self.assertNotIn("unifi_firewall_policy.retired_1", imports)
        self.assertNotIn("unifi_firewall_group.old_clients", imports)
        self.assertFalse(any(p["action"] == "BLOCK" and p["name"].startswith("Isolation: block blocked clients") for p in self.policies(config).values()))
        self.assertNotIn("isolation_allow_ha_to_dynamic_iot", self.policies(config))

    def test_dynamic_shape_covers_mac_and_orders_dependencies(self):
        config, _ = self.evaluate("dynamic")
        policies = self.policies(config)
        dynamic_mac = mac(141)
        self.assertEqual(policies["isolation_allow_ha_to_dynamic_iot"]["destination"]["client_macs"], [dynamic_mac])
        self.assertEqual(policies["isolation_allow_dynamic_iot_to_ha"]["source"]["client_macs"], [dynamic_mac])
        self.assertNotIn("198.51.100.51", config["resource"]["unifi_firewall_group"]["iot"]["members"])
        self.assertNotIn(dynamic_mac, policies["isolation_allow_clients_to_topton"]["source"]["ips"])
        for policy in policies.values():
            if policy["action"] == "BLOCK" and policy["name"].startswith("Isolation:"):
                self.assertEqual(policy["connection_state_type"], "CUSTOM")
                self.assertEqual(policy["connection_states"], ["NEW"])
        self.assertTrue(all(not p["depends_on"] for p in policies.values() if p["action"] == "ALLOW" and p["name"].startswith("Isolation:")))

    def test_blocked_shape_excludes_allow_paths_and_orders_phases(self):
        config, _ = self.evaluate("blocked")
        policies = self.policies(config)
        blocked_client_ip = next(
            value["fixed_ip"] for value in config["resource"]["unifi_client"].values() if value.get("name") == BLOCKED_CLIENT_NAME
        )
        blocked_iot_ip = next(
            value["fixed_ip"] for value in config["resource"]["unifi_client"].values() if value.get("name") == BLOCKED_IOT_NAME
        )
        phase1_allows = {
            address: policy
            for address, policy in policies.items()
            if policy["action"] == "ALLOW" and policy["name"].startswith("Isolation:")
        }
        phase1_blocked = {
            address: policy
            for address, policy in policies.items()
            if policy["action"] == "BLOCK" and policy["name"].startswith("Isolation: block blocked clients")
        }
        self.assertEqual(len(phase1_blocked), 2)
        for policy in phase1_allows.values():
            self.assertEqual(set(policy["depends_on"]), {f"unifi_firewall_policy.{address}" for address in phase1_blocked})
            for endpoint in (policy["source"], policy["destination"]):
                self.assertNotIn(blocked_client_ip, endpoint.get("ips", []))
                self.assertNotIn(blocked_iot_ip, endpoint.get("ips", []))
        phase2_blocks = {
            address: policy
            for address, policy in policies.items()
            if policy["action"] == "BLOCK"
            and policy["name"].startswith("Isolation:")
            and not policy["name"].startswith("Isolation: block blocked clients")
        }
        expected_dependencies = {
            f"unifi_firewall_policy.{address}" for address in {**phase1_allows, **phase1_blocked}
        }
        for policy in phase2_blocks.values():
            self.assertEqual(set(policy["depends_on"]), expected_dependencies)
        reolink = policies["isolation_block_reolink_except_armour_ha"]
        self.assertEqual(reolink["source"]["ips"], ["10.0.10.2", "10.0.0.55"])
        self.assertTrue(reolink["source"]["match_opposite_ips"])
        self.assertIn("10.0.0.44", policies["isolation_block_clients_except_iot_ha_piholes"]["destination"]["ips"])
        self.assertEqual(policies["isolation_block_clients_except_iot_ha_piholes"]["source"]["ips"], [])
        blocked_macs = {
            value["mac"] for value in config["resource"]["unifi_client"].values() if value.get("blocked")
        }
        self.assertTrue(blocked_macs.issubset(set(phase1_blocked["isolation_block_blocked_sources"]["source"]["client_macs"])))
        self.assertNotIn("isolation_block_blocked_destinations", policies)
        self.assertNotIn("isolation_block_vpn_blocked_sources", policies)
        self.assertNotIn("isolation_block_vpn_blocked_destinations", policies)
        self.assertNotIn("isolation_block_vpn_nas_blocked_sources", policies)


    def test_isolation_requires_name_metadata(self):
        with self.assertRaises(terranix.UdmError):
            self.evaluate("fixed", with_metadata=False)


if __name__ == "__main__":
    unittest.main()
