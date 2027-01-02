from __future__ import annotations

import argparse
import importlib.util
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer
import json
import os
from pathlib import Path
import subprocess
import shlex
import tempfile
import threading
import unittest
from urllib.parse import urlparse


ROOT = Path(__file__).resolve().parents[3]
SPEC = importlib.util.spec_from_file_location("udm_se_bootstrap_opentofu", ROOT / "pkgs/udm-se-bootstrap/main.py")
bootstrap = importlib.util.module_from_spec(SPEC)
SPEC.loader.exec_module(bootstrap)

MAC = "02:00:00:00:00:01"
HOSTNAME = "client-one.invalid"
SSID = "Fixture-WiFi"


class UniFiHandler(BaseHTTPRequestHandler):
    def log_message(self, *args):
        pass

    def reply(self, value, status=200):
        raw = json.dumps(value).encode()
        self.send_response(status)
        self.send_header("Content-Type", "application/json")
        self.send_header("Content-Length", str(len(raw)))
        self.end_headers()
        self.wfile.write(raw)

    def legacy(self, data):
        self.reply({"meta": {"rc": "ok", "msg": "OK"}, "data": data})

    def record(self, body=None):
        self.server.requests.append((self.command, self.path, self.headers.get("X-API-KEY"), body))

    def normalized_path(self):
        path = urlparse(self.path).path
        if path.startswith("/proxy/network"):
            path = path[len("/proxy/network") :]
        return path

    def do_GET(self):
        self.record()
        path = self.normalized_path()
        state = self.server.state
        if path == "/integration/v1/sites":
            self.reply({"data": [state["site"]], "offset": 0, "limit": 200, "totalCount": 1})
            return
        if path in {"/api/s/default/rest/wlanconf", "/api/s/default/rest/wlanconf/0123456789abcdef01234567"}:
            self.legacy([state["wlan"]])
            return
        if path == "/api/s/default/rest/user":
            clients = [state["client"]]
            if "unmapped_client" in state:
                clients.append(state["unmapped_client"])
            self.legacy(clients)
            return
        if path in {"/api/s/default/rest/user/client1", "/api/s/default/rest/user/" + MAC}:
            self.legacy([state["client"]])
            return
        if path in {"/api/s/default/rest/user/client2", "/api/s/default/rest/user/02:00:00:00:00:02"} and "unmapped_client" in state:
            self.legacy([state["unmapped_client"]])
            return
        if path == "/api/s/default/rest/networkconf":
            self.legacy([state["network"]])
            return
        if path == "/api/s/default/rest/usergroup":
            self.legacy([{"_id": "group1", "name": "Default"}])
            return
        if path == "/api/s/default/rest/firewallrule":
            self.legacy([])
            return
        if path == "/api/s/default/rest/firewallgroup":
            self.legacy(state.get("firewall_groups", []))
            return
        if path.startswith("/api/s/default/rest/firewallgroup/"):
            group_id = path.rsplit("/", 1)[-1]
            self.legacy([group for group in state.get("firewall_groups", []) if group.get("_id") == group_id])
            return
        if path == "/v2/api/site/default/clients/active":
            clients = [state["client"]]
            if "unmapped_client" in state:
                clients.append(state["unmapped_client"])
            self.reply(clients)
            return
        if path.startswith("/v2/api/site/default/"):
            self.reply([])
            return
        self.legacy([])

    def read_body(self):
        length = int(self.headers.get("Content-Length", "0"))
        return json.loads(self.rfile.read(length)) if length else {}

    def do_PUT(self):
        body = self.read_body()
        self.record(body)
        path = self.normalized_path()
        if path.startswith("/api/s/default/rest/wlanconf/"):
            self.server.state["wlan"].update(body)
            self.legacy([])
            return
        if path.startswith("/api/s/default/rest/user/"):
            self.server.state["client"].update(body)
            self.legacy([])
            return
        self.legacy([])

    def do_POST(self):
        body = self.read_body()
        self.record(body)
        path = self.normalized_path()
        if path == "/api/s/default/rest/user":
            self.server.state["client"].update(body)
            self.server.state["client"].setdefault("_id", "client1")
            self.legacy([self.server.state["client"]])
            return
        if path == "/api/s/default/rest/wlanconf":
            self.server.state["wlan"].update(body)
            self.server.state["wlan"].setdefault("_id", "0123456789abcdef01234567")
            self.legacy([self.server.state["wlan"]])
            return
        self.legacy([])

    def do_DELETE(self):
        self.record()
        self.legacy([])


class OpenTofuTests(unittest.TestCase):
    def setUp(self):
        self.temp = tempfile.TemporaryDirectory()
        self.work = Path(self.temp.name)
        self.server = ThreadingHTTPServer(("127.0.0.1", 0), UniFiHandler)
        self.server.requests = []
        self.server.state = {
            "site": {"id": "site-id", "internalReference": "default", "name": "default"},
            "network": {"_id": "net1", "name": "LAN", "purpose": "corporate", "ip_subnet": "192.0.2.1/24"},
            "client": {
                "_id": "client1",
                "mac": MAC,
                "name": HOSTNAME,
                "hostname": HOSTNAME,
                "fixed_ip": "192.0.2.61",
                "network_id": "net1",
                "use_fixedip": True,
                "local_dns_record": HOSTNAME,
                "local_dns_record_enabled": True,
                "is_wired": False,
                "type": "WIRELESS",
            },
            "wlan": {
                "_id": "0123456789abcdef01234567",
                "name": SSID,
                "security": "open",
                "usergroup_id": "group1",
                "networkconf_id": "net1",
                "enabled": True,
                "mac_filter_enabled": True,
                "mac_filter_policy": "allow",
                "mac_filter_list": [MAC],
            },
            "firewall_groups": [],
        }
        self.thread = threading.Thread(target=self.server.serve_forever, daemon=True)
        self.thread.start()
        self.url = f"http://127.0.0.1:{self.server.server_port}"
        self.api_key = self.work / "api-key"
        self.state_key = self.work / "state-key"
        self.api_key.write_text("fixture-key\n")
        self.state_key.write_text("fixture-state-passphrase-1234567890\n")
        self.api_key.chmod(0o600)
        self.state_key.chmod(0o600)
        self.desired = self.work / "desired.nix"
        self.inventory = self.work / "inventory.nix"
        self.write_configuration()

    def tearDown(self):
        self.server.shutdown()
        self.server.server_close()
        self.thread.join()
        self.temp.cleanup()

    def write_configuration(self, wifi=SSID, filter_enabled=True, with_group=False, missing_import=False):
        desired = {
            "resource": {
                "unifi_wlan": {
                    "wlan_default_wlan1": {
                        "name": SSID,
                        "security": "open",
                        "user_group_id": "group1",
                        "network_id": "net1",
                        "mac_filter": (
                            {"enabled": True, "policy": "allow", "list": [MAC]}
                            if filter_enabled
                            else {"enabled": False}
                        ),
                    }
                }
            },
            "import": [
                {"to": "unifi_wlan.wlan_default_wlan1", "id": "0123456789abcdef01234567"},
                {"to": "unifi_client.client_020000000001", "id": MAC},
            ],
            "locals": {
                "udm_se_network_ids": {MAC: "net1"},
                "udm_se_wlan_filters": {
                    "wlan_default_wlan1": {
                        "enabled": filter_enabled,
                        "policy": "allow" if filter_enabled else "deny",
                        "list": [MAC] if filter_enabled else [],
                    }
                },
            },
        }
        if with_group:
            desired["resource"]["unifi_firewall_group"] = {
                "fixture": {
                    "name": "FixtureGroup",
                    "type": "address-group",
                    "members": ["192.0.2.10"],
                    "site": "default",
                }
            }
            desired["import"].append({"to": "unifi_firewall_group.fixture", "id": "default:group1"})
            self.server.state["firewall_groups"] = [
                {
                    "_id": "group1",
                    "name": "FixtureGroup",
                    "group_type": "address-group",
                    "group_members": ["192.0.2.11"],
                }
            ]
        else:
            self.server.state["firewall_groups"] = []
        if missing_import:
            desired["import"].append({"to": "unifi_wlan.missing", "id": "missing-wlan"})
        self.desired.write_text(bootstrap.desired_module_text(desired))
        self.inventory.write_text(
            "{ version = 1; hosts = ["
            f"{{ mac = \"{MAC}\"; ip = \"192.0.2.61\"; name = \"{HOSTNAME}\"; hostname = \"{HOSTNAME}\"; wifi = "
            + (json.dumps(wifi) if wifi is not None else "null")
            + "; } ]; }"
        )
        self.server.state["wlan"]["mac_filter_enabled"] = filter_enabled
        self.server.state["wlan"]["mac_filter_policy"] = "allow" if filter_enabled else "deny"
        self.server.state["wlan"]["mac_filter_list"] = [MAC] if filter_enabled else []

    def run_terranix(self, command="plan", approve=False, targets=(), extra_env=None):
        env = os.environ.copy()
        env.update(
            {
                "UDM_SE_WORKDIR": str(self.work / "runtime"),
                "UDM_SE_TERRANIX_MODULE": str(ROOT / "terranix/udm-se.nix"),
                "UDM_SE_TERRANIX_FLAKE": "github:terranix/terranix/2.9.0",
                "UDM_SE_HTTP_TIMEOUT": "5",
            }
        )
        if extra_env:
            env.update(extra_env)
        target_args = [item for target in targets for item in ("--target", target)]
        return subprocess.run(
            [
                "nix",
                "shell",
                ".#packages.x86_64-linux.udm-se-terranix",
                "-c",
                "udm-se-terranix",
                command,
                "--url",
                self.url,
                "--api-key-file",
                str(self.api_key),
                "--inventory-file",
                str(self.inventory),
                "--desired-file",
                str(self.desired),
                "--state-key-file",
                str(self.state_key),
                *target_args,
                *(["--approve"] if approve else []),
            ],
            cwd=ROOT,
            env=env,
            capture_output=True,
            text=True,
            timeout=240,
            check=False,
        )

    def install_tofu_capture(self):
        capture = self.work / "capture"
        capture.mkdir()
        tofu_root = Path(
            subprocess.check_output(
                ["nix", "eval", "--raw", "github:NixOS/nixpkgs/nixos-unstable#opentofu.outPath"],
                text=True,
            ).strip()
        )
        real_tofu = tofu_root / "bin" / "tofu"
        wrapper = self.work / "tofu-wrapper.sh"
        wrapper.write_text(
            "#!/bin/sh\n"
            f"printf '%s\\n' \"$*\" >> '{capture}/args.log'\n"
            "workdir=\n"
            "for arg in \"$@\"; do\n"
            "  case \"$arg\" in\n"
            "    -chdir=*) workdir=${arg#-chdir=} ;;\n"
            "  esac\n"
            "done\n"
            "if [ -n \"$workdir\" ] && [ -f \"$workdir/config.tf.json\" ]; then\n"
            f"  cp \"$workdir/config.tf.json\" '{capture}/config.tf.json'\n"
            f"  chmod 600 '{capture}/config.tf.json'\n"
            "fi\n"
            f"exec '{real_tofu}' \"$@\"\n"
        )
        wrapper.chmod(0o700)
        return {"UDM_SE_TOFU": str(wrapper)}, capture, real_tofu

    def saved_plan_addresses(self, real_tofu):
        config_path = self.work / "runtime" / "config.tf.json"
        config_path.write_bytes((self.work / "capture" / "config.tf.json").read_bytes())
        config_path.chmod(0o600)
        env = os.environ.copy()
        env.update(
            {
                "TF_VAR_udm_url": self.url,
                "TF_VAR_udm_api_key": "fixture-key",
                "TF_VAR_udm_state_passphrase": self.state_key.read_text().strip(),
            }
        )
        result = subprocess.run(
            [str(real_tofu), f"-chdir={self.work / 'runtime'}", "show", "-json", "plan.tfplan"],
            env=env,
            capture_output=True,
            text=True,
            check=False,
        )
        self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
        changes = json.loads(result.stdout).get("resource_changes", [])
        return {
            change["address"]
            for change in changes
            if change.get("change", {}).get("actions") != ["no-op"]
        }

    def assert_targeted_plan(self, missing_import=False):
        self.write_configuration(
            filter_enabled=not missing_import,
            with_group=True,
            missing_import=missing_import,
        )
        extra_env, capture, real_tofu = self.install_tofu_capture()
        target = "unifi_firewall_group.fixture"
        result = self.run_terranix(targets=[target], extra_env=extra_env)
        self.assertEqual(result.returncode, 2, result.stdout + result.stderr)
        lines = (capture / "args.log").read_text().splitlines()
        plan_arguments = [shlex.split(line) for line in lines if "-detailed-exitcode" in line]
        self.assertEqual(len(plan_arguments), 1)
        self.assertIn(f"-target={target}", plan_arguments[0])
        self.assertFalse(any(arg.startswith("-target=unifi_wlan") for arg in plan_arguments[0]))
        config = json.loads((capture / "config.tf.json").read_text())
        self.assertEqual([entry["to"] for entry in config.get("import", [])], [target])
        self.assertEqual(self.saved_plan_addresses(real_tofu), {target})
        self.assertFalse(any("missing-wlan" in request[1] for request in self.server.requests))
        self.assertFalse(any("unifi_wlan.missing" in line for line in lines))

    def test_identical_fixture_plan_is_empty_and_plan_is_encrypted(self):
        result = self.run_terranix()
        self.assertEqual(
            result.returncode,
            0,
            result.stdout + result.stderr + "\nrequests=" + repr(self.server.requests),
        )
        plan = self.work / "runtime" / "plan.tfplan"
        self.assertTrue(plan.is_file())
        self.assertNotIn(MAC.encode(), plan.read_bytes())
        state = self.work / "runtime" / "terraform.tfstate"
        if state.exists():
            self.assertNotIn(MAC.encode(), state.read_bytes())

    def test_disabled_filter_produces_drift_plan(self):
        self.write_configuration(filter_enabled=False)
        result = self.run_terranix()
        self.assertEqual(result.returncode, 2, result.stdout + result.stderr)
        self.assertIn("mac_filter", result.stdout + result.stderr)
        self.assertIn("allow", result.stdout + result.stderr)
        applied = self.run_terranix("apply", approve=True)
        self.assertEqual(applied.returncode, 0, applied.stdout + applied.stderr)
        replanned = self.run_terranix()
        self.assertEqual(replanned.returncode, 0, replanned.stdout + replanned.stderr)

    def test_unmapped_wireless_report_has_no_writes(self):
        self.write_configuration()
        self.server.state["unmapped_client"] = {
            "_id": "client2",
            "mac": "02:00:00:00:00:02",
            "is_wired": False,
            "type": "WIRELESS",
        }
        output = self.work / "report.json"
        status = bootstrap.command_inventory_report(
            argparse.Namespace(
                url=self.url,
                api_key_file=self.api_key,
                inventory_file=self.inventory,
                output=output,
            )
        )
        self.assertEqual(status, 0)
        report = json.loads(output.read_text())
        self.assertIn("02:00:00:00:00:02", report["unmapped_wireless"])
        self.assertTrue(all(method == "GET" for method, *_ in self.server.requests))

    def test_null_wifi_does_not_mutate_wlan(self):
        self.write_configuration(wifi=None, filter_enabled=False)
        result = self.run_terranix()
        self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
        self.assertFalse(any(method in {"POST", "PUT", "DELETE"} for method, *_ in self.server.requests))

    def test_targeted_group_plan_excludes_untargeted_wlan_drift(self):
        self.assert_targeted_plan()

    def test_targeted_plan_skips_untargeted_missing_import(self):
        self.assert_targeted_plan(missing_import=True)


if __name__ == "__main__":
    unittest.main()
