from __future__ import annotations

import importlib.util
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer
import json
from pathlib import Path
import threading
import unittest
from urllib.parse import parse_qs, urlparse


ROOT = Path(__file__).resolve().parents[3]
SPEC = importlib.util.spec_from_file_location("udm_se_bootstrap_api", ROOT / "pkgs/udm-se-bootstrap/main.py")
bootstrap = importlib.util.module_from_spec(SPEC)
SPEC.loader.exec_module(bootstrap)


class FixtureHandler(BaseHTTPRequestHandler):
    requests_seen = []

    def log_message(self, *args):
        pass

    def reply(self, value, status=200):
        raw = json.dumps(value).encode()
        self.send_response(status)
        self.send_header("Content-Type", "application/json")
        self.send_header("Content-Length", str(len(raw)))
        self.end_headers()
        self.wfile.write(raw)

    def do_GET(self):
        type(self).requests_seen.append((self.command, self.path, self.headers.get("X-API-KEY")))
        parsed = urlparse(self.path)
        if parsed.path == "/proxy/network/integration/v1/sites":
            self.reply({"data": [{"id": "site-id", "internalReference": "default", "name": "default"}]})
            return
        if parsed.path == "/proxy/network/api/s/default/rest/user":
            offset = int(parse_qs(parsed.query).get("offset", ["0"])[0])
            clients = [
                {"_id": "client1", "mac": "02:00:00:00:00:01", "is_wired": False},
                {"_id": "client2", "mac": "02:00:00:00:00:02", "is_wired": False},
            ]
            self.reply({"meta": {"rc": 0, "msg": "OK", "totalCount": 2}, "data": clients[offset : offset + 1]})
            return
        if parsed.path == "/proxy/network/api/s/default/rest/networkconf":
            self.reply(
                {
                    "meta": {"rc": 0, "msg": "OK"},
                    "data": [{"_id": "net1", "name": "LAN", "purpose": "corporate", "ip_subnet": "192.0.2.1/24"}],
                }
            )
            return
        if parsed.path.startswith("/proxy/network/api/s/default/"):
            self.reply({"meta": {"rc": 0, "msg": "OK"}, "data": []})
            return
        if parsed.path.startswith("/proxy/network/v2/api/site/default/"):
            self.reply([])
            return
        self.reply({"meta": {"rc": 1, "msg": "not found"}}, status=404)

    def do_POST(self):
        type(self).requests_seen.append((self.command, self.path, self.headers.get("X-API-KEY")))
        length = int(self.headers.get("Content-Length", "0"))
        body = json.loads(self.rfile.read(length))
        if self.path == "/proxy/network/api/s/default/rest/user":
            self.reply({"meta": {"rc": 0, "msg": "OK"}, "data": {"_id": "created", **body}})
            return
        self.reply({"meta": {"rc": 1, "msg": "not found"}}, status=404)


class ApiTests(unittest.TestCase):
    def setUp(self):
        FixtureHandler.requests_seen = []
        self.server = ThreadingHTTPServer(("127.0.0.1", 0), FixtureHandler)
        self.thread = threading.Thread(target=self.server.serve_forever, daemon=True)
        self.thread.start()
        self.client = bootstrap.UniFiClient(
            f"http://127.0.0.1:{self.server.server_port}", "fixture-key"
        )

    def tearDown(self):
        self.server.shutdown()
        self.server.server_close()
        self.thread.join()

    def test_authenticated_paginated_export(self):
        exported = bootstrap.export_all(self.client)
        users = exported["sites"][0]["legacy"]["rest/user"]
        self.assertEqual(len(users), 2)
        self.assertEqual(exported["sites"][0]["legacy"]["rest/networkconf"][0]["_id"], "net1")
        self.assertTrue(FixtureHandler.requests_seen)
        self.assertTrue(all(key == "fixture-key" for _, _, key in FixtureHandler.requests_seen))
        user_requests = [path for method, path, _ in FixtureHandler.requests_seen if "rest/user" in path]
        self.assertEqual(len(user_requests), 2)

    def test_missing_client_creation_uses_legacy_fields(self):
        exported = bootstrap.export_all(self.client)
        inventory = {
            "version": 1,
            "hosts": [
                {
                    "mac": "02:00:00:00:00:03",
                    "ip": "192.0.2.63",
                    "name": "New Host",
                    "hostname": "new----host.invalid",
                    "wifi": None,
                }
            ],
        }
        bootstrap.create_missing_clients(self.client, exported, inventory, {"02:00:00:00:00:03": "net1"})
        posts = [entry for entry in FixtureHandler.requests_seen if entry[0] == "POST"]
        self.assertEqual(len(posts), 1)
        self.assertEqual(posts[0][2], "fixture-key")
        created = exported["sites"][0]["legacy"]["rest/user"][-1]
        self.assertEqual(created["fixed_ip"], "192.0.2.63")
        self.assertEqual(created["hostname"], "new-host.invalid")
        self.assertEqual(created["local_dns_record"], "new-host.invalid")


if __name__ == "__main__":
    unittest.main()
