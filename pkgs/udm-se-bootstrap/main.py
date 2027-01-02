#!/usr/bin/env python3
"""One-time UniFi export, desired-module generation, and inventory reporting."""

from __future__ import annotations

import argparse
import ipaddress
import json
import os
from pathlib import Path
import re
import signal
import ssl
import subprocess
import sys
from typing import Any
from urllib.error import HTTPError, URLError
from urllib.parse import quote, urlencode
from urllib.request import Request, urlopen


class BootstrapError(RuntimeError):
    pass


MAC_RE = re.compile(r"^[0-9a-fA-F]{2}(?:[:-][0-9a-fA-F]{2}){5}$")
SENSITIVE_KEY_RE = re.compile(
    r"(?:passphrase|password|secret|api[_-]?key|private[_-]?key|x_wan_password)", re.I
)


def normalize_mac(value: Any) -> str:
    if not isinstance(value, str) or not MAC_RE.fullmatch(value):
        raise BootstrapError(f"invalid MAC address: {value!r}")
    return value.lower().replace("-", ":")


def normalize_hostname(value: str) -> str:
    return re.sub(r"-+", "-", value)


def mac_hex(value: str) -> str:
    return normalize_mac(value).replace(":", "")


def safe_label(value: Any) -> str:
    text = str(value or "unnamed")
    return re.sub(r"[^A-Za-z0-9_]+", "_", text).strip("_") or "unnamed"


def object_id(obj: dict[str, Any]) -> str:
    value = obj.get("_id") or obj.get("id")
    if not isinstance(value, str) or not value:
        raise BootstrapError(f"exported object has no ID: {obj!r}")
    return value


def is_wan_network(obj: dict[str, Any]) -> bool:
    return str(obj.get("purpose", "")).lower() == "wan"


def supported_network(obj: dict[str, Any]) -> bool:
    return str(obj.get("purpose", "corporate")).lower() in {
        "corporate",
        "guest",
        "vlan-only",
    }


def network_kind(obj: dict[str, Any]) -> str:
    purpose = str(obj.get("purpose", "corporate")).lower()
    if purpose == "wan":
        return "unifi_wan"
    if purpose in {"corporate", "guest", "vlan-only"}:
        return "unifi_network"
    if purpose == "remote-user-vpn" and str(obj.get("vpn_type", "")).lower() in {
        "wireguard",
        "wireguard-server",
    }:
        return "unifi_vpn_server"
    raise BootstrapError(
        f"network {obj.get('name') or obj.get('_id')} has no safe provider mapping for purpose {purpose!r}"
    )


def nix_string(value: str) -> str:
    # Nix double-quoted strings use JSON-compatible escapes for the characters
    # emitted by the API. Escape Terraform/Nix interpolation as well.
    return json.dumps(value, ensure_ascii=False).replace("${", "\\${")


def nix_value(value: Any) -> str:
    if value is None:
        return "null"
    if value is True:
        return "true"
    if value is False:
        return "false"
    if isinstance(value, str):
        return nix_string(value)
    if isinstance(value, (int, float)) and not isinstance(value, bool):
        return json.dumps(value, allow_nan=False)
    if isinstance(value, list):
        return "[ " + " ".join(nix_value(item) for item in value) + " ]"
    if isinstance(value, dict):
        return "{ " + " ".join(
            f"{nix_string(str(key))} = {nix_value(item)};" for key, item in value.items()
        ) + " }"
    raise BootstrapError(f"cannot serialize {type(value).__name__} to Nix")


def desired_module_text(module: dict[str, Any]) -> str:
    return (
        "{\n"
        f"  resource = {nix_value(module.get('resource', {}))};\n"
        f"  import = {nix_value(module.get('import', []))};\n"
        f"  locals = {nix_value(module.get('locals', {}))};\n"
        "}\n"
    )


def write_private(path: Path, content: str) -> None:
    path.parent.mkdir(parents=True, exist_ok=True)
    fd = os.open(path, os.O_WRONLY | os.O_CREAT | os.O_TRUNC, 0o600)
    with os.fdopen(fd, "w", encoding="utf-8") as handle:
        os.fchmod(handle.fileno(), 0o600)
        handle.write(content)


def read_api_key(path: Path) -> str:
    try:
        key = path.read_text(encoding="utf-8").rstrip("\r\n")
    except OSError as exc:
        raise BootstrapError(f"cannot read API-key file {path}: {exc.strerror or exc}") from exc
    if not key:
        raise BootstrapError(f"API-key file {path} is empty")
    return key


def redact_response(body: str, api_key: str) -> str:
    body = body.replace(api_key, "[redacted]") if api_key else body
    # Preserve the response shape while never echoing credential values.
    return re.sub(
        r'("(?:[^" ]*(?:passphrase|password|secret|api[_-]?key)[^" ]*)"\s*:\s*")[^"]*(")',
        r"\1[redacted]\2",
        body,
        flags=re.I,
    )


class UniFiClient:
    def __init__(self, base_url: str, api_key: str):
        self.base_url = base_url.rstrip("/")
        self.api_key = api_key
        self.ssl_context = None
        if self.base_url.startswith("https://"):
            self.ssl_context = ssl.create_default_context()
            self.ssl_context.check_hostname = False
            self.ssl_context.verify_mode = ssl.CERT_NONE

    def request(
        self,
        method: str,
        path: str,
        *,
        query: dict[str, Any] | None = None,
        body: dict[str, Any] | None = None,
    ) -> Any:
        url = self.base_url + path
        if query:
            url += "?" + urlencode(query)
        data = None if body is None else json.dumps(body).encode("utf-8")
        headers = {"X-API-KEY": self.api_key, "Accept": "application/json"}
        if data is not None:
            headers["Content-Type"] = "application/json"
        request = Request(url, data=data, headers=headers, method=method)
        timeout = float(os.environ.get("UDM_SE_HTTP_TIMEOUT", "30"))

        def timeout_handler(signum, frame):
            raise BootstrapError(f"{method} {path} timed out after {timeout:g} seconds")

        previous_handler = signal.signal(signal.SIGALRM, timeout_handler)
        signal.setitimer(signal.ITIMER_REAL, timeout)
        try:
            with urlopen(request, context=self.ssl_context, timeout=timeout) as response:
                raw = response.read().decode("utf-8")
                status = response.status
        except HTTPError as exc:
            raw = exc.read().decode("utf-8", errors="replace")
            raise BootstrapError(
                f"{method} {path} returned HTTP {exc.code}: {redact_response(raw, self.api_key)}"
            ) from exc
        except URLError as exc:
            raise BootstrapError(f"{method} {path} failed: {exc.reason}") from exc
        finally:
            signal.setitimer(signal.ITIMER_REAL, 0)
            signal.signal(signal.SIGALRM, previous_handler)
        if status != 200:
            raise BootstrapError(f"{method} {path} returned HTTP {status}: {redact_response(raw, self.api_key)}")
        if not raw:
            return None
        try:
            return json.loads(raw)
        except ValueError as exc:
            raise BootstrapError(f"{method} {path} returned invalid JSON") from exc

    @staticmethod
    def unwrap(response: Any, path: str) -> tuple[list[dict[str, Any]], int | None]:
        if isinstance(response, list):
            return response, None
        if not isinstance(response, dict):
            raise BootstrapError(f"{path} returned an unexpected response envelope")
        meta = response.get("meta") or {}
        if isinstance(meta, dict) and meta.get("rc", 0) not in (0, "0", None, "ok", "OK"):
            raise BootstrapError(f"{path} returned legacy error: {meta.get('msg', meta)}")
        data = response.get("data", response.get("sites"))
        if data is None and isinstance(response.get("items"), list):
            data = response["items"]
        if isinstance(data, dict):
            data = [data]
        if not isinstance(data, list) or not all(isinstance(item, dict) for item in data):
            raise BootstrapError(f"{path} returned no valid data array")
        total = response.get("totalCount", response.get("total"))
        if total is None and isinstance(meta, dict):
            total = meta.get("totalCount", meta.get("total"))
        try:
            total = int(total) if total is not None else None
        except (TypeError, ValueError) as exc:
            raise BootstrapError(f"{path} returned an invalid totalCount") from exc
        return data, total

    def paginated(self, path: str) -> list[dict[str, Any]]:
        offset = 0
        limit = 100
        result: list[dict[str, Any]] = []
        seen_pages: set[str] = set()
        while True:
            response = self.request("GET", path, query={"offset": offset, "limit": limit})
            data, total = self.unwrap(response, path)
            signature = json.dumps(data, sort_keys=True, separators=(",", ":"))
            if signature in seen_pages:
                raise BootstrapError(f"{path} returned a repeated pagination page")
            seen_pages.add(signature)
            if not data:
                if total is not None and offset < total:
                    raise BootstrapError(f"{path} ended before totalCount={total}")
                return result
            result.extend(data)
            offset += len(data)
            if total is not None:
                if offset >= total:
                    return result
            elif len(data) != limit:
                # Some UDM firmware ignores offset/limit and returns the whole
                # collection in one response (including more than `limit`).
                return result
            else:
                raise BootstrapError(f"{path} returned a full page without totalCount")

    def sites(self) -> list[dict[str, Any]]:
        response = self.request("GET", "/proxy/network/integration/v1/sites")
        data, _ = self.unwrap(response, "integration sites")
        sites = []
        for site in data:
            if not isinstance(site.get("id"), str) or not isinstance(
                site.get("internalReference"), str
            ):
                raise BootstrapError("Integration site is missing id or internalReference")
            sites.append(site)
        if not sites:
            raise BootstrapError("Integration API returned no sites")
        return sites

    @staticmethod
    def legacy_path(site: dict[str, Any], endpoint: str) -> str:
        return (
            "/proxy/network/api/s/"
            + quote(site["internalReference"], safe="")
            + "/"
            + endpoint.lstrip("/")
        )

    @staticmethod
    def v2_path(site: dict[str, Any], endpoint: str) -> str:
        return (
            "/proxy/network/v2/api/site/"
            + quote(site["internalReference"], safe="")
            + "/"
            + endpoint.lstrip("/")
        )

    def legacy(self, site: dict[str, Any], endpoint: str) -> list[dict[str, Any]]:
        return self.paginated(self.legacy_path(site, endpoint))

    def v2(self, site: dict[str, Any], endpoint: str) -> list[dict[str, Any]]:
        return self.paginated(self.v2_path(site, endpoint))

    def connected(self, site: dict[str, Any]) -> list[dict[str, Any]]:
        path = self.v2_path(site, "clients/active")
        response = self.request("GET", path, query={"includeUnifiDevices": "true"})
        data, _ = self.unwrap(response, path)
        return data

    def create_client(self, site: dict[str, Any], body: dict[str, Any]) -> dict[str, Any]:
        path = self.legacy_path(site, "rest/user")
        response = self.request("POST", path, body=body)
        if isinstance(response, dict):
            meta = response.get("meta") or {}
            if isinstance(meta, dict) and meta.get("rc", 0) not in (0, "0", None, "ok", "OK"):
                raise BootstrapError(
                    f"POST {path} failed with legacy response: {redact_response(json.dumps(response), self.api_key)}"
                )
            data = response.get("data")
            if isinstance(data, dict):
                return data
            if isinstance(data, list) and data and isinstance(data[0], dict):
                return data[0]
        if isinstance(response, dict) and response:
            return response
        raise BootstrapError(f"POST {path} failed: exact response did not contain a client object")


LEGACY_ENDPOINTS = ("rest/user", "rest/wlanconf", "rest/networkconf", "rest/firewallrule")
V2_ENDPOINTS = {
    "unifi_firewall_policy": "firewall-policies",
    "unifi_firewall_zone": "firewall/zone",
    "unifi_dns_record": "static-dns",
}


def export_site(client: UniFiClient, site: dict[str, Any]) -> dict[str, Any]:
    legacy = {endpoint: client.legacy(site, endpoint) for endpoint in LEGACY_ENDPOINTS}
    v2 = {kind: client.v2(site, endpoint) for kind, endpoint in V2_ENDPOINTS.items()}
    networks = legacy["rest/networkconf"]
    for obj in networks:
        network_kind(obj)
    return {
        "site": site,
        "legacy": legacy,
        "v2": v2,
        "resources": {
            "unifi_client": legacy["rest/user"],
            "unifi_wlan": legacy["rest/wlanconf"],
            "unifi_network": [obj for obj in networks if network_kind(obj) == "unifi_network"],
            "unifi_wan": [obj for obj in networks if network_kind(obj) == "unifi_wan"],
            "unifi_vpn_server": [obj for obj in networks if network_kind(obj) == "unifi_vpn_server"],
            "unifi_firewall_rule": legacy["rest/firewallrule"],
            **{
                kind: [obj for obj in objects if kind != "unifi_firewall_policy" or not obj.get("predefined", False)]
                for kind, objects in v2.items()
            },
        },
    }


def export_all(client: UniFiClient) -> dict[str, Any]:
    sites = client.sites()
    exported_sites = [export_site(client, site) for site in sites]
    raw = {
        "sites": sites,
        "legacy": {
            site["internalReference"]: exported["legacy"] for site, exported in zip(sites, exported_sites)
        },
        "v2": {
            site["internalReference"]: exported["v2"] for site, exported in zip(sites, exported_sites)
        },
    }
    return {"sites": exported_sites, "raw": raw}


def copy_fields(source: dict[str, Any], mapping: dict[str, str]) -> dict[str, Any]:
    result: dict[str, Any] = {}
    for source_key, target_key in mapping.items():
        if source_key not in source:
            continue
        value = source[source_key]
        if value is None or value == "" or (isinstance(value, list) and not value):
            continue
        result[target_key] = value
    return result


def map_client(obj: dict[str, Any]) -> dict[str, Any]:
    mac = normalize_mac(obj.get("mac"))
    result: dict[str, Any] = {
        "mac": mac,
        "allow_existing": True,
        "skip_forget_on_destroy": True,
        "site": "default",
    }
    result.update(
        copy_fields(
            obj,
            {
                "name": "name",
                "display_name": "display_name",
                "note": "note",
                "fixed_ip": "fixed_ip",
                "local_dns_record": "local_dns_record",
                "blocked": "blocked",
                "dev_id_override": "dev_id_override",
                "groups": "groups",
            },
        )
    )
    for key in ("fixed_ip", "local_dns_record"):
        if obj.get(key) == "":
            result[key] = ""
    if not obj.get("use_fixedip"):
        result["fixed_ip"] = ""
    if not obj.get("local_dns_record_enabled"):
        result["local_dns_record"] = ""
    if obj.get("fixed_ap_enabled") and obj.get("fixed_ap_mac"):
        result["fixed_ap_mac"] = normalize_mac(obj["fixed_ap_mac"])
    if obj.get("virtual_network_override_enabled") and obj.get("virtual_network_override_id"):
        result["network_id"] = obj["virtual_network_override_id"]
    if obj.get("fixed_ip") and obj.get("network_id"):
        result["fixed_ip_network_id"] = obj["network_id"]
    if "network_members_group_ids" in obj:
        result["groups"] = obj["network_members_group_ids"]
    return result


def exported_wlan_filter(obj: dict[str, Any]) -> dict[str, Any] | None:
    if not any(key in obj for key in ("mac_filter_enabled", "mac_filter_policy", "mac_filter_list", "mac_filter")):
        return None
    raw_filter = obj.get("mac_filter")
    enabled = obj.get("mac_filter_enabled", raw_filter if isinstance(raw_filter, bool) else False)
    policy = obj.get("mac_filter_policy") or (raw_filter.get("policy") if isinstance(raw_filter, dict) else None) or "deny"
    raw_list = obj.get("mac_filter_list") or (raw_filter.get("list") if isinstance(raw_filter, dict) else []) or []
    return {
        "enabled": bool(enabled),
        "policy": policy,
        "list": [normalize_mac(mac) for mac in raw_list],
    }


def map_wlan(obj: dict[str, Any]) -> dict[str, Any]:
    for key in ("name", "security"):
        if not obj.get(key):
            raise BootstrapError(f"WLAN {object_id(obj)} is missing required {key}")
    user_group = obj.get("usergroup_id") or obj.get("user_group_id")
    if not user_group:
        raise BootstrapError(f"WLAN {object_id(obj)} has no usergroup_id mapping")
    result: dict[str, Any] = {
        "name": obj["name"],
        "security": obj["security"],
        "user_group_id": user_group,
        "site": "default",
    }
    result.update(
        copy_fields(
            obj,
            {
                "enabled": "enabled",
                "is_guest": "is_guest",
                "vlan": "vlan",
                "vlan_enabled": "vlan_enabled",
                "wlan_band": "wlan_band",
                "wlan_bands": "wlan_bands",
                "bandsteering_mode": "bandsteering_mode",
                "multicast_enhance": "multicast_enhance",
                "mcastenhance_enabled": "multicast_enhance",
                "hide_ssid": "hide_ssid",
                "attr_hidden": "hide_ssid",
                "pmf_mode": "pmf_mode",
                "no2ghz_oui": "no2ghz_oui",
                "l2_isolation": "l2_isolation",
                "proxy_arp": "proxy_arp",
                "bss_transition": "bss_transition",
                "uapsd_enabled": "uapsd",
                "fast_roaming_enabled": "fast_roaming_enabled",
                "minimum_data_rate_2g_kbps": "minimum_data_rate_2g_kbps",
                "minimum_data_rate_5g_kbps": "minimum_data_rate_5g_kbps",
                "minrate_setting_preference": "minrate_setting_preference",
                "bc_filter_list": "bc_filter_list",
                "private_preshared_keys_enabled": "private_preshared_keys_enabled",
            },
        )
    )
    if obj.get("networkconf_id"):
        result["network_id"] = obj["networkconf_id"]
    elif obj.get("network_id"):
        result["network_id"] = obj["network_id"]
    # Adoption snapshots leave the controller's passphrase unmanaged. Setting
    # passphrase_wo here would plan a secret rotation during import.
    if obj.get("ap_group_ids") or obj.get("ap_group_mode"):
        result["ap_group"] = {
            "ids": obj.get("ap_group_ids", []),
            "mode": obj.get("ap_group_mode", "all"),
        }
    if obj.get("wpa_mode") or obj.get("wpa_enc"):
        result["wpa"] = {
            "mode": obj.get("wpa_mode", "auto"),
            "enc": obj.get("wpa_enc", "auto"),
        }
    if any(key in obj for key in ("wpa3_support", "wpa3_transition", "wpa3_fast_roaming", "wpa3_enhanced_192")):
        result["wpa3"] = copy_fields(
            obj,
            {
                "wpa3_support": "support",
                "wpa3_transition": "transition",
                "wpa3_fast_roaming": "fast_roaming",
                "wpa3_enhanced_192": "enhanced_192",
            },
        )
    if obj.get("radiusprofile_id") or "radius_mac_auth_enabled" in obj:
        result["radius"] = copy_fields(
            obj,
            {"radiusprofile_id": "profile_id", "radius_mac_auth_enabled": "mac_auth_enabled"},
        )
    for prefix, target in (("roaming_assistant_na", "roaming_assistant_na"), ("roaming_assistant_6e", "roaming_assistant_6e")):
        enabled_key = prefix + "_enabled"
        rssi_key = prefix + "_rssi"
        if enabled_key in obj or rssi_key in obj:
            result[target] = copy_fields(obj, {enabled_key: "enabled", rssi_key: "rssi"})
    if obj.get("private_preshared_keys"):
        keys = []
        for key in obj["private_preshared_keys"]:
            mapped = copy_fields(key, {"password": "password", "networkconf_id": "network_id"})
            if not mapped.get("password"):
                raise BootstrapError(f"WLAN {object_id(obj)} has a PPSK without a password mapping")
            keys.append(mapped)
        result["private_preshared_keys"] = keys
    filter_value = exported_wlan_filter(obj)
    if filter_value is not None:
        result["mac_filter"] = {"enabled": filter_value["enabled"]}
        if filter_value["enabled"]:
            result["mac_filter"].update(
                {"policy": filter_value["policy"], "list": filter_value["list"]}
            )
    return result


def duration_seconds(value: Any) -> str | None:
    if value is None or value == "":
        return None
    try:
        total_seconds = int(value)
    except (TypeError, ValueError) as exc:
        raise BootstrapError(f"invalid duration value: {value!r}") from exc
    sign = "-" if total_seconds < 0 else ""
    hours, remainder = divmod(abs(total_seconds), 3600)
    minutes, seconds = divmod(remainder, 60)
    if hours:
        return f"{sign}{hours}h{minutes}m{seconds}s"
    if minutes:
        return f"{sign}{minutes}m{seconds}s"
    return f"{sign}{seconds}s"


def map_network(obj: dict[str, Any]) -> dict[str, Any]:
    if not obj.get("name"):
        raise BootstrapError(f"network {object_id(obj)} has no name")
    result: dict[str, Any] = {"name": obj["name"], "site": "default"}
    result.update(
        copy_fields(
            obj,
            {
                "enabled": "enabled",
                "vlan": "vlan",
                "purpose": "purpose",
                "domain_name": "domain_name",
                "firewall_zone_id": "firewall_zone_id",
                "ip_aliases": "ip_aliases",
                "gateway_type": "gateway_type",
                "internet_access_enabled": "internet_access",
                "network_isolation_enabled": "network_isolation",
                "igmp_snooping": "igmp_snooping",
                "upnp_lan_enabled": "upnp_lan_enabled",
                "setting_preference": "setting_preference",
                "third_party_gateway": "third_party_gateway",
            },
        )
    )
    if obj.get("ip_subnet"):
        result["subnet"] = obj["ip_subnet"]
    elif obj.get("subnet"):
        result["subnet"] = obj["subnet"]
    if obj.get("purpose") == "vlan-only":
        result["third_party_gateway"] = True
    dhcp: dict[str, Any] = {}
    dhcp.update(
        copy_fields(
            obj,
            {
                "dhcpd_enabled": "enabled",
                "dhcpd_start": "start",
                "dhcpd_stop": "stop",
                "dhcpd_gateway_enabled": "gateway_enabled",
                "dhcpd_conflict_checking": "conflict_checking",
                "dhcpd_boot_enabled": "boot_enabled",
                "dhcpd_boot_filename": "boot_filename",
                "dhcpd_boot_server": "boot_server",
                "dhcpd_tftp_server": "tftp_server",
                "dhcpd_wpad_url": "wpad_url",
                "dhcpd_unifi_controller": "unifi_controller",
            },
        )
    )
    if "dhcpd_boot_enabled" in obj:
        dhcp["boot"] = {
            "enabled": obj["dhcpd_boot_enabled"],
            **copy_fields(obj, {"dhcpd_boot_filename": "filename", "dhcpd_boot_server": "server"}),
        }
        dhcp.pop("boot_enabled", None)
        dhcp.pop("boot_filename", None)
        dhcp.pop("boot_server", None)
    dns = [obj.get(f"dhcpd_dns_{index}") for index in range(1, 5)]
    dns = [item for item in dns if item]
    if dns:
        dhcp["dns"] = {"servers": dns, "enabled": obj.get("dhcpd_dns_enabled", True)}
    ntp = [obj.get(f"dhcpd_ntp_{index}") for index in range(1, 3)]
    ntp = [item for item in ntp if item]
    if ntp:
        dhcp["ntp"] = {"servers": ntp, "enabled": obj.get("dhcpd_ntp_enabled", True)}
    wins = [obj.get(f"dhcpd_wins_{index}") for index in range(1, 3)]
    wins = [item for item in wins if item]
    if wins:
        dhcp["wins"] = {"addresses": wins, "enabled": obj.get("dhcpd_wins_enabled", True)}
    if obj.get("dhcpd_leasetime") is not None:
        dhcp["leasetime"] = duration_seconds(obj["dhcpd_leasetime"])
    if dhcp:
        result["dhcp_server"] = dhcp
    if obj.get("dhcp_relay_enabled") or obj.get("dhcp_relay_servers"):
        result["dhcp_relay"] = {
            "enabled": obj.get("dhcp_relay_enabled", True),
            "servers": obj.get("dhcp_relay_servers", []),
        }
    if obj.get("dhcpguard_enabled") or obj.get("dhcpguard_servers"):
        result["dhcp_guarding"] = {
            "enabled": obj.get("dhcpguard_enabled", True),
            "servers": obj.get("dhcpguard_servers", []),
        }
    return result


def map_vpn_server(obj: dict[str, Any]) -> dict[str, Any]:
    if not obj.get("name") or not obj.get("ip_subnet"):
        raise BootstrapError(f"VPN server {object_id(obj)} needs name and ip_subnet")
    # Adoption snapshots leave the controller's WireGuard key unmanaged. The
    # provider retains it unless a write-only key/version is configured.
    result: dict[str, Any] = {
        "name": obj["name"],
        "subnet": obj["ip_subnet"],
        "enabled": obj.get("enabled", True),
        "site": "default",
        "wireguard": {},
    }
    radius_profile = obj.get("radiusprofile_id") or obj.get("radius_profile_id")
    if radius_profile:
        result["radiusprofile_id"] = radius_profile
    if obj.get("local_port") is not None:
        result["wireguard"]["port"] = obj["local_port"]
    if obj.get("wireguard_interface_binding_mode_ip_version"):
        result["wireguard"]["ip_version"] = obj["wireguard_interface_binding_mode_ip_version"]
    if obj.get("wireguard_interface") or obj.get("wireguard_local_wan_ip"):
        result["wan"] = copy_fields(
            obj,
            {"wireguard_interface": "interface", "wireguard_local_wan_ip": "ip"},
        )
    dns_servers = [obj.get(f"dhcpd_dns_{index}") for index in range(1, 3)]
    dns_servers = [server for server in dns_servers if server]
    if dns_servers:
        result["dns"] = {
            "enabled": obj.get("dhcpd_dns_enabled", True),
            "servers": dns_servers,
        }
    return result


def map_wan(obj: dict[str, Any]) -> dict[str, Any]:
    if not obj.get("name"):
        raise BootstrapError(f"WAN network {object_id(obj)} has no name")
    result: dict[str, Any] = {"name": obj["name"], "site": "default"}
    result.update(
        copy_fields(
            obj,
            {
                "enabled": "enabled",
                "wan_networkgroup": "networkgroup",
                "wan_ip_aliases": "ip_aliases",
                "report_wan_event": "report_wan_event",
                "setting_preference": "setting_preference",
                "wan_sla": "sla_id",
                "interface_mtu": "interface_mtu",
                "interface_mtu_enabled": "interface_mtu_enabled",
                "wan_type": "type",
                "wan_type_v6": "type_v6",
                "wan_username": "username",
            },
        )
    )
    if result.get("type") not in (None, "dhcp", "static", "pppoe", "disabled"):
        raise BootstrapError(f"WAN {object_id(obj)} has unsupported type {result['type']}")
    # Keep an imported PPPoE password unmanaged; setting password_wo here
    # would plan a credential rotation during adoption.
    if result.get("type") == "static" and obj.get("wan_ip"):
        result["static"] = copy_fields(
            obj, {"wan_ip": "ip", "wan_netmask": "netmask", "wan_gateway": "gateway"}
        )
    return result


def endpoint_group(prefix: str, obj: dict[str, Any]) -> dict[str, Any]:
    result: dict[str, Any] = {}
    fields = {
        "address": f"{prefix}_address",
        "address_ipv6": f"{prefix}_address_ipv6",
        "firewall_group_ids": f"{prefix}_firewallgroup_ids",
        "network_id": f"{prefix}_networkconf_id",
        "network_type": f"{prefix}_networkconf_type",
        "port": f"{prefix}_port",
    }
    for target, source in fields.items():
        value = obj.get(source)
        if value not in (None, "", []):
            result[target] = value
    return result


def map_firewall_rule(obj: dict[str, Any]) -> dict[str, Any]:
    for key in ("name", "action", "ruleset", "rule_index"):
        if obj.get(key) is None or obj.get(key) == "":
            raise BootstrapError(f"firewall rule {object_id(obj)} is missing required {key}")
    result: dict[str, Any] = copy_fields(
        obj,
        {
            "name": "name",
            "action": "action",
            "ruleset": "ruleset",
            "rule_index": "rule_index",
            "enabled": "enabled",
            "logging": "logging",
            "protocol": "protocol",
            "protocol_v6": "protocol_v6",
            "protocol_match_excepted": "protocol_match_excepted",
            "setting_preference": "setting_preference",
            "ipsec": "ip_sec",
        },
    )
    result["site"] = "default"
    source = endpoint_group("src", obj)
    destination = endpoint_group("dst", obj)
    if source:
        result["source"] = source
    if destination:
        result["destination"] = destination
    state = copy_fields(
        obj,
        {
            "state_established": "established",
            "state_related": "related",
            "state_new": "new",
            "state_invalid": "invalid",
        },
    )
    if state:
        result["state"] = state
    icmp = copy_fields(obj, {"icmp_typename": "typename", "icmpv6_typename": "v6_typename"})
    if icmp:
        result["icmp"] = icmp
    return result


def policy_endpoint(value: dict[str, Any]) -> dict[str, Any]:
    fields = (
        "zone_id",
        "matching_target",
        "network_ids",
        "ips",
        "port",
        "port_matching_type",
        "client_macs",
        "regions",
        "web_domains",
        "app_category_ids",
        "app_ids",
        "iid",
        "ip_group_id",
        "port_group_id",
        "mac",
        "match_mac",
        "match_opposite_iid",
        "match_opposite_ips",
        "match_opposite_networks",
        "match_opposite_ports",
    )
    return {key: value[key] for key in fields if key in value and value[key] not in (None, "", [])}


def map_firewall_policy(obj: dict[str, Any]) -> dict[str, Any]:
    for key in ("name", "action"):
        if not obj.get(key):
            raise BootstrapError(f"firewall policy {object_id(obj)} is missing required {key}")
    result = copy_fields(
        obj,
        {
            "name": "name",
            "action": "action",
            "protocol": "protocol",
            "enabled": "enabled",
            "logging": "logging",
            "description": "description",
            "create_allow_respond": "create_allow_respond",
            "connection_state_type": "connection_state_type",
            "connection_states": "connection_states",
            "match_opposite_protocol": "match_opposite_protocol",
            "ip_version": "ip_version",
        },
    )
    result["site"] = "default"
    if obj.get("source"):
        result["source"] = policy_endpoint(obj["source"])
    if obj.get("destination"):
        result["destination"] = policy_endpoint(obj["destination"])
    return result


def map_firewall_zone(obj: dict[str, Any]) -> dict[str, Any]:
    if not obj.get("name"):
        raise BootstrapError(f"firewall zone {object_id(obj)} has no name")
    result: dict[str, Any] = {
        "name": obj["name"],
        "network_ids": obj.get("network_ids", []),
        "site": "default",
    }
    return result


def map_dns_record(obj: dict[str, Any]) -> dict[str, Any]:
    for source, target in (("key", "name"), ("record_type", "record_type"), ("value", "value")):
        if not obj.get(source):
            raise BootstrapError(f"DNS record {object_id(obj)} is missing required {source}")
    result: dict[str, Any] = {
        "name": obj["key"],
        "record_type": obj["record_type"],
        "value": obj["value"],
        "site": "default",
    }
    result.update(copy_fields(obj, {"enabled": "enabled", "port": "port", "priority": "priority", "weight": "weight"}))
    if obj.get("ttl") is not None:
        result["ttl"] = duration_seconds(obj["ttl"])
    return result


MAPPERS = {
    "unifi_client": map_client,
    "unifi_wlan": map_wlan,
    "unifi_network": map_network,
    "unifi_wan": map_wan,
    "unifi_vpn_server": map_vpn_server,
    "unifi_firewall_rule": map_firewall_rule,
    "unifi_firewall_policy": map_firewall_policy,
    "unifi_firewall_zone": map_firewall_zone,
    "unifi_dns_record": map_dns_record,
}


def import_id(kind: str, obj: dict[str, Any], site: dict[str, Any]) -> str:
    if kind == "unifi_client":
        return normalize_mac(obj.get("mac"))
    if kind == "unifi_wan":
        return str(obj["name"])
    identifier = object_id(obj)
    if kind in {"unifi_network", "unifi_firewall_policy", "unifi_vpn_server"}:
        # The tagged provider accepts site:id, not site/id.
        return f"{site['internalReference']}:{identifier}"
    return identifier


def stable_name(kind: str, obj: dict[str, Any], site: dict[str, Any]) -> str:
    if kind == "unifi_client":
        return "client_" + mac_hex(obj.get("mac"))
    short = kind.removeprefix("unifi_")
    return f"{short}_{safe_label(site['internalReference'])}_{safe_label(object_id(obj))}"


def build_desired(
    exported: dict[str, Any], network_ids: dict[str, str] | None = None
) -> dict[str, Any]:
    resources: dict[str, dict[str, Any]] = {}
    imports: list[dict[str, str]] = []
    wlan_filters: dict[str, dict[str, Any]] = {}
    for exported_site in exported["sites"]:
        site = exported_site["site"]
        for kind, objects in exported_site["resources"].items():
            if kind not in MAPPERS:
                if objects:
                    raise BootstrapError(f"no Community provider mapping for {kind}")
                continue
            for obj in objects:
                name = stable_name(kind, obj, site)
                resources.setdefault(kind, {})[name] = MAPPERS[kind](obj)
                if kind == "unifi_wlan":
                    filter_value = exported_wlan_filter(obj)
                    if filter_value is not None:
                        wlan_filters[name] = filter_value
                imports.append({"to": f"{kind}.{name}", "id": import_id(kind, obj, site)})
    return {
        "resource": resources,
        "import": imports,
        "locals": {
            "udm_se_raw": exported["raw"],
            "udm_se_networkconf": [
                obj
                for exported_site in exported["sites"]
                for obj in exported_site["legacy"]["rest/networkconf"]
            ],
            "udm_se_network_ids": network_ids or {},
            "udm_se_wlan_filters": wlan_filters,
        },
    }


def load_inventory(path: Path) -> dict[str, Any]:
    expression = f"import {nix_string(str(path))}"
    try:
        result = subprocess.run(
            ["nix", "eval", "--impure", "--json", "--expr", expression],
            capture_output=True,
            text=True,
            check=False,
        )
    except OSError as exc:
        raise BootstrapError(f"cannot execute Nix: {exc}") from exc
    if result.returncode != 0:
        raise BootstrapError("cannot evaluate decrypted inventory; sensitive output suppressed")
    try:
        inventory = json.loads(result.stdout)
    except ValueError as exc:
        raise BootstrapError("Nix returned invalid inventory JSON") from exc
    validate_inventory(inventory)
    return inventory


def validate_inventory(inventory: Any) -> None:
    if not isinstance(inventory, dict) or inventory.get("version") != 1:
        raise BootstrapError("inventory must be an attrset with version = 1")
    hosts = inventory.get("hosts")
    if not isinstance(hosts, list):
        raise BootstrapError("inventory hosts must be a list")
    for field in ("clientNames", "iotNames", "vpnClientNames"):
        values = inventory.get(field, [])
        if not isinstance(values, list) or any(not isinstance(value, str) or not value for value in values):
            raise BootstrapError(f"{field} must be a list of non-empty strings")
        if len(values) != len(set(values)):
            raise BootstrapError(f"duplicate inventory {field} entry")
    seen: dict[str, set[str]] = {"mac": set(), "ip": set(), "hostname": set()}
    for host in hosts:
        if not isinstance(host, dict) or not all(key in host for key in ("mac", "ip", "name", "hostname", "wifi")):
            raise BootstrapError("each inventory host needs mac, ip, name, hostname, and wifi")
        mac = normalize_mac(host["mac"])
        try:
            ip = ipaddress.IPv4Address(host["ip"])
        except ipaddress.AddressValueError as exc:
            raise BootstrapError(f"invalid IPv4 address for {mac}: {host['ip']!r}") from exc
        name = host["name"]
        hostname = host["hostname"]
        for field, value in (("name", name), ("hostname", hostname)):
            if not isinstance(value, str) or not value:
                raise BootstrapError(f"{field} must be a non-empty string")
        if host["wifi"] is not None and (not isinstance(host["wifi"], str) or not host["wifi"]):
            raise BootstrapError(f"invalid WiFi assignment for {mac}")
        for key, value in (
            ("mac", mac),
            ("ip", str(ip)),
            ("hostname", normalize_hostname(hostname).lower()),
        ):
            if value in seen[key]:
                raise BootstrapError(f"duplicate inventory {key}: {value}")
            seen[key].add(value)


def validate_against_export(
    inventory: dict[str, Any], exported: dict[str, Any]
) -> dict[str, str]:
    wlan_names = {
        obj.get("name")
        for site in exported["sites"]
        for obj in site["legacy"]["rest/wlanconf"]
    }
    networks = [
        obj
        for site in exported["sites"]
        for obj in site["legacy"]["rest/networkconf"]
        if supported_network(obj)
    ]
    network_ids: dict[str, str] = {}
    for host in inventory["hosts"]:
        mac = normalize_mac(host["mac"])
        if host["wifi"] is not None and host["wifi"] not in wlan_names:
            raise BootstrapError(f"inventory WiFi {host['wifi']!r} for {mac} does not exactly match an exported WLAN")
        address = ipaddress.IPv4Address(host["ip"])
        matches = []
        for network in networks:
            subnet = network.get("ip_subnet")
            if not subnet:
                continue
            try:
                if address in ipaddress.IPv4Network(subnet, strict=False):
                    matches.append(network)
            except ValueError as exc:
                raise BootstrapError(f"invalid exported network subnet {subnet!r}") from exc
        if len(matches) != 1:
            raise BootstrapError(
                f"expected exactly one non-WAN network containing {host['ip']} for {mac}; found {len(matches)}"
            )
        network_id = matches[0].get("_id") or matches[0].get("id")
        if not network_id:
            raise BootstrapError(f"matching network for {mac} has no network ID")
        network_ids[mac] = network_id
    return network_ids


def default_site(exported: dict[str, Any]) -> dict[str, Any]:
    for exported_site in exported["sites"]:
        site = exported_site["site"]
        if site["internalReference"] == "default" or site.get("name") == "default":
            return site
    raise BootstrapError("the inventory requires the default UniFi site")


def create_missing_clients(
    client: UniFiClient, exported: dict[str, Any], inventory: dict[str, Any], network_ids: dict[str, str]
) -> None:
    site = default_site(exported)
    exported_site = next(item for item in exported["sites"] if item["site"] is site)
    existing = {
        normalize_mac(obj.get("mac"))
        for obj in exported_site["legacy"]["rest/user"]
        if obj.get("mac")
    }
    for host in inventory["hosts"]:
        mac = normalize_mac(host["mac"])
        if mac in existing:
            continue
        hostname = normalize_hostname(host["hostname"])
        body = {
            "mac": mac,
            "network_id": network_ids[mac],
            "fixed_ip": host["ip"],
            "use_fixedip": True,
            "name": host["name"],
            "hostname": hostname,
            "local_dns_record": hostname,
            "local_dns_record_enabled": True,
        }
        created = client.create_client(site, body)
        exported_site["legacy"]["rest/user"].append(created)
        exported_site["resources"]["unifi_client"].append(created)
        exported["raw"]["legacy"].setdefault(site["internalReference"], exported_site["legacy"])
        existing.add(mac)


def wireless_report(exported: dict[str, Any], inventory: dict[str, Any]) -> dict[str, Any]:
    inventory_macs = {normalize_mac(host["mac"]) for host in inventory["hosts"]}
    baseline_macs: set[str] = set()
    wireless: set[str] = set()
    for exported_site in exported["sites"]:
        for obj in exported_site["legacy"]["rest/user"]:
            if obj.get("mac"):
                mac = normalize_mac(obj["mac"])
                baseline_macs.add(mac)
                if obj.get("is_wired") is False:
                    wireless.add(mac)
        for obj in exported_site.get("connected", []):
            if obj.get("type") == "WIRELESS" and obj.get("mac"):
                mac = normalize_mac(obj["mac"])
                wireless.add(mac)
                baseline_macs.add(mac)
    unmapped = sorted(wireless - inventory_macs)
    fatal = [mac for mac in unmapped if mac not in baseline_macs]
    null_wifi = [
        {"mac": normalize_mac(host["mac"]), "ip": host["ip"], "hostname": host["hostname"]}
        for host in inventory["hosts"]
        if host["wifi"] is None
    ]
    return {
        "unmapped_wireless": unmapped,
        "fatal_unmapped": fatal,
        "null_wifi": null_wifi,
    }


def command_export(args: argparse.Namespace) -> int:
    client = UniFiClient(args.url, read_api_key(args.api_key_file))
    exported = export_all(client)
    network_ids: dict[str, str] | None = None
    if args.inventory_file:
        inventory = load_inventory(args.inventory_file)
        network_ids = validate_against_export(inventory, exported)
        if not args.no_create:
            create_missing_clients(client, exported, inventory, network_ids)
    module = build_desired(exported, network_ids)
    write_private(args.output, desired_module_text(module))
    print(f"wrote encrypted-input source to {args.output} (mode 0600)")
    return 0


def command_inventory_report(args: argparse.Namespace) -> int:
    client = UniFiClient(args.url, read_api_key(args.api_key_file))
    inventory = load_inventory(args.inventory_file)
    exported = export_all(client)
    # Connected clients are a separate inventory-report input, not a desired-state resource.
    for exported_site in exported["sites"]:
        site = exported_site["site"]
        exported_site["connected"] = client.connected(site)
    validate_against_export(inventory, exported)
    report = wireless_report(exported, inventory)
    output = args.output or Path(os.environ.get("UDM_SE_REPORT_PATH", "/var/lib/udm-se/unmapped-wireless.json"))
    write_private(output, json.dumps(report, indent=2, sort_keys=True) + "\n")
    print(
        f"wrote inventory report to {output} (mode 0600): "
        f"{len(report['unmapped_wireless'])} unmapped wireless, {len(report['null_wifi'])} null-WiFi rows"
    )
    return 2 if report["fatal_unmapped"] else 0


def make_parser() -> argparse.ArgumentParser:
    parser = argparse.ArgumentParser(prog="udm-se-bootstrap")
    subparsers = parser.add_subparsers(dest="command", required=True)
    export = subparsers.add_parser("export")
    export.add_argument("--url", required=True)
    export.add_argument("--api-key-file", required=True, type=Path)
    export.add_argument("--output", required=True, type=Path)
    export.add_argument("--inventory-file", type=Path, help="also create absent mapped client records")
    export.add_argument(
        "--no-create",
        action="store_true",
        help="validate inventory and generate desired state without creating clients",
    )
    export.set_defaults(handler=command_export)
    report = subparsers.add_parser("inventory-report")
    report.add_argument("--url", required=True)
    report.add_argument("--api-key-file", required=True, type=Path)
    report.add_argument("--inventory-file", required=True, type=Path)
    report.add_argument("--output", type=Path, help=argparse.SUPPRESS)
    report.set_defaults(handler=command_inventory_report)
    return parser


def main() -> int:
    args = make_parser().parse_args()
    try:
        if args.url.startswith("https://") is False and not args.url.startswith(("http://127.0.0.1", "http://localhost", "http://[::1]")):
            raise BootstrapError("UDM URL must use HTTPS (HTTP is only allowed for loopback fixtures)")
        return args.handler(args)
    except BootstrapError as exc:
        print(f"udm-se-bootstrap: {exc}", file=sys.stderr)
        return 1
    except KeyboardInterrupt:
        return 130


if __name__ == "__main__":
    sys.exit(main())
