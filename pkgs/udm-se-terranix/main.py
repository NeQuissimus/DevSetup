#!/usr/bin/env python3
"""Runtime OpenTofu driver for the encrypted UDM SE desired state."""

from __future__ import annotations

import argparse
import json
import os
from pathlib import Path
import re
import subprocess
import sys
from urllib.parse import urlparse


class UdmError(RuntimeError):
    pass


def nix_string(value: str) -> str:
    """Quote a string for a Nix expression without interpolating Terraform refs."""
    return json.dumps(value, ensure_ascii=False).replace("${", "\\${")


def read_secret(path: Path) -> str:
    try:
        value = path.read_text(encoding="utf-8").rstrip("\r\n")
    except OSError as exc:
        raise UdmError(f"cannot read secret file {path}: {exc.strerror or exc}") from exc
    if not value:
        raise UdmError(f"secret file {path} is empty")
    return value


def validate_url(value: str) -> None:
    parsed = urlparse(value)
    loopback = parsed.hostname in {"localhost", "127.0.0.1", "::1"}
    if parsed.scheme != "https" and not (parsed.scheme == "http" and loopback):
        raise UdmError("UDM URL must use HTTPS (HTTP is only allowed for loopback fixtures)")
    if not parsed.netloc:
        raise UdmError("UDM URL has no host")


def tofu_version(binary: str) -> tuple[int, ...]:
    try:
        result = subprocess.run(
            [binary, "version", "-json"], capture_output=True, text=True, check=False
        )
        if result.returncode == 0:
            data = json.loads(result.stdout)
            raw = data.get("terraform_version") or data.get("tofu_version") or ""
        else:
            raw = ""
        if not raw:
            result = subprocess.run([binary, "version"], capture_output=True, text=True, check=False)
            match = re.search(r"v?(\d+\.\d+\.\d+)", result.stdout + result.stderr)
            raw = match.group(1) if match else ""
    except (OSError, ValueError) as exc:
        raise UdmError(f"cannot determine OpenTofu version: {exc}") from exc
    match = re.match(r"(\d+)\.(\d+)(?:\.(\d+))?", raw)
    if not match:
        raise UdmError("cannot parse OpenTofu version")
    return tuple(int(part or 0) for part in match.groups())


def evaluate_configuration(
    *, module: Path, flake: str, desired: Path, inventory: Path, state_path: Path
) -> dict:
    if not module.is_file():
        raise UdmError(f"Terranix module is missing: {module}")
    expression = f"""
let
  terranix = builtins.getFlake {nix_string(flake)};
in
terranix.lib.evalTerranixConfiguration {{
  system = "x86_64-linux";
  modules = [ {module} ];
  extraArgs = {{
    desired = {nix_string(str(desired))};
    inventory = import {nix_string(str(inventory))};
    statePath = {nix_string(str(state_path))};
  }};
}}
"""
    nix = os.environ.get("UDM_SE_NIX", "nix")
    try:
        result = subprocess.run(
            [nix, "eval", "--impure", "--json", "--expr", expression],
            capture_output=True,
            text=True,
            check=False,
        )
    except OSError as exc:
        raise UdmError(f"cannot execute Nix: {exc}") from exc
    if result.returncode != 0:
        # Nix errors can contain imported values. Do not echo them: desired state
        # includes WiFi passphrases and other sensitive fields.
        raise UdmError(f"Nix evaluation failed with exit status {result.returncode}; sensitive output suppressed")
    try:
        evaluated = json.loads(result.stdout)
        config = evaluated["config"]
    except (ValueError, KeyError, TypeError) as exc:
        raise UdmError("Nix returned an invalid Terranix configuration") from exc
    if not isinstance(config, dict):
        raise UdmError("Terranix configuration is not an attribute set")
    return config


def write_private(path: Path, content: str) -> None:
    flags = os.O_WRONLY | os.O_CREAT | os.O_TRUNC
    fd = os.open(path, flags, 0o600)
    with os.fdopen(fd, "w", encoding="utf-8") as handle:
        os.fchmod(handle.fileno(), 0o600)
        handle.write(content)


def filter_imports(imports: list[dict], targets: set[str]) -> list[dict]:
    """Return only imports whose original OpenTofu address is targeted."""
    if not targets:
        return list(imports)
    return [entry for entry in imports if entry.get("to") in targets]


def common_parser() -> argparse.ArgumentParser:
    parser = argparse.ArgumentParser(add_help=False)
    parser.add_argument("--url", required=True)
    parser.add_argument("--api-key-file", required=True, type=Path)
    parser.add_argument("--inventory-file", required=True, type=Path)
    parser.add_argument("--desired-file", required=True, type=Path)
    parser.add_argument("--state-key-file", required=True, type=Path)
    return parser


def make_parser() -> argparse.ArgumentParser:
    parser = argparse.ArgumentParser(prog="udm-se-terranix")
    subparsers = parser.add_subparsers(dest="command", required=True)
    common = common_parser()
    for name in ("init", "plan", "apply"):
        sub = subparsers.add_parser(name, parents=[common])
        if name == "plan":
            sub.add_argument(
                "--target",
                action="append",
                default=[],
                metavar="ADDRESS",
                help="limit planning and imports to an OpenTofu resource address (repeatable)",
            )
        if name == "apply":
            sub.add_argument("--approve", action="store_true", help="approve applying the saved plan")
    return parser


def run_command(args: argparse.Namespace) -> int:
    validate_url(args.url)
    if args.command == "apply" and not args.approve:
        raise UdmError("apply requires explicit --approve after reviewing the saved plan")

    workdir = Path(os.environ.get("UDM_SE_WORKDIR", "/var/lib/udm-se"))
    workdir.mkdir(parents=True, exist_ok=True, mode=0o700)
    os.chmod(workdir, 0o700)
    state_path = workdir / "terraform.tfstate"
    plan_path = workdir / "plan.tfplan"
    config_path = workdir / "config.tf.json"

    api_key = read_secret(args.api_key_file)
    state_passphrase = read_secret(args.state_key_file)
    binary = os.environ.get("UDM_SE_TOFU", "tofu")
    if tofu_version(binary) < (1, 11, 0):
        raise UdmError("OpenTofu 1.11 or newer is required for write-only attributes and encryption")

    module = Path(
        os.environ.get(
            "UDM_SE_TERRANIX_MODULE",
            str(Path(__file__).resolve().parents[2] / "terranix" / "udm-se.nix"),
        )
    )
    flake = os.environ.get("UDM_SE_TERRANIX_FLAKE", "github:terranix/terranix/2.9.0")
    config = evaluate_configuration(
        module=module,
        flake=flake,
        desired=args.desired_file,
        inventory=args.inventory_file,
        state_path=state_path,
    )
    targets = getattr(args, "target", []) or []
    target_set = set(targets)
    original_imports = config.get("import", [])
    if args.command == "plan":
        config["import"] = filter_imports(original_imports, target_set)
    write_private(config_path, json.dumps(config, separators=(",", ":")))

    env = os.environ.copy()
    env.update(
        {
            "TF_VAR_udm_url": args.url,
            "TF_VAR_udm_api_key": api_key,
            "TF_VAR_udm_state_passphrase": state_passphrase,
            "TF_IN_AUTOMATION": "1",
        }
    )
    tofu = [binary, f"-chdir={workdir}"]

    def run(arguments: list[str]) -> int:
        try:
            return subprocess.run(tofu + arguments, env=env, check=False).returncode
        except OSError as exc:
            raise UdmError(f"cannot execute OpenTofu: {exc}") from exc

    def run_captured(arguments: list[str]) -> subprocess.CompletedProcess[str]:
        try:
            return subprocess.run(
                tofu + arguments, env=env, capture_output=True, text=True, check=False
            )
        except OSError as exc:
            raise UdmError(f"cannot execute OpenTofu: {exc}") from exc

    def ensure_imports() -> None:
        existing: set[str] = set()
        if state_path.exists():
            listed = run_captured(["state", "list"])
            if listed.returncode != 0:
                raise UdmError("cannot read OpenTofu state; sensitive output suppressed")
            existing = set(listed.stdout.splitlines())
        for entry in filter_imports(original_imports, target_set):
            address = entry.get("to")
            identifier = entry.get("id")
            if not isinstance(address, str) or not isinstance(identifier, (str, int)):
                raise UdmError("invalid import block in generated configuration")
            if address in existing:
                continue
            imported = run_captured(["import", "-input=false", address, str(identifier)])
            if imported.returncode != 0:
                # Import errors can contain MACs and other inventory values.
                raise UdmError(
                    f"OpenTofu import failed for {address.split('.')[0]} resource; sensitive output suppressed"
                )
            existing.add(address)

    try:
        if args.command == "plan":
            plan_path.unlink(missing_ok=True)
        init_status = run(["init", "-input=false"])
        if init_status != 0:
            return 1
        if args.command in {"init", "plan"}:
            ensure_imports()
        if args.command == "init":
            return 0
        if args.command == "plan":
            plan_arguments = ["plan", "-detailed-exitcode", f"-out={plan_path}"]
            plan_arguments.extend(f"-target={target}" for target in targets)
            status = run(plan_arguments)
            if plan_path.exists():
                os.chmod(plan_path, 0o600)
            return status
        if not plan_path.is_file():
            raise UdmError(f"saved plan is missing: {plan_path}; run plan first")
        status = run(["apply", "-input=false", str(plan_path)])
        if state_path.exists():
            os.chmod(state_path, 0o600)
        return status
    finally:
        # The evaluated config contains plaintext secrets and MAC inventory.
        config_path.unlink(missing_ok=True)


def main() -> int:
    args = make_parser().parse_args()
    try:
        return run_command(args)
    except UdmError as exc:
        print(f"udm-se-terranix: {exc}", file=sys.stderr)
        return 1
    except KeyboardInterrupt:
        return 130


if __name__ == "__main__":
    sys.exit(main())
