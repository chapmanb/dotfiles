"""Keep Docker bridge forwarding rules in sync with Cisco VPN posture."""

import argparse
from contextlib import contextmanager, ExitStack
from hashlib import sha256
from io import BytesIO
import json
from ipaddress import IPv4Network
import math
import os
from pathlib import Path
import pkgutil
import re
import selectors
import shlex
import signal
import stat
import subprocess
import sys
import tempfile
import time
from zipfile import ZipFile, ZipInfo

from .runner import CommandRunner


IPTABLES = "/usr/sbin/iptables"
NFT = "/usr/sbin/nft"
IP = "/usr/sbin/ip"
SYSTEMCTL = "/usr/bin/systemctl"
SUDO = "/usr/bin/sudo"
INSTALL = "/usr/bin/install"
RM = "/usr/bin/rm"
ROOT_UID = 0
TUNNEL = "cscotun0"
TAG = "docker-vpn-forward"
UNIT = f"{TAG}.service"
HELPER_PATH = f"/usr/local/sbin/{TAG}"
UNIT_PATH = f"/etc/systemd/system/{UNIT}"
INSTALL_FILES = ((HELPER_PATH, "0755"), (UNIT_PATH, "0644"))
INSTALL_SYSTEMCTL = (("daemon-reload",), ("enable", "--now", UNIT))
UNINSTALL_SYSTEMCTL = (("disable", "--now", UNIT), ("daemon-reload",))
BRIDGE = "docker0"
BRIDGE_PREFIX = "br-"
MANAGED_RULES = tuple(
    ("-i", bridge, "-o", TUNNEL, "-m", "comment", "--comment", TAG, "-j", "ACCEPT")
    for bridge in (f"{BRIDGE_PREFIX}+", BRIDGE)
)
DEFAULT_ROUTE = IPv4Network("0.0.0.0/0")
SPLIT_DEFAULT = {IPv4Network("0.0.0.0/1"), IPv4Network("128.0.0.0/1")}
ROUTE_TYPES = {
    "unicast", "local", "broadcast", "multicast", "throw", "unreachable", "prohibit", "blackhole", "nat",
}
HEARTBEAT_SECONDS = 30
DEBOUNCE_SECONDS = 0.1
MONITORS = (
    ((NFT, "monitor", "rules"), re.compile(
        rb"(?:^|\s)(?:FORWARD|ciscovpn(?:fw|final)?)(?=\s|$)"
        rb"|^(?:flush|delete) (?:table|chain) ip filter(?=\s|$)|^flush ruleset(?=\s|$)"
    )),
    ((IP, "-4", "monitor", "route"), re.compile(rb"(?:^|\s)(?:cscotun0|default|docker0|br-\S*)(?=\s|$)")),
)


def _iptables(runner, *args):
    return runner.run([IPTABLES, "--wait", *args]).stdout


def forward_rules(runner):
    rules = _iptables(runner, "-S", "FORWARD")
    return [tuple(shlex.split(line)[2:]) for line in rules.splitlines() if line.startswith("-A FORWARD ")]


def _has_option(rule, option, value):
    return (option, value) in zip(rule, rule[1:])


def is_managed(rule):
    return _has_option(rule, "--comment", TAG)


def cisco_jump_index(rules):
    return next((index for index, rule in enumerate(rules) if _has_option(rule, "-j", "ciscovpn")), None)


def _destination(fields):
    if fields and fields[0] in ROUTE_TYPES:
        fields = fields[1:]
    if not fields:
        return None
    if fields[0] == "default":
        return DEFAULT_ROUTE
    try:
        return IPv4Network(fields[0], strict=False)
    except ValueError:
        return None


def _bridge_networks(routes):
    for line in routes.splitlines():
        fields = line.split()
        if any(
            key == "dev" and (dev == BRIDGE or dev.startswith(BRIDGE_PREFIX))
            for key, dev in zip(fields, fields[1:])
        ):
            network = _destination(fields)
            if network is not None and network != DEFAULT_ROUTE:
                yield network


def _tunnel_networks(runner):
    routes = runner.run([IP, "-4", "route", "show", "dev", TUNNEL]).stdout
    return {_destination(line.split()) for line in routes.splitlines()} - {None}


def _full_tunnel_routes(runner, tunnel_networks):
    if DEFAULT_ROUTE in tunnel_networks or SPLIT_DEFAULT <= tunnel_networks:
        return True
    routes = runner.run([IP, "-4", "route", "show"]).stdout
    return any(
        bridge.overlaps(tunnel) for bridge in _bridge_networks(routes) for tunnel in tunnel_networks
    )


def full_tunnel(runner):
    return _full_tunnel_routes(runner, _tunnel_networks(runner))


def _delete_rule(runner, rule):
    # Delete by specification so changes to unrelated line numbers cannot delete another rule.
    _iptables(runner, "-D", "FORWARD", *rule)


def cleanup(runner):
    for rule in forward_rules(runner):
        if is_managed(rule):
            _delete_rule(runner, rule)


def reconcile(runner):
    rules = forward_rules(runner)
    boundary = cisco_jump_index(rules)
    keep = set()
    if boundary is not None and not full_tunnel(runner):
        keep = {rule for rule in MANAGED_RULES if rules.count(rule) == 1 and rule in rules[:boundary]}
        wanted = MANAGED_RULES
    else:
        wanted = ()

    for rule in rules:
        if is_managed(rule) and rule not in keep:
            _delete_rule(runner, rule)
    for rule in reversed(wanted):
        if rule not in keep:
            _iptables(runner, "-I", "FORWARD", "1", *rule)


def _start_monitor(command):
    return subprocess.Popen(command, stdin=subprocess.DEVNULL, stdout=subprocess.PIPE, bufsize=0)


def _stop_monitor(process):
    try:
        process.terminate()
        try:
            process.wait(timeout=2)
        except subprocess.TimeoutExpired:
            process.kill()
            process.wait()
    finally:
        process.stdout.close()


class MonitorExited(RuntimeError):
    pass


class _MonitorStream:
    def __init__(self, command, stream, relevant):
        self.command = command
        self.stream = stream
        self.relevant = relevant
        self.partial = b""

    def read_events(self):
        chunk = os.read(self.stream.fileno(), 65536)
        if not chunk:
            raise MonitorExited(f"Monitor exited unexpectedly: {shlex.join(self.command)}")
        *lines, self.partial = (self.partial + chunk).split(b"\n")
        return any(self.relevant.search(line) for line in lines)


@contextmanager
def _shutdown_signal(selector):
    read_end, write_end = os.pipe2(os.O_NONBLOCK | os.O_CLOEXEC)
    stopping = False

    def stop(signum, frame):
        nonlocal stopping
        if not stopping:
            stopping = True
            os.write(write_end, b"\0")

    try:
        with ExitStack() as restore:
            selector.register(read_end, selectors.EVENT_READ)
            restore.callback(selector.unregister, read_end)
            for signum in (signal.SIGTERM, signal.SIGINT):
                restore.callback(signal.signal, signum, signal.signal(signum, stop))
            yield lambda: stopping
    finally:
        os.close(write_end)
        os.close(read_end)


def _watch_events(runner, selector, stopping, heartbeat):
    reconcile(runner)
    heartbeat_at = time.monotonic() + heartbeat
    event_at = math.inf
    while not stopping():
        now = time.monotonic()
        deadline = min(heartbeat_at, event_at)
        if now >= deadline:
            reconcile(runner)
            heartbeat_at = time.monotonic() + heartbeat
            event_at = math.inf
            continue
        for key, _ in selector.select(deadline - now):
            if stopping():
                return
            if key.data and key.data.read_events():
                event_at = time.monotonic() + DEBOUNCE_SECONDS


def watch(runner, monitor_stream_factory, heartbeat):
    with selectors.DefaultSelector() as selector, _shutdown_signal(selector) as stopping:
        try:
            with ExitStack() as monitors:
                for command, relevant in MONITORS:
                    process = monitor_stream_factory(command)
                    monitors.callback(_stop_monitor, process)
                    stream = _MonitorStream(command, process.stdout, relevant)
                    selector.register(stream.stream, selectors.EVENT_READ, stream)
                    monitors.callback(selector.unregister, stream.stream)
                if not stopping():
                    _watch_events(runner, selector, stopping, heartbeat)
        except MonitorExited:
            if not stopping():
                raise
        finally:
            if stopping():
                cleanup(runner)


def _heartbeat_seconds(value):
    seconds = float(value)
    if not math.isfinite(seconds) or seconds <= 0:
        raise argparse.ArgumentTypeError("heartbeat must be a finite positive number of seconds")
    return seconds


def _installation_plan(command, system_root, execute):
    installing = command == "install"
    return {
        "action": command,
        "execute": execute,
        "files": [
            {"path": str(system_root / path.lstrip("/")), "mode": mode, "owner": "root:root"}
            if installing else {"path": str(system_root / path.lstrip("/"))}
            for path, mode in INSTALL_FILES
        ],
        "systemctl": INSTALL_SYSTEMCTL if installing else UNINSTALL_SYSTEMCTL,
    }


def render_helper():
    """Render a reproducible zipapp using only the runtime modules."""
    archive = BytesIO(b"#!/usr/bin/python3 -I\n")
    with ZipFile(archive, "a") as bundle:
        bundle.writestr(ZipInfo("__main__.py"),
                        "from dotfiles_migrate.docker_vpn_forward import main\nraise SystemExit(main())\n")
        for module in ("__init__.py", "docker_vpn_forward.py", "runner.py"):
            bundle.writestr(ZipInfo(f"dotfiles_migrate/{module}"), pkgutil.get_data(__package__, module))
    return archive.getvalue()


def render_unit():
    return f"""[Unit]
Description=Reconcile Docker bridge forwarding for Cisco VPN
After=network.target

[Service]
Type=simple
Environment=PATH=/usr/sbin:/usr/bin:/sbin:/bin
UMask=0077
# Create the shared iptables lock before applying the read-only mount namespace.
ExecStartPre=+/usr/bin/touch /run/xtables.lock
ReadWritePaths=/run/xtables.lock
ExecStart={HELPER_PATH} watch
ExecStopPost={HELPER_PATH} cleanup
Restart=always
RestartSec=2s
NoNewPrivileges=yes
ProtectHome=yes
ProtectSystem=strict
PrivateTmp=yes
CapabilityBoundingSet=CAP_NET_ADMIN CAP_NET_RAW
AmbientCapabilities=CAP_NET_ADMIN CAP_NET_RAW

[Install]
WantedBy=multi-user.target
""".encode("utf-8")


def _check_root_path(path, kind):
    try:
        info = path.lstat()
    except FileNotFoundError:
        return False
    if not kind(info.st_mode) or info.st_uid != ROOT_UID or info.st_mode & 0o022:
        raise ValueError(f"Refusing unsafe installation path: {path}")
    return True


def _check_destinations(system_root, destinations):
    missing_parents = set()
    if not _check_root_path(system_root, stat.S_ISDIR):
        raise ValueError(f"Installation root does not exist: {system_root}")
    for path in destinations:
        for parent in reversed(path.parents):
            if system_root in parent.parents and not _check_root_path(parent, stat.S_ISDIR):
                missing_parents.add(parent)
        _check_root_path(path, stat.S_ISREG)
    return missing_parents


def _install(runner, paths, missing_parents):
    contents = (render_helper(), render_unit())
    with tempfile.TemporaryDirectory(prefix=f"{TAG}-install-") as temporary:
        for parent in sorted(missing_parents):
            runner.run([SUDO, INSTALL, "-d", "-o", "root", "-g", "root", "-m", "0755", parent])
        for path, content, (_, mode) in zip(paths, contents, INSTALL_FILES):
            source = Path(temporary) / path.name
            source.write_bytes(content)
            runner.run([SUDO, INSTALL, "-T", "-o", "root", "-g", "root", "-m", mode, source, path])
    for action in INSTALL_SYSTEMCTL:
        runner.run([SUDO, SYSTEMCTL, *action])


def _service_properties(runner):
    try:
        output = runner.run([SYSTEMCTL, "show", "--property=LoadState,ActiveState,UnitFileState", UNIT]).stdout
    except subprocess.CalledProcessError as error:
        # systemctl may return a failure status for an absent unit along with its properties.
        if "LoadState=not-found" not in (error.stdout or "").splitlines():
            raise
        output = error.stdout
    return dict(line.split("=", 1) for line in output.splitlines() if "=" in line)


def _uninstall(runner, paths):
    disable, reload = UNINSTALL_SYSTEMCTL
    try:
        runner.run([SUDO, SYSTEMCTL, *disable])
    except subprocess.CalledProcessError:
        service = _service_properties(runner)
        if service.get("LoadState") != "not-found" or service.get("ActiveState") != "inactive":
            raise
    runner.run([SUDO, RM, "-f", "--", *paths])
    runner.run([SUDO, SYSTEMCTL, *reload])


def _run_setup(args, runner, system_root):
    execute = args.execute and args.confirm and not args.dry_run
    if execute:
        paths = [system_root / path.lstrip("/") for path, _ in INSTALL_FILES]
        missing_parents = _check_destinations(system_root, paths)
        if args.command == "install":
            _install(runner, paths, missing_parents)
        else:
            _uninstall(runner, paths)
    print(json.dumps(_installation_plan(args.command, system_root, execute), indent=2))


def _error_message(error):
    return (getattr(error, "stderr", None) or "").strip() or str(error)


def _service_status(runner):
    try:
        properties = _service_properties(runner)
    except (OSError, subprocess.CalledProcessError) as error:
        return {"error": _error_message(error)}
    return {"load_state": properties.get("LoadState"), "active_state": properties.get("ActiveState"),
            "unit_file_state": properties.get("UnitFileState")}


def _tunnel_status(runner):
    try:
        links = json.loads(runner.run([IP, "-j", "link", "show"]).stdout)
        present = any(link.get("ifname") == TUNNEL for link in links)
        networks = _tunnel_networks(runner) if present else set()
        if not networks:
            mode = "disconnected"
        elif _full_tunnel_routes(runner, networks):
            mode = "full-tunnel"
        else:
            mode = "split-tunnel"
        return {"present": present, "mode": mode}
    except (OSError, subprocess.CalledProcessError, ValueError) as error:
        return {"error": _error_message(error)}


def _snapshot_status(path, expected):
    result = {"path": str(path), "exists": False, "matches": False, "expected_sha256": sha256(expected).hexdigest()}
    try:
        info = path.lstat()
        result["exists"] = True
        if not stat.S_ISREG(info.st_mode):
            return {**result, "error": "Not a regular file"}
        result["installed_sha256"] = sha256(path.read_bytes()).hexdigest()
        result["matches"] = result["installed_sha256"] == result["expected_sha256"]
    except FileNotFoundError:
        pass
    except OSError as error:
        result["error"] = str(error)
    return result


def _forward_status(runner):
    rules = forward_rules(runner)
    boundary = cisco_jump_index(rules)
    indexes = [index for index, rule in enumerate(rules) if is_managed(rule)]
    ordered = (boundary is not None and len(indexes) == len(MANAGED_RULES)
               and all(index < boundary for index in indexes)
               and {rules[index] for index in indexes} == set(MANAGED_RULES))
    return {"cisco_jump_line": None if boundary is None else boundary + 1,
            "managed_lines": [index + 1 for index in indexes], "ordered": ordered}


def _report_status(runner, system_root, check_iptables):
    report = {
        "service": _service_status(runner),
        "tunnel": _tunnel_status(runner),
        "helper": _snapshot_status(system_root / HELPER_PATH.lstrip("/"), render_helper()),
        "unit": _snapshot_status(system_root / UNIT_PATH.lstrip("/"), render_unit()),
    }
    if check_iptables:
        report["forward"] = _forward_status(runner)
    print(json.dumps(report, indent=2))


def main(argv=None, runner=None, system_root=Path("/"), monitor_stream_factory=None):
    """Run the CLI with injectable command execution and monitor processes.

    The monitor factory takes a command and returns a Popen-compatible child
    with piped binary stdout. Installation paths are relative to system_root.
    """
    parser = argparse.ArgumentParser(prog=TAG, description=__doc__)
    commands = parser.add_subparsers(dest="command", required=True)
    commands.add_parser("reconcile", help="Reconcile managed FORWARD rules once")
    commands.add_parser("cleanup", help="Remove managed FORWARD rules")
    watcher = commands.add_parser("watch", help="Reconcile on firewall and route changes")
    watcher.add_argument("--heartbeat", type=_heartbeat_seconds, default=HEARTBEAT_SECONDS, metavar="SECONDS")
    for command, help_text in (("install", "Install and enable the system service"),
                               ("uninstall", "Disable and remove the system service")):
        setup = commands.add_parser(command, help=help_text, allow_abbrev=False)
        setup.add_argument("--execute", action="store_true")
        setup.add_argument("--confirm", action="store_true")
        setup.add_argument("--dry-run", action="store_true")
    status = commands.add_parser("status", help="Report service, tunnel and snapshot state")
    status.add_argument("--check-iptables", action="store_true", help="Also read FORWARD rule ordering with root privileges")
    args = parser.parse_args(argv)
    system_root = Path(system_root).absolute()
    runner = runner if runner is not None else CommandRunner()
    try:
        if args.command == "reconcile":
            reconcile(runner)
        elif args.command == "cleanup":
            cleanup(runner)
        elif args.command == "watch":
            watch(runner, monitor_stream_factory or _start_monitor, args.heartbeat)
        elif args.command == "status":
            _report_status(runner, system_root, args.check_iptables)
        else:
            _run_setup(args, runner, system_root)
    except subprocess.CalledProcessError as error:
        print(f"{TAG}: {_error_message(error)}", file=sys.stderr)
        return error.returncode if error.returncode > 0 else 1
    except (OSError, MonitorExited, ValueError) as error:
        print(f"{TAG}: {error}", file=sys.stderr)
        return 1
    return 0
