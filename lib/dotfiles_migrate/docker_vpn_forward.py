"""Keep Docker bridge firewall and policy routing in sync with Cisco VPN posture."""

import argparse
from collections import Counter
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
POLICY_TABLE = "219"
POLICY_PRIORITY = 5000
BRIDGE_MATCHES = (f"{BRIDGE_PREFIX}+", BRIDGE)
MANAGED_CHAINS = {
    chain: tuple(
        (*interfaces, "-m", "comment", "--comment", TAG, "-j", "ACCEPT")
        for interfaces in bridge_interfaces
    )
    for chain, bridge_interfaces in {
        "INPUT": [("-i", bridge) for bridge in BRIDGE_MATCHES],
        "OUTPUT": [("-o", bridge) for bridge in BRIDGE_MATCHES],
        "FORWARD": [("-i", bridge, "-o", TUNNEL) for bridge in BRIDGE_MATCHES],
    }.items()
}
DEFAULT_ROUTE = IPv4Network("0.0.0.0/0")
SPLIT_DEFAULT = {IPv4Network("0.0.0.0/1"), IPv4Network("128.0.0.0/1")}
HEARTBEAT_SECONDS = 30
DEBOUNCE_SECONDS = 0.1
MONITORS = (
    ((NFT, "monitor", "rules"), re.compile(
        rb"(?:^|\s)(?:INPUT|OUTPUT|FORWARD|ciscovpn\S*)(?=\s|$)"
        rb"|^(?:flush|delete) (?:table|chain) ip filter(?=\s|$)|^flush ruleset(?=\s|$)"
    )),
    ((IP, "-4", "monitor", "route", "rule"), re.compile(
        rb"(?:^|\s|\[(?:ROUTE|RULE)\])(?:cscotun0|default|docker0|br-\S*|5000:|lookup\s+219)(?=\s|$)"
    )),
)


def _iptables(runner, *args):
    return runner.run([IPTABLES, "--wait", *args]).stdout


def _chain_rules(runner, chain):
    rules = _iptables(runner, "-S", chain)
    return [tuple(shlex.split(line)[2:]) for line in rules.splitlines() if line.startswith(f"-A {chain} ")]


def _has_option(rule, option, value):
    return (option, value) in zip(rule, rule[1:])


def is_managed(rule):
    return _has_option(rule, "--comment", TAG)


def cisco_jump_index(rules):
    return next((index for index, rule in enumerate(rules) if _has_option(rule, "-j", "ciscovpn")), None)


def _ip(runner, *args):
    return runner.run([IP, "-4", *args]).stdout


def _absent_fib_table(error):
    return error.returncode == 2 and "FIB table does not exist" in (error.stderr or "")


def _routes(runner, table):
    try:
        return json.loads(_ip(runner, "-j", "route", "show", "table", table))
    except subprocess.CalledProcessError as error:
        if table == POLICY_TABLE and _absent_fib_table(error):
            return []
        raise


def _destination(route):
    dst = route.get("dst", "")
    if dst == "default":
        return DEFAULT_ROUTE
    try:
        return IPv4Network(dst, strict=False)
    except ValueError:
        return None


def _bridge_routes(routes):
    bridges = []
    for route in routes:
        dev = route.get("dev", "")
        if not (dev == BRIDGE or dev.startswith(BRIDGE_PREFIX)):
            continue
        if (route.get("type", "unicast") != "unicast" or route.get("scope") != "link"
                or any(key in route for key in ("gateway", "via", "nexthops", "nhid"))
                or "linkdown" in route.get("flags", ())):
            continue
        network = _destination(route)
        if network is None or network == DEFAULT_ROUTE:
            continue
        bridge = {"dst": route["dst"], "dev": dev, "scope": "link"}
        if source := route.get("prefsrc", route.get("src")):
            bridge["prefsrc"] = source
        bridges.append(bridge)
    return bridges


def _tunnel_networks(routes):
    return {_destination(route) for route in routes if route.get("dev") == TUNNEL} - {None}


def _full_tunnel_routes(tunnel_networks, bridges):
    if DEFAULT_ROUTE in tunnel_networks or SPLIT_DEFAULT <= tunnel_networks:
        return True
    return any(
        tunnel.subnet_of(bridge) for bridge in map(_destination, bridges) for tunnel in tunnel_networks
    )


def _managed_policy_rules(runner):
    return [rule for rule in json.loads(_ip(runner, "-j", "rule", "show"))
            if rule.get("priority") == POLICY_PRIORITY and str(rule.get("table")) == POLICY_TABLE]


def _plain_policy_rule(rule):
    selectors = rule.keys() - {"priority", "src", "table", "protocol", "flags"}
    return rule.get("src") == "all" and not selectors and not rule.get("flags")


def _route_args(route):
    kind = route.get("type", "unicast")
    args = [kind] if kind != "unicast" else []
    args.append(route["dst"])
    for key, option in (("gateway", "via"), ("dev", "dev"), ("scope", "scope"), ("tos", "tos"),
                        ("metric", "metric"), ("nhid", "nhid")):
        if route.get(key):
            args.extend((option, str(route[key])))
    if source := route.get("prefsrc", route.get("src")):
        args.extend(("src", source))
    return tuple(args)


def _policy_route_key(route):
    if "via" in route or "nexthops" in route:
        return None
    return _route_args(route)


def _sync_bridge_routes(runner, routes, desired):
    missing = dict.fromkeys(map(_route_args, desired))
    for route in routes:
        key = _policy_route_key(route)
        if key in missing:
            del missing[key]
        else:
            _ip(runner, "route", "del", *_route_args(route), "table", POLICY_TABLE)
    for args in missing:
        _ip(runner, "route", "replace", *args, "table", POLICY_TABLE)


def _sync_policy_routes(runner, desired):
    rules = _managed_policy_rules(runner)
    routes = _routes(runner, POLICY_TABLE)
    rule_args = ("pref", POLICY_PRIORITY, "lookup", POLICY_TABLE)
    if not desired:
        for _ in rules:
            _ip(runner, "rule", "del", *rule_args)
        if routes:
            try:
                _ip(runner, "route", "flush", "table", POLICY_TABLE)
            except subprocess.CalledProcessError as error:
                if not _absent_fib_table(error):
                    raise
        return

    _sync_bridge_routes(runner, routes, desired)
    # Deletion by priority and table cannot select which matching rule is removed first.
    retained = 1 if rules and all(map(_plain_policy_rule, rules)) else 0
    for _ in rules[retained:]:
        _ip(runner, "rule", "del", *rule_args)
    if not retained:
        _ip(runner, "rule", "add", *rule_args)


def _sync_chain(runner, chain, rules, wanted):
    boundary = cisco_jump_index(rules)
    keep = {rule for rule in wanted if rules.count(rule) == 1 and rule in rules[:boundary]}
    for rule in rules:
        if is_managed(rule) and rule not in keep:
            # Delete by specification so concurrent changes to line numbers cannot remove another rule.
            _iptables(runner, "-D", chain, *rule)
    for rule in reversed(wanted):
        if rule not in keep:
            _iptables(runner, "-I", chain, "1", *rule)


def cleanup(runner):
    for chain in MANAGED_CHAINS:
        _sync_chain(runner, chain, _chain_rules(runner, chain), ())
    _sync_policy_routes(runner, [])


def reconcile(runner):
    forward = _chain_rules(runner, "FORWARD")
    if cisco_jump_index(forward) is None:
        wanted_chains, desired_routes = (), []
    else:
        routes = _routes(runner, "main")
        bridges = _bridge_routes(routes)
        if _full_tunnel_routes(_tunnel_networks(routes), bridges):
            wanted_chains, desired_routes = MANAGED_CHAINS, bridges
        else:
            wanted_chains, desired_routes = ("FORWARD",), []

    _sync_policy_routes(runner, desired_routes)
    for chain in MANAGED_CHAINS:
        rules = forward if chain == "FORWARD" else _chain_rules(runner, chain)
        wanted = MANAGED_CHAINS[chain] if chain in wanted_chains else ()
        _sync_chain(runner, chain, rules, wanted)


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
Description=Reconcile Docker bridge routing and firewall rules for Cisco VPN
After=network.target

[Service]
Type=simple
Environment=PATH=/usr/sbin:/usr/bin:/sbin:/bin
UMask=0077
ReadWritePaths=/run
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


def _tunnel_status(runner, mode):
    try:
        links = json.loads(runner.run([IP, "-j", "link", "show"]).stdout)
    except (OSError, subprocess.CalledProcessError, ValueError) as error:
        return {"error": _error_message(error)}
    return {"present": any(link.get("ifname") == TUNNEL for link in links), "mode": mode}


def _normalized_policy_route(route):
    normalized = {key: value for key, value in route.items() if key not in {"table", "protocol", "src"}}
    if not normalized.get("flags"):
        normalized.pop("flags", None)
    if normalized.get("type") == "unicast":
        del normalized["type"]
    if source := route.get("prefsrc", route.get("src")):
        normalized["prefsrc"] = source
    return normalized


def _routing_status(runner, expected):
    rules = _managed_policy_rules(runner)
    routes = _routes(runner, POLICY_TABLE)
    if expected:
        rule_matches = len(rules) == 1 and _plain_policy_rule(rules[0])
    else:
        rule_matches = not rules
    routes_match = Counter(map(_policy_route_key, routes)) == Counter(map(_route_args, expected))
    return {"rule_present": bool(rules), "routes": [_normalized_policy_route(route) for route in routes],
            "expected_routes": expected, "converged": rule_matches and routes_match}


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


def _chain_status(rules, wanted):
    boundary = cisco_jump_index(rules)
    managed = [(index, rule) for index, rule in enumerate(rules) if is_managed(rule)]
    ordered = (Counter(rule for _, rule in managed) == Counter(wanted)
               and (boundary is None or all(index < boundary for index, _ in managed)))
    return {"cisco_jump_line": None if boundary is None else boundary + 1,
            "managed_lines": [index + 1 for index, _ in managed], "ordered": ordered}


def _firewall_status(runner, full_tunnel):
    forward = _chain_rules(runner, "FORWARD")
    connected = cisco_jump_index(forward) is not None
    reports = {}
    for chain, rules in MANAGED_CHAINS.items():
        wanted = rules if connected and (full_tunnel or chain == "FORWARD") else ()
        current = forward if chain == "FORWARD" else _chain_rules(runner, chain)
        reports[chain.lower()] = _chain_status(current, wanted)
    reports["ordered"] = all(chain["ordered"] for chain in reports.values())
    return reports


def _network_status(runner, check_iptables):
    routing = {"table": int(POLICY_TABLE), "priority": POLICY_PRIORITY, "converged": False}
    try:
        main_routes = _routes(runner, "main")
    except (OSError, subprocess.CalledProcessError, ValueError) as error:
        if check_iptables:
            raise
        message = _error_message(error)
        return {"tunnel": {"error": message}, "routing": {**routing, "error": message}}

    bridges = _bridge_routes(main_routes)
    networks = _tunnel_networks(main_routes)
    full_tunnel = _full_tunnel_routes(networks, bridges)
    if full_tunnel:
        mode = "full-tunnel"
    elif networks:
        mode = "split-tunnel"
    else:
        mode = "disconnected"
    expected = bridges if full_tunnel else []
    try:
        routing.update(_routing_status(runner, expected))
    except (OSError, subprocess.CalledProcessError, ValueError) as error:
        routing.update(expected_routes=expected, error=_error_message(error))

    report = {"tunnel": _tunnel_status(runner, mode), "routing": routing}
    if check_iptables:
        report["firewall"] = _firewall_status(runner, full_tunnel)
        report["forward"] = report["firewall"]["forward"]
    return report


def _report_status(runner, system_root, check_iptables):
    report = {
        "service": _service_status(runner),
        **_network_status(runner, check_iptables),
        "helper": _snapshot_status(system_root / HELPER_PATH.lstrip("/"), render_helper()),
        "unit": _snapshot_status(system_root / UNIT_PATH.lstrip("/"), render_unit()),
    }
    print(json.dumps(report, indent=2))


def main(argv=None, runner=None, system_root=Path("/"), monitor_stream_factory=None):
    """Run the CLI with injectable command execution and monitor processes.

    The monitor factory takes a command and returns a Popen-compatible child
    with piped binary stdout. Installation paths are relative to system_root.
    """
    parser = argparse.ArgumentParser(prog=TAG, description=__doc__)
    commands = parser.add_subparsers(dest="command", required=True)
    commands.add_parser("reconcile", help="Reconcile managed firewall rules and policy routing once")
    commands.add_parser("cleanup", help="Remove managed firewall rules and policy routing")
    watcher = commands.add_parser("watch", help="Reconcile on firewall and policy routing changes")
    watcher.add_argument("--heartbeat", type=_heartbeat_seconds, default=HEARTBEAT_SECONDS, metavar="SECONDS")
    for command, help_text in (("install", "Install and enable the system service"),
                               ("uninstall", "Disable and remove the system service")):
        setup = commands.add_parser(command, help=help_text, allow_abbrev=False)
        setup.add_argument("--execute", action="store_true")
        setup.add_argument("--confirm", action="store_true")
        setup.add_argument("--dry-run", action="store_true")
    status = commands.add_parser("status", help="Report service, tunnel, policy-routing and snapshot state")
    status.add_argument("--check-iptables", action="store_true", help="Also check firewall rule ordering with root privileges")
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
