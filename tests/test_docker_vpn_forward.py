"""Offline Docker VPN forward CLI tests using a local firewall model."""

import contextlib
import io
import json
import os
from pathlib import Path
import shlex
import shutil
import signal
import stat
import subprocess
import sys
import tempfile
import threading
import unittest
from concurrent.futures import ThreadPoolExecutor
from types import SimpleNamespace
from unittest.mock import patch

ROOT = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(ROOT / "lib"))
from dotfiles_migrate import docker_vpn_forward


CISCO = "-j ciscovpn"
DOCKER = "-j DOCKER-USER"
MANUAL = '-i docker0 -o cscotun0 -m comment --comment "manual exception" -j ACCEPT'
BRIDGES = "-i br-+ -o cscotun0 -m comment --comment docker-vpn-forward -j ACCEPT"
DOCKER0 = BRIDGES.replace("br-+", "docker0")
BRIDGE_ROUTES = (
    "default via 192.168.1.1 dev wlan0\n"
    "192.168.129.0/24 dev br-1a2b3c proto kernel scope link src 192.168.129.1\n"
    "172.17.0.0/16 dev docker0 proto kernel scope link src 172.17.0.1\n"
)
SPLIT_ROUTES = "10.42.0.0/16 dev cscotun0 scope link\n"


class OfflineFirewall:
    def __init__(self, rules, *, bridge_routes=BRIDGE_ROUTES):
        self.rules = [shlex.split(rule) for rule in rules]
        self.bridge_routes = bridge_routes
        self.tunnel_routes = SPLIT_ROUTES
        self.mutations = []
        self.reads = 0
        self.changed = threading.Condition()
        self.on_mutation = None

    def run(self, args):
        args = list(map(str, args))
        with self.changed:
            output = self._run(args)
            self.changed.notify_all()
            return SimpleNamespace(stdout=output)

    def _run(self, args):
        if args == ["/usr/sbin/ip", "-4", "route", "show", "dev", "cscotun0"]:
            return self.tunnel_routes
        if args == ["/usr/sbin/ip", "-4", "route", "show"]:
            return self.bridge_routes + self.tunnel_routes
        if args[:2] != ["/usr/sbin/iptables", "--wait"] or args[3:4] != ["FORWARD"]:
            raise AssertionError(args)
        if args[2:] == ["-S", "FORWARD"]:
            self.reads += 1
            return "-P FORWARD DROP\n" + "".join(
                f"-A FORWARD {shlex.join(rule)}\n" for rule in self.rules
            )
        if args[2:5] == ["-I", "FORWARD", "1"]:
            self.rules.insert(0, args[5:])
        elif args[2] == "-D":
            self.rules.remove(args[4:])
        else:
            raise AssertionError(args)
        self.mutations.append(args)
        if self.on_mutation:
            self.on_mutation()
        return ""


class ReconcileAndCleanupTests(unittest.TestCase):
    def assert_split_order(self, firewall, unrelated):
        boundary = firewall.rules.index(shlex.split(CISCO))
        for rule in (BRIDGES, DOCKER0):
            tokens = shlex.split(rule)
            self.assertEqual(firewall.rules.count(tokens), 1)
            self.assertLess(firewall.rules.index(tokens), boundary)
        self.assertEqual(
            [rule for rule in firewall.rules if rule not in [shlex.split(BRIDGES), shlex.split(DOCKER0)]],
            [shlex.split(rule) for rule in unrelated],
        )

    def test_split_inserts_rules_and_leaves_ordered_state_unchanged(self):
        unrelated = [DOCKER, CISCO, MANUAL, "-j ciscovpnfw", "-j ciscovpnfinal"]
        firewall = OfflineFirewall(unrelated)
        self.assertEqual(docker_vpn_forward.main(["reconcile"], runner=firewall), 0)
        self.assert_split_order(firewall, unrelated)
        firewall.mutations.clear()
        self.assertEqual(docker_vpn_forward.main(["reconcile"], runner=firewall), 0)
        self.assertEqual(firewall.mutations, [])

    def test_split_repairs_duplicate_and_misordered_rules(self):
        firewall = OfflineFirewall([BRIDGES, CISCO, DOCKER, BRIDGES, DOCKER0, CISCO])
        self.assertEqual(docker_vpn_forward.main(["reconcile"], runner=firewall), 0)
        self.assert_split_order(firewall, [CISCO, DOCKER, CISCO])

    def test_disconnect_removes_managed_rules(self):
        firewall = OfflineFirewall([MANUAL, BRIDGES, DOCKER, DOCKER0])
        self.assertEqual(docker_vpn_forward.main(["reconcile"], runner=firewall), 0)
        self.assertEqual(firewall.rules, [shlex.split(MANUAL), shlex.split(DOCKER)])

    def test_full_tunnel_removes_managed_rules_and_does_not_reinsert(self):
        for routes, bridges in (
            ("default dev cscotun0 scope link\n", ""),
            ("0.0.0.0/1 dev cscotun0\n128.0.0.0/1 dev cscotun0\n", ""),
            ("192.168.129.0/24 dev cscotun0\n", BRIDGE_ROUTES),
            ("172.16.0.0/12 dev cscotun0\n", BRIDGE_ROUTES),
            ("192.168.129.45 dev cscotun0\n", BRIDGE_ROUTES),
        ):
            with self.subTest(routes=routes):
                firewall = OfflineFirewall([BRIDGES, DOCKER0, CISCO, MANUAL], bridge_routes=bridges)
                firewall.tunnel_routes = routes
                self.assertEqual(docker_vpn_forward.main(["reconcile"], runner=firewall), 0)
                self.assertEqual(firewall.rules, [shlex.split(CISCO), shlex.split(MANUAL)])
                firewall.mutations.clear()
                self.assertEqual(docker_vpn_forward.main(["reconcile"], runner=firewall), 0)
                self.assertEqual(firewall.mutations, [])

    def test_one_split_default_half_without_bridge_overlap_is_not_full_tunnel(self):
        firewall = OfflineFirewall([CISCO, DOCKER], bridge_routes="")
        firewall.tunnel_routes = "128.0.0.0/1 dev cscotun0\n"
        self.assertEqual(docker_vpn_forward.main(["reconcile"], runner=firewall), 0)
        self.assert_split_order(firewall, [CISCO, DOCKER])

    def test_cleanup_removes_only_exact_comment_tag_regardless_of_rule_shape(self):
        other_tag = BRIDGES.replace("docker-vpn-forward", '"docker-vpn-forward example"')
        older_rule = BRIDGES.replace("br-+", "br-1a2b3c")
        firewall = OfflineFirewall([BRIDGES, CISCO, older_rule, MANUAL, BRIDGES, DOCKER0, other_tag])
        self.assertEqual(docker_vpn_forward.main(["cleanup"], runner=firewall), 0)
        self.assertEqual(firewall.rules, [shlex.split(rule) for rule in (CISCO, MANUAL, other_tag)])
        firewall.mutations.clear()
        self.assertEqual(docker_vpn_forward.main(["cleanup"], runner=firewall), 0)
        self.assertEqual(firewall.mutations, [])


class LoopbackMonitors:
    nft = ("/usr/sbin/nft", "monitor", "rules")
    ip = ("/usr/sbin/ip", "-4", "monitor", "route")

    def __init__(self):
        self.children = {}

    def start(self, command):
        command = tuple(command)
        if command not in (self.nft, self.ip) or command in self.children:
            raise AssertionError(command)
        child = subprocess.Popen(
            ["cat"], stdin=subprocess.PIPE, stdout=subprocess.PIPE, bufsize=0,
        )
        self.children[command] = child
        return child

    def send(self, command, line):
        self.children[command].stdin.write(line)

    def close(self):
        for child in self.children.values():
            if child.poll() is None:
                child.kill()
            child.wait()
            child.stdin.close()
            child.stdout.close()


class WatchLoopTests(unittest.TestCase):
    def wait_for(self, firewall, predicate):
        with firewall.changed:
            self.assertTrue(firewall.changed.wait_for(predicate, timeout=3), "Firewall did not converge")

    def assert_no_more_reads(self, firewall, reads):
        with firewall.changed:
            self.assertFalse(firewall.changed.wait_for(lambda: firewall.reads > reads, timeout=0.3))

    def run_watch(self, firewall, drive, *, heartbeat=30, child_exit=False, monitors=None):
        monitors = monitors if monitors is not None else LoopbackMonitors()
        self.addCleanup(monitors.close)
        returned = threading.Event()

        def drive_and_stop():
            try:
                drive(monitors)
            finally:
                if not (child_exit and returned.wait(timeout=3)):
                    os.kill(os.getpid(), signal.SIGTERM)

        # If the CLI returns early, a late test SIGTERM must not kill the test runner.
        previous = signal.signal(signal.SIGTERM, lambda *_: None)
        errors = io.StringIO()
        try:
            with ThreadPoolExecutor(max_workers=1) as driver:
                finished = driver.submit(drive_and_stop)
                try:
                    with contextlib.redirect_stderr(errors):
                        status = docker_vpn_forward.main(
                            ["watch", "--heartbeat", str(heartbeat)], runner=firewall,
                            monitor_stream_factory=monitors.start,
                        )
                finally:
                    returned.set()
                finished.result()
        finally:
            signal.signal(signal.SIGTERM, previous)

        self.assertEqual(set(monitors.children), {monitors.nft, monitors.ip})
        for child in monitors.children.values():
            self.assertIsNotNone(child.poll(), "A monitor was left running after watch exited")
        if child_exit:
            self.assertNotEqual(status, 0)
        else:
            self.assertEqual(status, 0, errors.getvalue())

    def move_cisco_to_front(self, firewall):
        with firewall.changed:
            cisco = shlex.split(CISCO)
            firewall.rules.remove(cisco)
            firewall.rules.insert(0, cisco)
            return firewall.reads

    def ordered(self, firewall):
        cisco = shlex.split(CISCO)
        return all(shlex.split(rule) in firewall.rules[:firewall.rules.index(cisco)] for rule in (BRIDGES, DOCKER0))

    def test_startup_and_firewall_and_route_events_repair_drift(self):
        firewall = OfflineFirewall([CISCO, DOCKER])

        def drive(monitors):
            self.wait_for(firewall, lambda: self.ordered(firewall))
            for command, event in (
                (monitors.nft, b"add rule ip filter FORWARD jump ciscovpn\n"),
                (monitors.nft, b"delete rule ip filter ciscovpn handle 42\n"),
                (monitors.nft, b"flush table ip filter\n"),
                (monitors.ip, b"Deleted 10.42.0.0/16 dev cscotun0\n"),
                (monitors.ip, b"default via 192.168.1.1 dev wlan0\n"),
                (monitors.ip, b"172.17.0.0/16 dev docker0 proto kernel scope link\n"),
                (monitors.ip, b"192.168.129.0/24 dev br-1a2b3c proto kernel scope link\n"),
            ):
                self.move_cisco_to_front(firewall)
                monitors.send(command, event)
                self.wait_for(firewall, lambda: self.ordered(firewall))

        self.run_watch(firewall, drive)
        self.assertEqual(firewall.rules, [shlex.split(CISCO), shlex.split(DOCKER)])

    def test_tunnel_route_events_remove_and_restore_forwarding_as_posture_changes(self):
        firewall = OfflineFirewall([CISCO, DOCKER])

        def drive(monitors):
            self.wait_for(firewall, lambda: self.ordered(firewall))
            default_route = "default dev cscotun0 scope link\n"
            with firewall.changed:
                firewall.tunnel_routes += default_route
            monitors.send(monitors.ip, default_route.encode())
            self.wait_for(firewall, lambda: firewall.rules == [shlex.split(CISCO), shlex.split(DOCKER)])
            with firewall.changed:
                firewall.tunnel_routes = SPLIT_ROUTES
            monitors.send(monitors.ip, ("Deleted " + default_route).encode())
            self.wait_for(firewall, lambda: self.ordered(firewall))

        self.run_watch(firewall, drive)

    def test_irrelevant_events_do_not_reconcile_and_partial_lines_wait(self):
        firewall = OfflineFirewall([BRIDGES, DOCKER0, CISCO])

        def drive(monitors):
            self.wait_for(firewall, lambda: firewall.reads >= 1)
            reads = self.move_cisco_to_front(firewall)
            monitors.send(monitors.nft, b"add rule ip filter OUTPUT accept\n")
            monitors.send(monitors.ip, b"192.168.1.0/24 dev wlan0 proto kernel\n")
            monitors.send(monitors.ip, b"172.22.0.0/16 dev docker0-backup proto kernel\n")
            self.assert_no_more_reads(firewall, reads)
            self.assertEqual(firewall.mutations, [])
            monitors.send(monitors.nft, b"add rule ip filter FORWARD")
            self.assert_no_more_reads(firewall, reads)
            monitors.send(monitors.nft, b" jump ciscovpn\n")
            self.wait_for(firewall, lambda: self.ordered(firewall))

        self.run_watch(firewall, drive)

    def test_burst_of_self_emitted_events_does_not_loop(self):
        firewall = OfflineFirewall([CISCO])
        monitors = LoopbackMonitors()
        firewall.on_mutation = lambda: monitors.send(
            monitors.nft, b'add rule ip filter FORWARD accept comment "docker-vpn-forward"\n',
        )

        def drive(_):
            self.wait_for(firewall, lambda: self.ordered(firewall) and firewall.reads >= 2)
            self.assert_no_more_reads(firewall, 2)
            self.assertEqual(len(firewall.mutations), 2)
            firewall.on_mutation = None

        self.run_watch(firewall, drive, monitors=monitors)

    def test_heartbeat_repairs_quiet_drift(self):
        firewall = OfflineFirewall([BRIDGES, DOCKER0, CISCO])

        def drive(_):
            self.wait_for(firewall, lambda: firewall.reads >= 1)
            self.move_cisco_to_front(firewall)
            self.wait_for(firewall, lambda: self.ordered(firewall))

        self.run_watch(firewall, drive, heartbeat=0.15)

    def test_monitor_child_exit_stops_sibling_and_returns_failure(self):
        for failed in (LoopbackMonitors.nft, LoopbackMonitors.ip):
            with self.subTest(failed=failed):
                firewall = OfflineFirewall([CISCO])

                def drive(monitors):
                    self.wait_for(firewall, lambda: self.ordered(firewall))
                    monitors.children[failed].stdin.close()

                self.run_watch(firewall, drive, child_exit=True)


class CliLauncherTests(unittest.TestCase):
    def test_executable_exposes_commands_and_preserves_usage_errors_without_bytecode(self):
        with tempfile.TemporaryDirectory() as directory:
            checkout = Path(directory)
            launcher = Path("bin/docker-vpn-forward")
            (checkout / "bin").mkdir()
            shutil.copy2(ROOT / launcher, checkout / launcher)
            package = checkout / "lib/dotfiles_migrate"
            shutil.copytree(ROOT / "lib/dotfiles_migrate", package, ignore=shutil.ignore_patterns("*.pyc"))
            env = os.environ.copy()
            env.pop("PYTHONDONTWRITEBYTECODE", None)
            env.pop("PYTHONPYCACHEPREFIX", None)

            for command in ("reconcile", "cleanup", "watch", "install", "uninstall", "status"):
                with self.subTest(command=command):
                    result = subprocess.run(
                        [launcher, command, "--help"], cwd=checkout, env=env,
                        capture_output=True, text=True, timeout=5,
                    )
                    self.assertEqual(result.returncode, 0, result.stderr)
            invalid = subprocess.run(
                [launcher, "invalid"], cwd=checkout, env=env, capture_output=True, text=True, timeout=5,
            )
            self.assertNotEqual(invalid.returncode, 0)
            self.assertEqual(list(package.rglob("*.pyc")), [])


class OfflineHost(OfflineFirewall):
    unit_name = "docker-vpn-forward.service"

    def __init__(self, system_root):
        super().__init__([CISCO])
        self.system_root = system_root
        self.unit = system_root / "etc/systemd/system" / self.unit_name
        self.loaded = False
        self.active = False
        self.enabled = False
        self.systemctl_actions = []
        self.tunnel_present = True

    def _run(self, args):
        if args == ["/usr/sbin/ip", "-j", "link", "show"]:
            devices = [{"ifname": "wlan0"}]
            if self.tunnel_present:
                devices.append({"ifname": "cscotun0"})
            return json.dumps(devices)
        if args == ["/usr/bin/systemctl", "show", "--property=LoadState,ActiveState,UnitFileState", self.unit_name]:
            if not self.loaded:
                raise subprocess.CalledProcessError(1, args, output="LoadState=not-found\nActiveState=inactive\n")
            return ("LoadState=loaded\n"
                    f"ActiveState={'active' if self.active else 'inactive'}\n"
                    f"UnitFileState={'enabled' if self.enabled else 'disabled'}\n")
        if args[:1] != ["/usr/bin/sudo"]:
            return super()._run(args)
        tool, *params = args[1:]
        if tool == "/usr/bin/install":
            mode, owner, group = (params[params.index(flag) + 1] for flag in ("-m", "-o", "-g"))
            if (owner, group) != ("root", "root"):
                raise AssertionError(args)
            target = self.host_path(params[-1])
            if "-d" in params:
                subprocess.run([tool, "-d", "-m", mode, target], check=True)
            else:
                shutil.copyfile(params[-2], target)
                target.chmod(int(mode, 8))
        elif tool == "/usr/bin/systemctl":
            self.systemctl_actions.append(params)
            if params == ["daemon-reload"]:
                self.loaded = self.unit.is_file()
            elif params == ["enable", "--now", self.unit_name] and self.loaded:
                self.enabled = self.active = True
            elif params == ["disable", "--now", self.unit_name] and self.loaded:
                self.enabled = self.active = False
            else:
                raise subprocess.CalledProcessError(1, args, stderr="Unit could not be changed")
        elif tool == "/usr/bin/rm" and params[:2] == ["-f", "--"]:
            if self.active:
                raise AssertionError("Cannot remove files while the service is active")
            for path in params[2:]:
                self.host_path(path).unlink(missing_ok=True)
        else:
            raise AssertionError(args)
        return ""

    def host_path(self, path):
        target = Path(path)
        if self.system_root not in target.parents:
            raise AssertionError(f"Path is outside the fixture: {target}")
        return target


class InstallFixture(unittest.TestCase):
    def setUp(self):
        self.system = Path(self.enterContext(tempfile.TemporaryDirectory()))
        self.helper = self.system / "usr/local/sbin/docker-vpn-forward"
        self.unit = self.system / "etc/systemd/system/docker-vpn-forward.service"
        self.host = OfflineHost(self.system)

    def invoke(self, *args):
        output, errors = io.StringIO(), io.StringIO()
        with contextlib.redirect_stdout(output), contextlib.redirect_stderr(errors):
            code = docker_vpn_forward.main(args, runner=self.host, system_root=self.system)
        return code, json.loads(output.getvalue()) if code == 0 else errors.getvalue()

    def install(self):
        with patch.object(docker_vpn_forward, "ROOT_UID", os.getuid()):
            code, result = self.invoke("install", "--execute", "--confirm")
        self.assertEqual(code, 0, result)


class InstallStatusTests(InstallFixture):
    def make_trusted_parents(self, path):
        for parent in reversed(path.parents):
            if self.system in parent.parents:
                parent.mkdir(exist_ok=True)
                parent.chmod(0o755)

    def test_mutation_commands_default_to_json_preview(self):
        for command in ("install", "uninstall"):
            for flags in ((), ("--execute",), ("--confirm",), ("--execute", "--confirm", "--dry-run")):
                with self.subTest(command=command, flags=flags):
                    code, plan = self.invoke(command, *flags)
                    self.assertEqual(code, 0, plan)
                    self.assertFalse(plan["execute"])
                    self.assertEqual({item["path"] for item in plan["files"]},
                                     {str(self.helper), str(self.unit)})
                    self.assertTrue(plan["systemctl"])
                    self.assertEqual(list(self.system.iterdir()), [])
                    self.assertFalse(self.host.systemctl_actions)

    def test_install_then_uninstall_changes_files_and_service_state(self):
        self.install()
        self.assertTrue(self.host.loaded and self.host.active and self.host.enabled)
        files = {path: stat.S_IMODE(path.stat().st_mode) for path in self.system.rglob("*") if path.is_file()}
        self.assertEqual(files, {self.helper: 0o755, self.unit: 0o644})
        unit_text = self.unit.read_text()
        self.assertIn("ReadWritePaths=/run\n", unit_text)
        self.assertNotIn("/run/xtables.lock", unit_text)

        with patch.object(docker_vpn_forward, "ROOT_UID", os.getuid()):
            for active in (True, False):
                with self.subTest(active=active):
                    self.host.active = active
                    code, plan = self.invoke("uninstall", "--execute", "--confirm")
                    self.assertEqual(code, 0, plan)
                    self.assertFalse(self.helper.exists() or self.unit.exists())
                    self.assertFalse(self.host.loaded or self.host.active or self.host.enabled)
                    if active:
                        self.install()
            code, plan = self.invoke("uninstall", "--execute", "--confirm")
            self.assertEqual(code, 0, plan)
            self.assertEqual(self.host.systemctl_actions[-1], ["daemon-reload"])

    def test_install_rejects_target_and_parent_symlinks_before_any_placement(self):
        for path in (self.unit.parent.parent, self.unit.parent, self.unit):
            with self.subTest(path=path):
                target = self.system / "untouched"
                self.make_trusted_parents(path)
                path.symlink_to(target)
                with patch.object(docker_vpn_forward, "ROOT_UID", os.getuid()):
                    code, message = self.invoke("install", "--execute", "--confirm")
                self.assertNotEqual(code, 0)
                self.assertIn(str(path), message)
                self.assertFalse(self.helper.exists() or target.exists())
                self.assertTrue(path.is_symlink())
                self.assertFalse(self.host.systemctl_actions)
                path.unlink()

    def test_install_rejects_non_root_owned_paths(self):
        self.make_trusted_parents(self.unit)
        self.unit.write_text("keep me")
        self.unit.chmod(0o644)
        for path in (self.unit, self.unit.parent, self.system):
            with self.subTest(path=path):
                real_lstat = Path.lstat

                def lstat(item):
                    info = real_lstat(item)
                    if item == path:
                        return SimpleNamespace(st_uid=os.getuid() + 1, st_mode=info.st_mode)
                    return info

                with patch.object(docker_vpn_forward, "ROOT_UID", os.getuid()), patch.object(Path, "lstat", lstat):
                    code, message = self.invoke("install", "--execute", "--confirm")
                self.assertNotEqual(code, 0)
                self.assertIn(str(path), message)
                self.assertFalse(self.helper.exists())
                self.assertEqual(self.unit.read_text(), "keep me")
                self.assertFalse(self.host.systemctl_actions)


    def test_status_reports_route_mode_service_state_and_drift_without_iptables(self):
        code, report = self.invoke("status")
        self.assertEqual(code, 0, report)
        self.assertEqual(report["service"]["load_state"], "not-found")
        self.assertFalse(report["helper"]["exists"] or report["unit"]["exists"])

        self.install()
        code, report = self.invoke("status")
        self.assertEqual(code, 0, report)
        self.assertEqual(report["service"], {"load_state": "loaded", "active_state": "active", "unit_file_state": "enabled"})
        self.assertEqual(report["tunnel"], {"present": True, "mode": "split-tunnel"})
        for name in ("helper", "unit"):
            self.assertTrue(report[name]["exists"])
            self.assertTrue(report[name]["matches"])

        self.unit.write_bytes(self.unit.read_bytes() + b"\n")
        self.host.tunnel_routes = "192.168.129.45 dev cscotun0\n"
        code, report = self.invoke("status")
        self.assertEqual(code, 0, report)
        self.assertTrue(report["unit"]["exists"])
        self.assertFalse(report["unit"]["matches"])
        self.assertTrue(report["helper"]["matches"])
        self.assertEqual(report["tunnel"]["mode"], "full-tunnel")

        self.host.tunnel_present = False
        self.host.tunnel_routes = ""
        code, report = self.invoke("status")
        self.assertEqual(code, 0, report)
        self.assertEqual(report["tunnel"], {"present": False, "mode": "disconnected"})
        self.assertEqual(self.host.reads, 0)

    def test_check_iptables_reports_order_without_changing_rules(self):
        for rules, ordered, cisco_line, managed_lines in (
            ([MANUAL, BRIDGES, DOCKER0, CISCO], True, 4, [2, 3]),
            ([CISCO, BRIDGES, DOCKER0], False, 1, [2, 3]),
            ([BRIDGES, DOCKER0, BRIDGES, CISCO], False, 4, [1, 2, 3]),
            ([BRIDGES, DOCKER0], False, None, [1, 2]),
        ):
            with self.subTest(rules=rules):
                self.host.rules = [shlex.split(rule) for rule in rules]
                code, report = self.invoke("status", "--check-iptables")
                self.assertEqual(code, 0, report)
                self.assertEqual(report["forward"], {
                    "cisco_jump_line": cisco_line, "managed_lines": managed_lines, "ordered": ordered,
                })
                self.assertEqual(self.host.rules, [shlex.split(rule) for rule in rules])
                self.assertFalse(self.host.mutations)


class StandaloneSnapshotInvariantTests(InstallFixture):
    def test_installed_helper_executes_without_checkout_or_environment(self):
        self.install()
        cwd = self.enterContext(tempfile.TemporaryDirectory())
        for interpreter in ([], ["/usr/bin/python3", "-I"]):
            with self.subTest(interpreter=interpreter):
                result = subprocess.run(
                    [*interpreter, self.helper, "install"], cwd=cwd, env={},
                    capture_output=True, text=True, timeout=5,
                )
                self.assertEqual(result.returncode, 0, result.stderr)
                self.assertFalse(json.loads(result.stdout)["execute"])
