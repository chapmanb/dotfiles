"""Offline Docker VPN CLI tests using a local firewall and routing model."""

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
CHAIN_RULES = {
    "INPUT": [rule.replace(" -o cscotun0", "") for rule in (BRIDGES, DOCKER0)],
    "OUTPUT": [rule.replace(" -o cscotun0", "").replace("-i ", "-o ") for rule in (BRIDGES, DOCKER0)],
    "FORWARD": [BRIDGES, DOCKER0],
}
DOCKER_LINKS = [
    {"dst": "192.168.129.0/24", "dev": "br-1a2b3c", "scope": "link", "prefsrc": "192.168.129.1"},
    {"dst": "172.17.0.0/16", "dev": "docker0", "scope": "link", "prefsrc": "172.17.0.1"},
]
BRIDGE_ROUTES = (
    {"dst": "default", "gateway": "192.168.1.1", "dev": "wlan0"},
    {"dst": "192.168.1.0/24", "dev": "wlan0", "scope": "link"},
    {"dst": "default", "dev": "docker0", "scope": "link"},
    {"dst": "172.18.0.0/16", "gateway": "172.17.0.2", "dev": "docker0", "scope": "link"},
    {"dst": "172.19.0.0/16", "type": "blackhole", "dev": "br-1a2b3c", "scope": "link"},
    {"dst": "172.20.0.0/16", "dev": "br-unused", "scope": "link", "flags": ["linkdown"]},
    *({**route, "protocol": "kernel", "flags": []} for route in DOCKER_LINKS),
)
SPLIT_ROUTES = [{"dst": "10.42.0.0/16", "dev": "cscotun0", "scope": "link"}]
FULL_ROUTES = [{"dst": "default", "dev": "cscotun0", "scope": "link"}]
POLICY_RULE = {"priority": 5000, "src": "all", "table": "219"}
MAIN_RULE = {"priority": 32766, "src": "all", "table": "main"}


class OfflineFirewall:
    def __init__(self, rules, *, bridge_routes=BRIDGE_ROUTES):
        self.chains = {chain: [] for chain in CHAIN_RULES}
        self.rules = [shlex.split(rule) for rule in rules]
        self.bridge_routes = [route.copy() for route in bridge_routes]
        self.tunnel_routes = SPLIT_ROUTES.copy()
        self.policy_routes = []
        self.policy_rules = [MAIN_RULE.copy()]
        self.flush_error = None
        self.policy_show_error = None
        self.mutations = []
        self.reads = 0
        self.changed = threading.Condition()
        self.on_mutation = None

    @property
    def rules(self):
        return self.chains["FORWARD"]

    @rules.setter
    def rules(self, rules):
        self.chains["FORWARD"] = rules

    def run(self, args):
        args = list(map(str, args))
        with self.changed:
            output = self._run(args)
            self.changed.notify_all()
            return SimpleNamespace(stdout=output)

    def _run(self, args):
        if args[:2] == ["/usr/sbin/ip", "-4"]:
            return self._run_ip(args)
        if args[:2] == ["/usr/sbin/iptables", "--wait"]:
            action, chain, *rule = args[2:]
            rules = self.chains[chain]
            if action == "-S":
                if chain == "FORWARD":
                    self.reads += 1
                return f"-P {chain} DROP\n" + "".join(f"-A {chain} {shlex.join(rule)}\n" for rule in rules)
            if action == "-I" and rule[0] == "1":
                rules.insert(0, rule[1:])
            elif action == "-D":
                rules.remove(rule)
            else:
                raise AssertionError(args)
            return self._mutated(args)
        raise AssertionError(args)

    def _run_ip(self, args):
        command = args[2:]
        if command == ["-j", "route", "show", "table", "main"]:
            return json.dumps(self.bridge_routes + self.tunnel_routes)
        if command == ["-j", "route", "show", "table", "219"]:
            if self.policy_show_error:
                raise subprocess.CalledProcessError(2, args, stderr=self.policy_show_error)
            if not self.policy_routes:
                raise subprocess.CalledProcessError(2, args, stderr="Error: ipv4: FIB table does not exist.\n")
            return json.dumps(self.policy_routes)
        if command == ["-j", "rule", "show"]:
            return json.dumps(self.policy_rules)
        if command == ["route", "flush", "table", "219"]:
            if self.flush_error:
                if "FIB table does not exist" in self.flush_error:
                    self.policy_routes.clear()
                raise subprocess.CalledProcessError(2, args, stderr=self.flush_error)
            self.policy_routes.clear()
        elif command[:1] == ["route"] and command[-2:] == ["table", "219"]:
            action, *spec = command[1:-2]
            kind = {"type": spec.pop(0)} if spec[0] == "blackhole" else {}
            dst, *options = spec
            route = {"dst": dst, **kind, **dict(zip(options[::2], options[1::2]))}
            if "src" in route:
                route["prefsrc"] = route.pop("src")
            if "via" in route:
                route["gateway"] = route.pop("via")
            if "metric" in route:
                route["metric"] = int(route["metric"])
            if action == "replace":
                self.policy_routes[:] = [current for current in self.policy_routes
                                         if (current["dst"], current.get("metric", 0))
                                         != (dst, route.get("metric", 0))]
                self.policy_routes.append(route)
            elif action == "del":
                self.policy_routes.remove(next(current for current in self.policy_routes
                                               if route.items() <= current.items()))
            else:
                raise AssertionError(args)
        elif command[:1] == ["rule"] and command[2:] == ["pref", "5000", "lookup", "219"]:
            if command[1] == "add":
                self.policy_rules.insert(0, POLICY_RULE.copy())
            elif command[1] == "del":
                self.policy_rules.remove(next(rule for rule in self.policy_rules
                                              if rule["priority"] == 5000 and rule["table"] == "219"))
            else:
                raise AssertionError(args)
        else:
            raise AssertionError(args)
        return self._mutated(args)

    def _mutated(self, args):
        self.mutations.append(args)
        if self.on_mutation:
            self.on_mutation(args)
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

    def test_one_split_default_half_without_bridge_overlap_is_not_full_tunnel(self):
        firewall = OfflineFirewall([CISCO, DOCKER], bridge_routes=[])
        firewall.tunnel_routes = [{"dst": "128.0.0.0/1", "dev": "cscotun0"}]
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


def full_tunnel_firewall():
    firewall = OfflineFirewall([CISCO, DOCKER, MANUAL])
    firewall.chains["INPUT"] = [shlex.split(CISCO), shlex.split(MANUAL.replace(" -o cscotun0", ""))]
    firewall.chains["OUTPUT"] = [shlex.split(CISCO)]
    firewall.tunnel_routes = FULL_ROUTES.copy()
    return firewall


def chain_converged(firewall, chain, wanted):
    rules = firewall.chains[chain]
    cisco = shlex.split(CISCO)
    boundary = rules.index(cisco) if cisco in rules else len(rules)
    managed = [rule for rule in rules if "docker-vpn-forward" in rule]
    return sorted(managed) == sorted(map(shlex.split, wanted)) and all(
        rules.index(rule) < boundary for rule in managed
    )


class FullTunnelReconcileTests(unittest.TestCase):
    def invoke(self, firewall, command="reconcile"):
        self.assertEqual(docker_vpn_forward.main([command], runner=firewall), 0)

    def assert_full_firewall(self, firewall):
        for chain, wanted in CHAIN_RULES.items():
            self.assertTrue(chain_converged(firewall, chain, wanted), (chain, firewall.chains[chain]))

    def test_full_tunnel_carves_out_only_active_bridge_links_and_is_idempotent(self):
        for destinations in (("default",), ("0.0.0.0/1", "128.0.0.0/1"),
                             ("192.168.129.0/24",), ("192.168.129.45",)):
            with self.subTest(destinations=destinations):
                firewall = full_tunnel_firewall()
                firewall.tunnel_routes = [{"dst": dst, "dev": "cscotun0"} for dst in destinations]
                unrelated = {chain: rules.copy() for chain, rules in firewall.chains.items()}
                main_routes = (firewall.bridge_routes + firewall.tunnel_routes).copy()

                self.invoke(firewall)

                self.assertCountEqual(firewall.policy_routes, DOCKER_LINKS)
                self.assertCountEqual(firewall.policy_rules, [MAIN_RULE, POLICY_RULE])
                policy_changes = [args[2:4] for args in firewall.mutations if args[0] == "/usr/sbin/ip"]
                self.assertEqual(policy_changes, [["route", "replace"], ["route", "replace"], ["rule", "add"]])
                self.assert_full_firewall(firewall)
                for chain, rules in unrelated.items():
                    self.assertEqual([rule for rule in firewall.chains[chain] if "docker-vpn-forward" not in rule], rules)
                self.assertEqual(firewall.bridge_routes + firewall.tunnel_routes, main_routes)

                firewall.mutations.clear()
                self.invoke(firewall)
                self.assertEqual(firewall.mutations, [])

    def test_bridge_add_change_and_removal_sync_only_the_carve_out(self):
        firewall = full_tunnel_firewall()
        self.invoke(firewall)
        new_bridge = {"dst": "172.24.0.0/16", "dev": "br-new", "scope": "link"}
        firewall.bridge_routes.append(new_bridge)
        self.invoke(firewall)
        self.assertCountEqual(firewall.policy_routes, [*DOCKER_LINKS, new_bridge])

        changed_bridge = {**new_bridge, "dst": "172.25.0.0/16", "src": "172.25.0.1"}
        changed_docker = {**DOCKER_LINKS[1], "prefsrc": "172.17.0.2"}
        firewall.bridge_routes = [changed_bridge, changed_docker]
        firewall.mutations.clear()
        self.invoke(firewall)
        expected_bridge = {key: value for key, value in changed_bridge.items() if key != "src"}
        expected_bridge["prefsrc"] = changed_bridge["src"]
        self.assertCountEqual(firewall.policy_routes, [expected_bridge, changed_docker])
        self.assertCountEqual(firewall.policy_rules, [MAIN_RULE, POLICY_RULE])
        self.assertTrue(all(args[2] == "route" for args in firewall.mutations))

        firewall.bridge_routes.clear()
        self.invoke(firewall)
        self.assertEqual(firewall.policy_routes, [])
        self.assertEqual(firewall.policy_rules, [MAIN_RULE])
        self.assert_full_firewall(firewall)

    def test_policy_table_drift_prunes_nondocker_and_mismatched_routes(self):
        firewall = full_tunnel_firewall()
        firewall.policy_rules.insert(0, POLICY_RULE.copy())
        bridge, docker = DOCKER_LINKS
        firewall.policy_routes = [
            bridge, {**bridge, "metric": 20}, {**docker, "gateway": "172.17.0.2"},
            {"dst": "default", "dev": "wlan0", "gateway": "192.168.1.1"},
            {"dst": "192.168.1.0/24", "type": "blackhole"},
        ]

        self.invoke(firewall)

        self.assertCountEqual(firewall.policy_routes, DOCKER_LINKS)
        self.assertCountEqual(firewall.policy_rules, [MAIN_RULE, POLICY_RULE])
        self.assertFalse(any(args[2:5] == ["route", "del", bridge["dst"]] and "metric" not in args
                             for args in firewall.mutations))

    def test_broader_tunnel_prefix_stays_split_and_downgrade_removes_full_state(self):
        firewall = full_tunnel_firewall()
        split_routes = [{"dst": "172.16.0.0/12", "dev": "cscotun0"}]
        firewall.tunnel_routes = split_routes
        self.invoke(firewall)
        self.assert_split_firewall(firewall)
        self.assertFalse(any(args[0] == "/usr/sbin/ip" for args in firewall.mutations))

        firewall.tunnel_routes = FULL_ROUTES.copy()
        self.invoke(firewall)
        self.assert_full_firewall(firewall)
        firewall.mutations.clear()
        firewall.tunnel_routes = split_routes
        self.invoke(firewall)
        self.assert_split_firewall(firewall)
        policy_changes = [args[2:4] for args in firewall.mutations if args[0] == "/usr/sbin/ip"]
        self.assertEqual(policy_changes, [["rule", "del"], ["route", "flush"]])
        self.assertFalse(any(args[3] == "FORWARD" for args in firewall.mutations))

    def assert_split_firewall(self, firewall):
        for chain in ("INPUT", "OUTPUT", "FORWARD"):
            wanted = CHAIN_RULES[chain] if chain == "FORWARD" else []
            self.assertTrue(chain_converged(firewall, chain, wanted))
        self.assertEqual(firewall.policy_routes, [])
        self.assertEqual(firewall.policy_rules, [MAIN_RULE])

    def test_rule_repair_deduplicates_and_replaces_selector_rules_only_in_owned_slot(self):
        for managed in ([POLICY_RULE, POLICY_RULE], [{**POLICY_RULE, "fwmark": "0x7"}, POLICY_RULE]):
            with self.subTest(managed=managed):
                firewall = full_tunnel_firewall()
                firewall.policy_routes = DOCKER_LINKS.copy()
                unrelated = [{**POLICY_RULE, "table": "220"}, {**POLICY_RULE, "priority": 5001}, MAIN_RULE]
                firewall.policy_rules = [*unrelated, *managed]
                self.invoke(firewall)
                self.assertCountEqual(firewall.policy_rules, [*unrelated, POLICY_RULE])
                self.assertCountEqual(firewall.policy_routes, DOCKER_LINKS)
                self.assertFalse(any(args[2] == "route" for args in firewall.mutations))

    def test_disconnect_or_cleanup_removes_only_owned_state_and_accepts_absent_table(self):
        for command in ("reconcile", "cleanup"):
            for absent in (False, True):
                with self.subTest(command=command, absent=absent):
                    firewall = full_tunnel_firewall()
                    self.invoke(firewall)
                    unrelated = {**POLICY_RULE, "table": "220"}
                    firewall.policy_rules.extend([unrelated, POLICY_RULE.copy()])
                    if absent:
                        firewall.flush_error = "Error: ipv4: FIB table does not exist."
                    if command == "reconcile":
                        firewall.rules.remove(shlex.split(CISCO))
                    other_tag = shlex.split('-m comment --comment "docker-vpn-forward example" -j ACCEPT')
                    for rules in firewall.chains.values():
                        rules.append(other_tag)
                    self.invoke(firewall, command)
                    self.assertCountEqual(firewall.policy_rules, [MAIN_RULE, unrelated])
                    self.assertEqual(firewall.policy_routes, [])
                    for chain, rules in firewall.chains.items():
                        self.assertTrue(chain_converged(firewall, chain, []))
                        self.assertIn(other_tag, rules)
                    self.assertIn(shlex.split(MANUAL), firewall.rules)
                    firewall.mutations.clear()
                    self.invoke(firewall, command)
                    self.assertEqual(firewall.mutations, [])

    def test_unrelated_route_error_is_not_treated_as_absent_table(self):
        for operation in ("show", "flush"):
            with self.subTest(operation=operation):
                firewall = full_tunnel_firewall()
                firewall.policy_routes = DOCKER_LINKS.copy()
                errors = io.StringIO()
                if operation == "show":
                    firewall.policy_show_error = "Access denied"
                else:
                    firewall.flush_error = "Access denied"
                with contextlib.redirect_stderr(errors):
                    self.assertEqual(docker_vpn_forward.main(["cleanup"], runner=firewall), 2)
                self.assertIn("Access denied", errors.getvalue())


class LoopbackMonitors:
    nft = ("/usr/sbin/nft", "monitor", "rules")
    ip = ("/usr/sbin/ip", "-4", "monitor", "route", "rule")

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


class WatchFixture(unittest.TestCase):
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
            self.assertIn("Monitor exited unexpectedly", errors.getvalue())
        else:
            self.assertEqual(status, 0, errors.getvalue())


class WatchLoopTests(WatchFixture):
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
                (monitors.ip, b"[ROUTE]default via 192.168.1.1 dev wlan0\n"),
                (monitors.ip, b"172.17.0.0/16 dev docker0 proto kernel scope link\n"),
                (monitors.ip, b"192.168.129.0/24 dev br-1a2b3c proto kernel scope link\n"),
            ):
                self.move_cisco_to_front(firewall)
                monitors.send(command, event)
                self.wait_for(firewall, lambda: self.ordered(firewall))

        self.run_watch(firewall, drive)
        self.assertEqual(firewall.rules, [shlex.split(CISCO), shlex.split(DOCKER)])

    def test_partial_event_lines_wait(self):
        firewall = OfflineFirewall([BRIDGES, DOCKER0, CISCO])

        def drive(monitors):
            self.wait_for(firewall, lambda: firewall.reads >= 1)
            reads = self.move_cisco_to_front(firewall)
            monitors.send(monitors.nft, b"add rule ip filter FORWARD")
            self.assert_no_more_reads(firewall, reads)
            self.assertEqual(firewall.mutations, [])
            monitors.send(monitors.nft, b" jump ciscovpn\n")
            self.wait_for(firewall, lambda: self.ordered(firewall))

        self.run_watch(firewall, drive)

    def test_heartbeat_repairs_quiet_drift(self):
        firewall = OfflineFirewall([BRIDGES, DOCKER0, CISCO])

        def drive(_):
            self.wait_for(firewall, lambda: firewall.reads >= 1)
            self.move_cisco_to_front(firewall)
            self.wait_for(firewall, lambda: self.ordered(firewall))

        self.run_watch(firewall, drive, heartbeat=0.15)

class FullTunnelWatchTests(WatchFixture):
    def full(self, firewall):
        return all(chain_converged(firewall, chain, wanted) for chain, wanted in CHAIN_RULES.items()) and (
            firewall.policy_rules == [POLICY_RULE, MAIN_RULE]
            and sorted(firewall.policy_routes, key=lambda route: route["dst"])
            == sorted(DOCKER_LINKS, key=lambda route: route["dst"])
        )

    def split(self, firewall):
        return all(chain_converged(firewall, chain, CHAIN_RULES[chain] if chain == "FORWARD" else [])
                   for chain in CHAIN_RULES) and not firewall.policy_routes and firewall.policy_rules == [MAIN_RULE]

    def test_nft_chain_events_and_flushes_repair_drift(self):
        firewall = full_tunnel_firewall()
        unrelated = {chain: rules.copy() for chain, rules in firewall.chains.items()}

        def drive(monitors):
            self.wait_for(firewall, lambda: self.full(firewall))
            for chain, event in (
                ("INPUT", b"delete rule ip filter INPUT handle 42\n"),
                ("OUTPUT", b"delete rule ip filter OUTPUT handle 42\n"),
                ("FORWARD", b"delete rule ip filter FORWARD handle 42\n"),
                ("INPUT", b"delete rule ip filter ciscovpnfw handle 42\n"),
                ("OUTPUT", b"delete rule ip filter ciscovpnfinal handle 42\n"),
                ("FORWARD", b"flush table ip filter\n"),
                ("OUTPUT", b"delete table ip filter\n"),
                ("INPUT", b"flush chain ip filter OTHER\n"),
                ("FORWARD", b"delete chain ip filter OTHER\n"),
                ("OUTPUT", b"flush ruleset\n"),
            ):
                with firewall.changed:
                    # Delete one bridge rule and move the other below the Cisco jump.
                    rules = firewall.chains[chain]
                    rules.remove(shlex.split(CHAIN_RULES[chain][0]))
                    misplaced = shlex.split(CHAIN_RULES[chain][1])
                    rules.remove(misplaced)
                    rules.append(misplaced)
                monitors.send(monitors.nft, event)
                self.wait_for(firewall, lambda: self.full(firewall))

        self.run_watch(firewall, drive)
        self.assertEqual(firewall.chains, unrelated)
        self.assertEqual(firewall.policy_rules, [MAIN_RULE])
        self.assertEqual(firewall.policy_routes, [])

    def test_prefixed_route_and_rule_events_repair_bridge_and_policy_drift(self):
        firewall = full_tunnel_firewall()
        bridge = {"dst": "172.25.0.0/16", "dev": "br-new", "scope": "link"}

        def drive(monitors):
            self.wait_for(firewall, lambda: self.full(firewall))
            with firewall.changed:
                firewall.policy_rules.remove(POLICY_RULE)
            monitors.send(monitors.ip, b"[RULE]Deleted 5000: from all lookup 219\n")
            self.wait_for(firewall, lambda: self.full(firewall))
            with firewall.changed:
                firewall.bridge_routes.append(bridge)
            monitors.send(monitors.ip, b"[ROUTE]172.25.0.0/16 dev br-new proto kernel scope link\n")
            self.wait_for(firewall, lambda: len(firewall.policy_routes) == 3 and bridge in firewall.policy_routes)
            with firewall.changed:
                firewall.bridge_routes.remove(bridge)
            monitors.send(monitors.ip, b"[ROUTE]Deleted 172.25.0.0/16 dev br-new proto kernel scope link\n")
            self.wait_for(firewall, lambda: self.full(firewall))

        self.run_watch(firewall, drive)

    def test_tunnel_route_events_switch_between_split_and_full(self):
        firewall = full_tunnel_firewall()
        firewall.tunnel_routes = SPLIT_ROUTES.copy()

        def drive(monitors):
            self.wait_for(firewall, lambda: self.split(firewall))
            with firewall.changed:
                firewall.tunnel_routes += FULL_ROUTES
            monitors.send(monitors.ip, b"[ROUTE]default dev cscotun0 scope link\n")
            self.wait_for(firewall, lambda: self.full(firewall))
            with firewall.changed:
                firewall.tunnel_routes = SPLIT_ROUTES.copy()
            monitors.send(monitors.ip, b"[ROUTE]Deleted default dev cscotun0 scope link\n")
            self.wait_for(firewall, lambda: self.split(firewall))

        self.run_watch(firewall, drive)

    def test_irrelevant_events_leave_drift_untouched_until_relevant_event(self):
        firewall = full_tunnel_firewall()

        def drive(monitors):
            self.wait_for(firewall, lambda: self.full(firewall))
            with firewall.changed:
                firewall.chains["OUTPUT"].remove(shlex.split(CHAIN_RULES["OUTPUT"][0]))
                reads = firewall.reads
                firewall.mutations.clear()
            monitors.send(monitors.nft, b"add rule ip filter DOCKER-USER accept\n")
            monitors.send(monitors.ip, b"[ROUTE]192.168.1.0/24 dev wlan0 proto kernel\n")
            monitors.send(monitors.ip, b"[ROUTE]172.22.0.0/16 dev docker0-backup proto kernel\n")
            monitors.send(monitors.ip, b"[RULE]5001: from all lookup 2199\n")
            self.assert_no_more_reads(firewall, reads)
            self.assertEqual(firewall.mutations, [])
            monitors.send(monitors.ip, b"[RULE]5001: from all lookup 219\n")
            self.wait_for(firewall, lambda: self.full(firewall))
            with firewall.changed:
                firewall.chains["OUTPUT"].remove(shlex.split(CHAIN_RULES["OUTPUT"][0]))
            monitors.send(monitors.ip, b"[RULE]5000: from all lookup 220\n")
            self.wait_for(firewall, lambda: self.full(firewall))

        self.run_watch(firewall, drive)

    def test_self_emitted_events_trigger_only_one_read_only_pass(self):
        firewall = full_tunnel_firewall()
        monitors = LoopbackMonitors()

        def emit_event(args):
            if args[0] == "/usr/sbin/iptables":
                monitors.send(monitors.nft, f"add rule ip filter {args[3]} accept\n".encode())
            elif args[2] == "route":
                monitors.send(monitors.ip, f"[ROUTE]{args[4]} dev {args[6]} table 219 scope link\n".encode())
            else:
                monitors.send(monitors.ip, b"[RULE]5000: from all lookup 219\n")

        firewall.on_mutation = emit_event

        def drive(_):
            try:
                self.wait_for(firewall, lambda: self.full(firewall) and firewall.reads >= 2)
                self.assert_no_more_reads(firewall, 2)
                self.assertEqual(len(firewall.mutations), 9)
            finally:
                with firewall.changed:
                    firewall.on_mutation = None

        self.run_watch(firewall, drive, monitors=monitors)

    def test_monitor_child_exit_stops_sibling_and_returns_failure(self):
        for failed in (LoopbackMonitors.nft, LoopbackMonitors.ip):
            with self.subTest(failed=failed):
                firewall = full_tunnel_firewall()

                def drive(monitors):
                    self.wait_for(firewall, lambda: self.full(firewall))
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
        self.allow_iptables = True

    def _run(self, args):
        if args[0] == "/usr/sbin/iptables" and not self.allow_iptables:
            raise AssertionError(f"Unprivileged status called iptables: {args}")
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
        self.host.tunnel_routes = [{"dst": "192.168.129.45", "dev": "cscotun0"}]
        code, report = self.invoke("status")
        self.assertEqual(code, 0, report)
        self.assertTrue(report["unit"]["exists"])
        self.assertFalse(report["unit"]["matches"])
        self.assertTrue(report["helper"]["matches"])
        self.assertEqual(report["tunnel"]["mode"], "full-tunnel")

        self.host.tunnel_present = False
        self.host.tunnel_routes = []
        code, report = self.invoke("status")
        self.assertEqual(code, 0, report)
        self.assertEqual(report["tunnel"], {"present": False, "mode": "disconnected"})
        self.assertEqual(self.host.reads, 0)


class FullTunnelStatusTests(InstallFixture):
    def read_status(self, *flags):
        self.host.allow_iptables = "--check-iptables" in flags
        code, report = self.invoke("status", *flags)
        self.assertEqual(code, 0, report)
        self.assertEqual(self.host.mutations, [])
        self.assertEqual(self.host.systemctl_actions, [])
        return report

    def test_route_status_without_iptables_across_postures(self):
        for mode, tunnel_routes in (("disconnected", []), ("split-tunnel", SPLIT_ROUTES)):
            self.host.tunnel_routes = tunnel_routes
            for has_stale_policy in (False, True):
                with self.subTest(mode=mode, has_stale_policy=has_stale_policy):
                    self.host.policy_rules = [MAIN_RULE, *([POLICY_RULE] if has_stale_policy else [])]
                    self.host.policy_routes = DOCKER_LINKS.copy() if has_stale_policy else []
                    report = self.read_status()
                    self.assertEqual(report["tunnel"]["mode"], mode)
                    self.assertNotIn("firewall", report)
                    self.assertNotIn("forward", report)
                    self.assertEqual(report["routing"], {
                        "table": 219, "priority": 5000, "rule_present": has_stale_policy,
                        "routes": self.host.policy_routes, "expected_routes": [],
                        "converged": not has_stale_policy,
                    })

    def test_full_tunnel_route_status_distinguishes_healthy_state_from_drift(self):
        self.host.tunnel_routes = FULL_ROUTES
        stale_route = {**DOCKER_LINKS[0], "dst": "192.168.130.0/24", "prefsrc": "192.168.130.1"}
        selected_rule = {**POLICY_RULE, "src": "172.17.0.0/16"}
        for name, rules, routes in (
            ("healthy", [POLICY_RULE], DOCKER_LINKS),
            ("missing rule", [], DOCKER_LINKS),
            ("duplicate rule", [POLICY_RULE, POLICY_RULE], DOCKER_LINKS),
            ("rule with selector", [selected_rule], DOCKER_LINKS),
            ("extra rule with selector", [POLICY_RULE, selected_rule], DOCKER_LINKS),
            ("absent table", [POLICY_RULE], []),
            ("missing route", [POLICY_RULE], DOCKER_LINKS[:1]),
            ("stale route", [POLICY_RULE], [*DOCKER_LINKS, stale_route]),
            ("changed source", [POLICY_RULE], [{**DOCKER_LINKS[0], "prefsrc": "192.168.129.2"}, DOCKER_LINKS[1]]),
        ):
            with self.subTest(name=name):
                self.host.policy_rules = [MAIN_RULE, *rules]
                self.host.policy_routes = []
                for route in reversed(routes):
                    current = dict(route, table=219, protocol="boot", flags=[])
                    current["src"] = current.pop("prefsrc")
                    self.host.policy_routes.append(current)
                report = self.read_status()
                self.assertEqual(report["tunnel"]["mode"], "full-tunnel")
                routing = report["routing"]
                self.assertEqual(routing["table"], 219)
                self.assertEqual(routing["priority"], 5000)
                self.assertEqual(routing["rule_present"], bool(rules))
                self.assertCountEqual(routing["routes"], routes)
                self.assertCountEqual(routing["expected_routes"], DOCKER_LINKS)
                self.assertEqual(routing["converged"], name == "healthy")

    def test_full_tunnel_without_bridge_routes_expects_no_policy_routing(self):
        self.host.tunnel_routes = FULL_ROUTES
        self.host.bridge_routes = []
        report = self.read_status()
        self.assertEqual(report["tunnel"]["mode"], "full-tunnel")
        self.assertEqual(report["routing"], {
            "table": 219, "priority": 5000, "rule_present": False,
            "routes": [], "expected_routes": [], "converged": True,
        })

    def test_table_read_failure_is_not_reported_as_an_empty_table(self):
        self.host.policy_show_error = "RTNETLINK answers: Operation not permitted"
        report = self.read_status()
        self.assertFalse(report["routing"]["converged"])
        self.assertEqual(report["routing"]["error"], self.host.policy_show_error)

    def test_check_iptables_reports_split_tunnel_order_without_changing_rules(self):
        for rules, ordered, cisco_line, managed_lines in (
            ([MANUAL, BRIDGES, DOCKER0, CISCO], True, 4, [2, 3]),
            ([CISCO, BRIDGES, DOCKER0], False, 1, [2, 3]),
            ([BRIDGES, DOCKER0, BRIDGES, CISCO], False, 4, [1, 2, 3]),
            ([BRIDGES, DOCKER0], False, None, [1, 2]),
        ):
            with self.subTest(rules=rules):
                self.host.rules = [shlex.split(rule) for rule in rules]
                report = self.read_status("--check-iptables")
                self.assertEqual(report["forward"], {
                    "cisco_jump_line": cisco_line, "managed_lines": managed_lines, "ordered": ordered,
                })
                self.assertEqual(report["firewall"], {
                    "input": {"cisco_jump_line": None, "managed_lines": [], "ordered": True},
                    "output": {"cisco_jump_line": None, "managed_lines": [], "ordered": True},
                    "forward": report["forward"], "ordered": ordered,
                })

    def test_check_iptables_flags_rules_left_after_leaving_full_tunnel(self):
        leftover_input = CHAIN_RULES["INPUT"][0]
        for mode, routes, forward in (
            ("split-tunnel", SPLIT_ROUTES, [BRIDGES, DOCKER0, CISCO]),
            ("disconnected", [], [DOCKER]),
        ):
            self.host.tunnel_routes = routes
            self.host.rules = list(map(shlex.split, forward))
            for rules in ([], [leftover_input]):
                with self.subTest(mode=mode, rules=rules):
                    self.host.chains["INPUT"] = list(map(shlex.split, rules))
                    report = self.read_status("--check-iptables")
                    self.assertEqual(report["tunnel"]["mode"], mode)
                    self.assertEqual(report["firewall"]["input"], {
                        "cisco_jump_line": None, "managed_lines": [1] if rules else [], "ordered": not rules,
                    })
                    self.assertTrue(report["firewall"]["output"]["ordered"])
                    self.assertTrue(report["forward"]["ordered"])
                    self.assertEqual(report["firewall"]["ordered"], not rules)

    def test_check_iptables_reports_full_tunnel_chain_drift(self):
        self.host.tunnel_routes = FULL_ROUTES
        input_rules = CHAIN_RULES["INPUT"]
        output_rules = CHAIN_RULES["OUTPUT"]
        self.host.rules = list(map(shlex.split, [BRIDGES, DOCKER0, CISCO]))
        ordered_input = {"cisco_jump_line": 3, "managed_lines": [1, 2], "ordered": True}
        ordered_output = {"cisco_jump_line": None, "managed_lines": [1, 2], "ordered": True}
        for inputs, outputs, expected_input, expected_output in (
            ([*input_rules, CISCO], output_rules, ordered_input, ordered_output),
            ([CISCO, *input_rules], output_rules,
             {"cisco_jump_line": 1, "managed_lines": [2, 3], "ordered": False}, ordered_output),
            ([*input_rules, CISCO], [output_rules[0], CISCO], ordered_input,
             {"cisco_jump_line": 2, "managed_lines": [1], "ordered": False}),
        ):
            with self.subTest(inputs=inputs, outputs=outputs):
                self.host.chains["INPUT"] = list(map(shlex.split, inputs))
                self.host.chains["OUTPUT"] = list(map(shlex.split, outputs))
                report = self.read_status("--check-iptables")
                self.assertEqual(report["tunnel"]["mode"], "full-tunnel")
                self.assertEqual(report["forward"], {
                    "cisco_jump_line": 3, "managed_lines": [1, 2], "ordered": True,
                })
                self.assertEqual(report["firewall"], {
                    "input": expected_input, "output": expected_output, "forward": report["forward"],
                    "ordered": expected_input["ordered"] and expected_output["ordered"],
                })

    def test_firewall_uses_forward_jump_for_posture_when_tunnel_routes_linger(self):
        self.host.tunnel_routes = FULL_ROUTES
        self.host.rules = [shlex.split(DOCKER)]
        report = self.read_status("--check-iptables")
        self.assertEqual(report["tunnel"]["mode"], "full-tunnel")
        self.assertEqual(report["forward"], {
            "cisco_jump_line": None, "managed_lines": [], "ordered": True,
        })
        self.assertTrue(report["firewall"]["ordered"])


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
