"""Exercise the MR Watcher units through the evaluated Home Manager flake."""

import contextlib
import json
import os
import shlex
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]


def evaluate(expression):
    with contextlib.ExitStack() as stack:
        env = os.environ.copy()
        if not os.access(Path.home() / ".cache/nix", os.W_OK):
            scratch = ROOT / "tmp"
            scratch.mkdir(exist_ok=True)
            env["XDG_CACHE_HOME"] = stack.enter_context(
                tempfile.TemporaryDirectory(prefix="mr-watcher-nix-", dir=scratch)
            )
        result = subprocess.run(
            ["nix", "eval", "--offline", "--impure", "--json", "--expr",
             (f'let f = builtins.getFlake ("path:" + {json.dumps(str(ROOT))}); '
              'h = f.homeConfigurations."bchapman@bchapman-ubnt"; '
              f'c = h.config; in {expression}')],
            capture_output=True, text=True, cwd=ROOT, env=env,
        )
    if result.returncode:
        raise RuntimeError(f"Home Manager evaluation failed:\n{result.stderr}")
    return json.loads(result.stdout)


class TestMrWatcher(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.config = evaluate('''let
          inherit (h.pkgs) lib glab libnotify;
          bin = p: "${lib.getBin p}/bin";
          pythons = builtins.filter (p: (p.pname or null) == "python3") c.home.packages;
        in {
          service = c.systemd.user.services.todo-track-poll or null;
          timer = c.systemd.user.timers.todo-track-poll or null;
          homeDirectory = c.home.homeDirectory;
          sessionVariables = c.home.sessionVariables;
          packages = map toString c.home.packages;
          libnotify = toString libnotify;
          toolBins = [ (bin glab) (bin libnotify) ];
          pythonBins = map bin pythons;
        }''')

    def test_service_runs_one_guarded_poll(self):
        service = self.config["service"]
        self.assertIsNotNone(service, "todo-track-poll.service is missing")
        executable = self.config["homeDirectory"] + "/.local/bin/todo-track"
        unit = service["Unit"]
        self.assertEqual(unit["ConditionFileIsExecutable"], executable)
        self.assertEqual(unit["X-SwitchMethod"], "keep-old")
        self.assertIn("network-online.target", unit["Wants"])
        self.assertIn("network-online.target", unit["After"])
        settings = service["Service"]
        self.assertEqual(settings["Type"], "oneshot")
        self.assertEqual(settings["UMask"], "0077")
        self.assertEqual(settings["TimeoutStartSec"], "2m")
        self.assertEqual(len(settings["ExecStart"]), 1)
        self.assertEqual(shlex.split(settings["ExecStart"][0]), [executable, "poll"])

    def test_service_has_ca_bundles_and_runtime_tools_on_path(self):
        service = self.config["service"]
        self.assertIsNotNone(service, "todo-track-poll.service is missing")
        environment = dict(item.split("=", 1) for item in service["Service"]["Environment"])
        for name in ("SSL_CERT_FILE", "REQUESTS_CA_BUNDLE", "CURL_CA_BUNDLE",
                     "NODE_EXTRA_CA_CERTS", "GIT_SSL_CAINFO"):
            with self.subTest(variable=name):
                self.assertEqual(environment[name], self.config["sessionVariables"][name])
        paths = environment["PATH"].split(":")
        self.assertEqual(paths[0], self.config["homeDirectory"] + "/.local/bin")
        self.assertEqual(paths[-2:], ["/usr/bin", "/bin"])
        nix_bins = paths[1:-2]
        for tool_bin in self.config["toolBins"]:
            self.assertIn(tool_bin, nix_bins)
        self.assertTrue(set(self.config["pythonBins"]).intersection(nix_bins),
                        "no Home Manager Python bin directory on the service PATH")
        self.assertIn(self.config["libnotify"], self.config["packages"])

    def test_timer_schedules_the_poll_service(self):
        timer = self.config["timer"]
        self.assertIsNotNone(timer, "todo-track-poll.timer is missing")
        self.assertIn("timers.target", timer["Install"]["WantedBy"])
        settings = timer["Timer"]
        self.assertEqual(settings["Unit"], "todo-track-poll.service")
        self.assertEqual(settings["OnBootSec"], "1m")
        self.assertEqual(settings["OnUnitActiveSec"], "3m")
        self.assertEqual(settings["AccuracySec"], "15s")
