"""Exercise the bookmark CLI, evaluated user service, and browser policy pipeline."""

import contextlib
import functools
import io
import json
import shlex
import sqlite3
import stat
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(ROOT / "lib"))

from dotfiles_migrate import bookmarks, gatekeeper


@functools.cache
def evaluate(expression):
    result = subprocess.run(
        ["nix", "eval", "--offline", "--impure", "--json", "--expr",
         (f'let f = builtins.getFlake ("path:" + {json.dumps(str(ROOT))}); '
          'h = f.homeConfigurations."bchapman@bchapman-ubnt"; '
          f'p = h.pkgs.unstable.linkding; in {expression}')],
        check=True, capture_output=True, text=True, cwd=ROOT,
    )
    return json.loads(result.stdout)


class RecordingRunner:
    def __init__(self):
        self.calls = []
        self.output = ""

    def run(self, args, *, env, input=None):
        self.calls.append(list(args))
        result = subprocess.run(args, env=env, input=input, check=True,
                                text=True, capture_output=True)
        self.output += result.stdout + result.stderr
        return result


class TestBookmarkBootstrap(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.linkding = evaluate('toString p + "/bin/linkding"')

    def setUp(self):
        (ROOT / "tmp").mkdir(exist_ok=True)
        self.temporary = tempfile.TemporaryDirectory(prefix="bookmarks-", dir=ROOT / "tmp")
        self.addCleanup(self.temporary.cleanup)
        self.root = Path(self.temporary.name)
        self.store = self.root / "store"
        self.runner = RecordingRunner()

    def invoke(self):
        output, errors = io.StringIO(), io.StringIO()
        with contextlib.redirect_stdout(output), contextlib.redirect_stderr(errors):
            code = bookmarks.main(["bootstrap", "--store", str(self.store),
                                   "--linkding", self.linkding], runner=self.runner)
        self.assertEqual(code, 0, errors.getvalue())
        return output.getvalue() + errors.getvalue()

    def credentials(self):
        return dict(line.split("=", 1) for line in
                    (self.store / "credentials.env").read_text().splitlines())

    def test_first_start_provisions_private_store_and_real_linkding_records(self):
        output = self.invoke()
        for relative in ("", "favicons", "previews", "assets", "backup"):
            path = self.store / relative
            self.assertTrue(path.is_dir())
            self.assertEqual(stat.S_IMODE(path.stat().st_mode), 0o700)
        for name in ("secretkey.txt", "credentials.env"):
            self.assertEqual(stat.S_IMODE((self.store / name).stat().st_mode), 0o600)
        credentials = self.credentials()
        self.assertEqual(set(credentials), {"LINKDING_URL", "LINKDING_USERNAME",
                                           "LINKDING_PASSWORD", "LINKDING_API_TOKEN"})
        self.assertGreaterEqual(len(credentials["LINKDING_PASSWORD"]), 40)
        self.assertRegex(credentials["LINKDING_API_TOKEN"], r"^[0-9a-f]{40}$")
        with sqlite3.connect(self.store / "db.sqlite3") as db:
            self.assertEqual(db.execute("PRAGMA journal_mode").fetchone()[0], "wal")
            user = db.execute("SELECT id, username, password, is_superuser, is_staff FROM auth_user").fetchone()
            self.assertEqual(user[1], credentials["LINKDING_USERNAME"])
            self.assertEqual(user[1], "bchapman")
            self.assertNotEqual(user[2], credentials["LINKDING_PASSWORD"])
            self.assertEqual(user[3:], (1, 1))
            self.assertEqual(db.execute("SELECT user_id, key, name FROM bookmarks_apitoken").fetchone(),
                             (user[0], credentials["LINKDING_API_TOKEN"], "Default Token"))
            self.assertEqual(db.execute(
                "SELECT enable_automatic_html_snapshots, enable_favicons, enable_preview_images, "
                "web_archive_integration FROM bookmarks_userprofile WHERE user_id=?", (user[0],)
            ).fetchone(), (0, 0, 0, "disabled"))
        self.assertEqual([call[1:] for call in self.runner.calls[:3]],
                         [["migrate", "--noinput"], ["enable_wal"], ["migrate_tasks"]])
        for secret in (credentials["LINKDING_PASSWORD"], credentials["LINKDING_API_TOKEN"],
                       (self.store / "secretkey.txt").read_text().strip()):
            self.assertNotIn(secret, json.dumps(self.runner.calls))
            self.assertNotIn(secret, output + self.runner.output)
        self.assertEqual(sorted(p.name for p in self.store.iterdir() if p.name.startswith(".")), [])

    def test_restart_preserves_credentials_hashes_tokens_and_profile_preferences(self):
        self.invoke()
        original_files = {name: (self.store / name).read_bytes()
                          for name in ("secretkey.txt", "credentials.env")}
        with sqlite3.connect(self.store / "db.sqlite3") as db:
            db.execute("UPDATE bookmarks_userprofile SET enable_automatic_html_snapshots=1, "
                       "enable_favicons=1, enable_preview_images=1, web_archive_integration='enabled'")
            user = db.execute("SELECT * FROM auth_user").fetchall()
            tokens = db.execute("SELECT * FROM bookmarks_apitoken").fetchall()
            profile = db.execute("SELECT * FROM bookmarks_userprofile").fetchall()
        for name in ("secretkey.txt", "credentials.env"):
            (self.store / name).chmod(0o644)
        (self.store / "assets").chmod(0o755)
        self.invoke()
        self.assertEqual({name: (self.store / name).read_bytes() for name in original_files}, original_files)
        with sqlite3.connect(self.store / "db.sqlite3") as db:
            self.assertEqual(db.execute("SELECT * FROM auth_user").fetchall(), user)
            self.assertEqual(db.execute("SELECT * FROM bookmarks_apitoken").fetchall(), tokens)
            self.assertEqual(db.execute("SELECT * FROM bookmarks_userprofile").fetchall(), profile)
        self.assertEqual(stat.S_IMODE((self.store / "assets").stat().st_mode), 0o700)
        for name in original_files:
            self.assertEqual(stat.S_IMODE((self.store / name).stat().st_mode), 0o600)

    def test_credentials_reconcile_missing_user_and_token(self):
        self.store.mkdir()
        credentials = {
            "LINKDING_URL": "http://127.0.0.1:9990", "LINKDING_USERNAME": "bchapman",
            "LINKDING_PASSWORD": "a-recovery-password-with-enough-entropy-for-a-test",
            "LINKDING_API_TOKEN": "0123456789abcdef0123456789abcdef01234567",
        }
        content = "".join(f"{key}={value}\n" for key, value in credentials.items())
        (self.store / "credentials.env").write_text(content)
        self.invoke()
        self.assertEqual((self.store / "credentials.env").read_text(), content)
        with sqlite3.connect(self.store / "db.sqlite3") as db:
            user = db.execute("SELECT * FROM auth_user").fetchall()
            self.assertEqual(len(user), 1)
            self.assertEqual(db.execute("SELECT key FROM bookmarks_apitoken").fetchone()[0],
                             credentials["LINKDING_API_TOKEN"])
            db.execute("DELETE FROM bookmarks_apitoken")
            db.execute("UPDATE bookmarks_userprofile SET enable_favicons=1")
        self.invoke()
        with sqlite3.connect(self.store / "db.sqlite3") as db:
            self.assertEqual(db.execute("SELECT * FROM auth_user").fetchall(), user)
            self.assertEqual(db.execute("SELECT key FROM bookmarks_apitoken").fetchone()[0],
                             credentials["LINKDING_API_TOKEN"])
            self.assertEqual(db.execute("SELECT enable_favicons FROM bookmarks_userprofile").fetchone(), (1,))

    def test_interrupted_provisioning_retains_credentials_for_cli_restart(self):
        class InterruptedRunner(RecordingRunner):
            def run(self, args, **kwargs):
                result = super().run(args, **kwargs)
                if args[1] == "shell":
                    raise subprocess.CalledProcessError(1, args)
                return result

        with contextlib.redirect_stderr(io.StringIO()):
            code = bookmarks.main(["bootstrap", "--store", str(self.store),
                                   "--linkding", self.linkding], runner=InterruptedRunner())
        self.assertEqual(code, 1)
        pending = self.store / "credentials.env.pending"
        credentials = pending.read_bytes()
        self.assertEqual(stat.S_IMODE(pending.stat().st_mode), 0o600)
        self.assertFalse((self.store / "credentials.env").exists())
        with sqlite3.connect(self.store / "db.sqlite3") as db:
            user = db.execute("SELECT * FROM auth_user").fetchall()
            tokens = db.execute("SELECT * FROM bookmarks_apitoken").fetchall()
        result = subprocess.run(
            [str(ROOT / "bin/bookmark-service"), "bootstrap", "--store", str(self.store),
             "--linkding", self.linkding], check=True, capture_output=True, text=True,
        )
        self.assertEqual(result.stdout + result.stderr, "")
        self.assertEqual((self.store / "credentials.env").read_bytes(), credentials)
        self.assertFalse(pending.exists())
        with sqlite3.connect(self.store / "db.sqlite3") as db:
            self.assertEqual(db.execute("SELECT * FROM auth_user").fetchall(), user)
            self.assertEqual(db.execute("SELECT * FROM bookmarks_apitoken").fetchall(), tokens)

    def test_symlink_destinations_fail_before_any_mutation(self):
        for relative in (".", "favicons", "previews", "assets", "backup", "secretkey.txt",
                         "credentials.env", "credentials.env.pending", "db.sqlite3", "tasks.sqlite3"):
            with self.subTest(path=relative):
                case = self.root / relative.replace(".", "store")
                case.mkdir()
                self.store = case / "store"
                target = case / "target"
                is_directory = relative in (".", "favicons", "previews", "assets", "backup")
                if is_directory:
                    target.mkdir(mode=0o755)
                    (target / "marker").write_text("untouched")
                else:
                    target.write_text("untouched")
                    target.chmod(0o644)
                if relative == ".":
                    self.store.symlink_to(target, target_is_directory=True)
                else:
                    self.store.mkdir(mode=0o755)
                    (self.store / relative).symlink_to(target, target_is_directory=is_directory)
                original_mode = target.stat().st_mode
                errors = io.StringIO()
                runner = RecordingRunner()
                with contextlib.redirect_stderr(errors):
                    code = bookmarks.main(["bootstrap", "--store", str(self.store),
                                           "--linkding", self.linkding], runner=runner)
                self.assertEqual(code, 1)
                self.assertEqual(runner.calls, [])
                self.assertEqual(target.stat().st_mode, original_mode)
                self.assertEqual((target / "marker" if is_directory else target).read_text(), "untouched")
                if relative != ".":
                    self.assertEqual(stat.S_IMODE(self.store.stat().st_mode), 0o755)
                    self.assertEqual([p.name for p in self.store.iterdir()], [relative])
                else:
                    self.assertEqual([p.name for p in target.iterdir()], ["marker"])

    def test_cli_rejects_symlink_ancestor_and_dangling_credentials(self):
        target = self.root / "target"
        target.mkdir()
        ancestor = self.root / "ancestor"
        ancestor.symlink_to(target, target_is_directory=True)
        for store in (ancestor / "store", self.store):
            if store == self.store:
                store.mkdir()
                (store / "credentials.env").symlink_to(self.root / "missing")
            result = subprocess.run(
                [str(ROOT / "bin/bookmark-service"), "bootstrap", "--store", str(store),
                 "--linkding", self.linkding], check=False, text=True, capture_output=True,
            )
            self.assertEqual(result.returncode, 1, result.stderr)
        self.assertEqual(list(target.iterdir()), [])
        self.assertFalse((self.root / "missing").exists())


class TestBookmarkHomeService(unittest.TestCase):
    def test_evaluated_service_is_private_loopback_metadata_only(self):
        evaluated = evaluate('''{
          services = h.config.systemd.user.services;
          desktops = builtins.attrNames h.config.xdg.desktopEntries;
          ca = builtins.intersectAttrs {
            SSL_CERT_FILE = null; REQUESTS_CA_BUNDLE = null; CURL_CA_BUNDLE = null;
            NODE_EXTRA_CA_CERTS = null; GIT_SSL_CAINFO = null;
          } h.config.home.sessionVariables;
          uwsgi = toString p.passthru.uwsgiWithPython + "/bin/uwsgi";
          package = toString p;
          static = toString p + "/" + p.passthru.python.sitePackages + "/bookmarks/static";
        }''')
        service = evaluated["services"]["linkding"]
        self.assertIn("default.target", service["Install"]["WantedBy"])
        config = service["Service"]
        self.assertEqual(config["Type"], "simple")
        self.assertEqual(config["Restart"], "on-failure")
        self.assertEqual(config["UMask"], "0077")
        self.assertTrue(config["PrivateTmp"])
        prestart = shlex.split(config["ExecStartPre"])
        self.assertIn("bootstrap", prestart)
        self.assertEqual(Path(prestart[1]).name, "bookmark-service")
        self.assertEqual(prestart[prestart.index("--linkding") + 1], evaluated["package"] + "/bin/linkding")
        self.assertEqual(len(config["ExecStart"]), 1)
        command = shlex.split(config["ExecStart"][0])
        self.assertEqual(command[0], evaluated["uwsgi"])
        self.assertEqual(command[command.index("--plugin") + 1], "python3")
        listener = command[command.index("--http") + 1]
        self.assertEqual(listener.rsplit(":", 1)[0], "127.0.0.1")
        self.assertNotIn("0.0.0.0", listener)
        self.assertNotIn("[::]", listener)
        for timeout in ("--http-timeout", "--socket-timeout", "--harakiri"):
            self.assertGreaterEqual(int(command[command.index(timeout) + 1]), 300)
        mappings = [command[i + 1] for i, arg in enumerate(command) if arg == "--static-map"]
        self.assertIn("/static=" + evaluated["static"], mappings)
        self.assertIn("/robots.txt=" + evaluated["static"] + "/robots.txt", mappings)
        environment = dict(item.split("=", 1) for item in config["Environment"])
        for name in ("LD_DISABLE_BACKGROUND_TASKS", "LD_DISABLE_URL_VALIDATION"):
            self.assertEqual(environment[name], "True")
        self.assertEqual(environment["DJANGO_SETTINGS_MODULE"], "bookmarks.settings.prod")
        self.assertGreaterEqual(int(environment["LD_REQUEST_TIMEOUT"]), 300)
        self.assertGreaterEqual(int(environment["LD_SESSION_COOKIE_AGE"]), 5 * 365 * 86400)
        self.assertEqual(len(evaluated["ca"]), 5)
        for name, value in evaluated["ca"].items():
            self.assertEqual(environment[name], value)
        for name, unit in evaluated["services"].items():
            self.assertNotIn("huey", name.lower())
            self.assertNotIn("run_huey", str(unit))
        self.assertFalse(any("linkding" in name.lower() or "bookmark" in name.lower()
                             for name in evaluated["desktops"]))


class TestBrowserExtensionPipeline(unittest.TestCase):
    def test_policy_renderer_sorts_controlled_manifests(self):
        (ROOT / "tmp").mkdir(exist_ok=True)
        with tempfile.TemporaryDirectory(prefix="browser-policy-", dir=ROOT / "tmp") as temporary:
            root = Path(temporary)
            source = root / "config/chromium/extensions.json"
            source.parent.mkdir(parents=True)
            for manifest, expected in (
                ({"extensions": {"p" * 32: "Last", "a" * 32: "First"},
                  "blocked": {"o" * 32: "Later", "b" * 32: "Earlier"}},
                 {"ExtensionInstallForcelist": ["a" * 32, "p" * 32],
                  "ExtensionInstallBlocklist": ["b" * 32, "o" * 32]}),
                ({"extensions": {}, "blocked": {}},
                 {"ExtensionInstallForcelist": [], "ExtensionInstallBlocklist": []}),
            ):
                with self.subTest(manifest=manifest):
                    source.write_text(json.dumps(manifest))
                    self.assertEqual(json.loads(gatekeeper.browser_policy_content(root)), expected)

    def test_repository_manifest_is_valid_and_agrees_across_consumers(self):
        manifest = json.loads((ROOT / "config/chromium/extensions.json").read_text())
        self.assertEqual(set(manifest), {"extensions", "blocked"})
        for entries in manifest.values():
            for extension_id, label in entries.items():
                self.assertRegex(extension_id, r"^[a-p]{32}$")
                self.assertIsInstance(label, str)
                self.assertTrue(label.strip())
        self.assertTrue(set(manifest["extensions"]).isdisjoint(manifest["blocked"]))
        policy = json.loads(gatekeeper.browser_policy_content(ROOT))
        evaluated = evaluate('''{
          brave = h.config.programs.brave.extensions;
          chromium = f.nixosConfigurations.bchapman-ubnt.config.programs.chromium;
        }''')
        installed = set(manifest["extensions"])
        blocked = set(manifest["blocked"])
        self.assertEqual(set(policy["ExtensionInstallForcelist"]), installed)
        self.assertEqual(set(policy["ExtensionInstallBlocklist"]), blocked)
        self.assertEqual({entry["id"] for entry in evaluated["brave"]}, installed)
        self.assertEqual(set(evaluated["chromium"]["extensions"]), installed)
        self.assertEqual(set(evaluated["chromium"]["extraOpts"]["ExtensionInstallBlocklist"]), blocked)
