import configparser
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer
import json
import os
from pathlib import Path
import shlex
import stat
import subprocess
import sys
import tempfile
from threading import Thread
import unittest

sys.dont_write_bytecode = True

from tests.test_bookmarks import evaluate
from tests.test_daily_backup import DailyBackupTestCase
from tests.test_nixos_stage2_and_gatekeeper import evaluate_nixos_config


ROOT = Path(__file__).resolve().parents[1]
MANAGED = {
    "Browser": {
        "Enabled": "true",
        "UpdateBinaryPath": "false",
        "AlwaysAllowAccess": "false",
        "AlwaysAllowUpdate": "false",
    },
    "FdoSecrets": {"Enabled": "false"},
    "Security": {
        "LockDatabaseIdle": "true",
        "LockDatabaseIdleSeconds": "900",
        "LockDatabaseScreenLock": "true",
        "ClearClipboard": "true",
        "ClearClipboardTimeout": "10",
    },
    "GUI": {
        "MinimizeOnStartup": "true",
        "MinimizeToTray": "true",
        "ShowTrayIcon": "true",
    },
}


class TestVaultStorageAndBackup(DailyBackupTestCase):
    def test_vault_is_bound_to_the_ubuntu_home(self):
        mount = evaluate_nixos_config("fileSystems")["/home/bchapman/.keepass"]
        self.assertEqual(mount["device"], "/mnt/ubuntu/home/bchapman/.keepass")
        self.assertEqual(mount["fsType"], "none")
        self.assertIn("bind", mount["options"])
        self.assertIn("x-systemd.requires-mounts-for=/mnt/ubuntu", mount["options"])
        self.assertIn("/mnt/ubuntu", mount["depends"])

    def test_vault_bind_mount_waits_for_private_source_preparation(self):
        unit = evaluate_nixos_config(
            'systemd.units."keepass-mount-source.service"',
            "--apply", "{ requiredBy, text, ... }: { inherit requiredBy text; }",
        )
        definition = configparser.ConfigParser(interpolation=None, strict=False)
        definition.read_string(unit["text"])
        mount_unit = "home-bchapman-.keepass.mount"
        self.assertIn(mount_unit, unit["requiredBy"])
        self.assertIn(mount_unit, definition["Unit"]["Before"].split())
        self.assertIn("/mnt/ubuntu", definition["Unit"]["RequiresMountsFor"].split())
        self.assertEqual(definition["Service"]["Type"], "oneshot")
        self.assertEqual(definition["Service"]["User"], "bchapman")
        self.assertEqual(int(definition["Service"]["UMask"], 8), 0o077)

    def test_vault_only_reaches_the_encrypted_snapshot(self):
        vault = self.file(self.home / ".keepass/personal.kdbx", "test Vault bytes")
        self.ok("init")
        self.ok("run")

        self.assertEqual(self.runner.snapshot_contents.get(str(vault)), vault.read_bytes())
        self.assertTrue(any(self.runner.remote.values()), "Expected browsable documents")
        for remote, files in self.runner.remote.items():
            with self.subTest(remote=remote):
                self.assertNotIn(".keepass", remote.split("/"))
                self.assertNotIn(vault.read_bytes(), files.values())
        self.assertTrue(self.ok("verify")["Snapshot Backup"]["encrypted"])


class TestVaultPrepare(unittest.TestCase):
    def setUp(self):
        scratch = ROOT / "tmp"
        scratch.mkdir(exist_ok=True)
        temporary = tempfile.TemporaryDirectory(prefix="vault-", dir=scratch)
        self.addCleanup(temporary.cleanup)
        self.root = Path(temporary.name)
        self.vault = self.root / "home/.keepass"
        self.ini = self.root / "config/keepassxc/keepassxc.ini"

    def prepare(self, vault=None, ini=None):
        return subprocess.run(
            [str(ROOT / "bin/vault-service"), "prepare", "--vault-dir", str(vault or self.vault),
             "--ini", str(ini or self.ini)],
            capture_output=True, text=True, check=False,
        )

    def assert_prepared(self):
        self.assertTrue(self.vault.is_dir())
        self.assertEqual(stat.S_IMODE(self.vault.stat().st_mode), 0o700)
        self.assertTrue(stat.S_ISREG(self.ini.lstat().st_mode))
        self.assertEqual(stat.S_IMODE(self.ini.stat().st_mode), 0o600)
        settings = configparser.ConfigParser(interpolation=None)
        settings.optionxform = str
        with self.ini.open("r+", encoding="utf-8") as writable_ini:
            settings.read_file(writable_ini)
        for section, options in MANAGED.items():
            with self.subTest(section=section):
                self.assertEqual({key: settings[section][key] for key in options}, options)
        return settings

    def test_first_prepare_creates_a_private_vault_and_writable_managed_ini(self):
        result = self.prepare()
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assert_prepared()

    def test_rerun_preserves_user_settings_and_repairs_modes_and_flags(self):
        self.vault.mkdir(parents=True)
        self.vault.chmod(0o755)
        vault_file = self.vault / "personal.kdbx"
        vault_file.write_bytes(b"test Vault bytes")
        self.ini.parent.mkdir(parents=True)
        original_ini = (
            "[General]\nLastDatabases=/home/test/100% local.kdbx\n"
            "[Security]\nLockDatabaseIdle=false\nClearClipboardTimeout=300\n"
            "[Browser]\nAlwaysAllowAccess=true\nSearchInAllDatabases=true\n"
            "[Custom]\nWindowState=@ByteArray(example)\n"
        )
        self.ini.write_text(original_ini, encoding="utf-8")
        self.ini.chmod(0o444)

        with self.ini.open(encoding="utf-8") as existing_reader:
            for _ in range(2):
                result = self.prepare()
                self.assertEqual(result.returncode, 0, result.stderr)
                settings = self.assert_prepared()
                self.assertEqual(settings["General"]["LastDatabases"], "/home/test/100% local.kdbx")
                self.assertEqual(settings["Custom"]["WindowState"], "@ByteArray(example)")
                self.assertEqual(settings["Browser"]["SearchInAllDatabases"], "true")
                self.assertEqual(vault_file.read_bytes(), b"test Vault bytes")
            self.assertEqual(existing_reader.read(), original_ini)

    def test_refuses_vault_and_ancestor_symlinks_before_creating_config(self):
        target = self.root / "other"
        target.mkdir()
        target.chmod(0o755)
        marker = target / "original.kdbx"
        marker.write_bytes(b"untouched")
        link = self.root / "link"
        link.symlink_to(target, target_is_directory=True)

        for vault in (link, link / "parent/.keepass"):
            with self.subTest(vault=vault):
                result = self.prepare(vault=vault)
                self.assertNotEqual(result.returncode, 0)
                self.assertTrue(link.is_symlink())
                self.assertEqual(stat.S_IMODE(target.stat().st_mode), 0o755)
                self.assertEqual(list(target.iterdir()), [marker])
                self.assertEqual(marker.read_bytes(), b"untouched")
                self.assertFalse(self.ini.parent.parent.exists())

    def test_refuses_config_symlinks_before_chmod_or_mkdir(self):
        self.vault.mkdir(parents=True)
        self.vault.chmod(0o755)
        target_dir = self.root / "other"
        target_dir.mkdir()
        target = target_dir / self.ini.name
        original = b"[Browser]\nEnabled=false\n"
        target.write_bytes(original)
        target.chmod(0o644)
        self.ini.parent.mkdir(parents=True)
        self.ini.symlink_to(target)
        ancestor = self.root / "linked-config"
        ancestor.symlink_to(target_dir, target_is_directory=True)
        dangling = self.root / "dangling.ini"
        missing = self.root / "missing.ini"
        dangling.symlink_to(missing)

        for ini in (self.ini, ancestor / self.ini.name, dangling):
            with self.subTest(ini=ini):
                result = self.prepare(ini=ini)
                self.assertNotEqual(result.returncode, 0)
                self.assertEqual(stat.S_IMODE(self.vault.stat().st_mode), 0o755)
                self.assertEqual(target.read_bytes(), original)
                self.assertEqual(stat.S_IMODE(target.stat().st_mode), 0o644)
                self.assertTrue(self.ini.is_symlink())
                self.assertTrue(dangling.is_symlink())
                self.assertFalse(missing.exists())

    def test_malformed_ini_is_not_overwritten_or_disclosed(self):
        self.ini.parent.mkdir(parents=True)
        private_line = "test-only-sensitive-contents"
        self.ini.write_text(private_line, encoding="utf-8")
        result = self.prepare()
        self.assertNotEqual(result.returncode, 0)
        self.assertNotIn(private_line, result.stdout + result.stderr)
        self.assertEqual(self.ini.read_text(encoding="utf-8"), private_line)
        self.assertFalse(self.vault.exists())


class TestVaultHomeAndBrowser(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.evaluated = evaluate('''
          let
            c = h.config;
            files = c.xdg.configFile;
            braveHosts = "${c.xdg.configHome}/BraveSoftware/Brave-Browser/NativeMessagingHosts";
          in {
            keepassxc = toString c.programs.keepassxc.package;
            unstableLibs = [
              "${h.pkgs.unstable.glib.out}/lib"
              "${h.pkgs.unstable.curl.out}/lib"
              "${h.pkgs.unstable.dconf.lib}/lib/gio/modules"
            ];
            enabled = c.programs.keepassxc.enable;
            managedIni = files ? "keepassxc/keepassxc.ini";
            bravePackages = map toString c.programs.brave.nativeMessagingHosts;
            braveSource = c.home.file.${braveHosts}.source or null;
            chromeSource = files."google-chrome/NativeMessagingHosts/org.keepassxc.keepassxc_browser.json".source or null;
            desktop = files."autostart/org.keepassxc.KeePassXC.desktop".text or null;
            prepare = c.systemd.user.services.vault-prepare or null;
          }
        ''')

    def test_keepassxc_leaves_its_ini_writable(self):
        self.assertTrue(self.evaluated["enabled"])
        self.assertFalse(self.evaluated["managedIni"])

    def test_browsers_use_the_keepassxc_chromium_manifest(self):
        keepassxc = self.evaluated["keepassxc"]
        self.assertIn(keepassxc, self.evaluated["bravePackages"])
        brave_source = self.evaluated["braveSource"]
        self.assertIsNotNone(brave_source, "Brave must install its Native Messaging hosts")
        manifest_dir = "/etc/chromium/native-messaging-hosts"
        self.assertTrue(brave_source.endswith(manifest_dir), brave_source)
        self.assertEqual(
            self.evaluated["chromeSource"],
            f"{keepassxc}{manifest_dir}/org.keepassxc.keepassxc_browser.json",
        )

    def test_keepassxc_proxy_sanitizes_inherited_browser_environment(self):
        built = subprocess.run(
            [
                "nix", "build", "--offline", "--no-link", "--print-out-paths", "--impure", "--expr",
                (f'let f = builtins.getFlake ("path:" + {json.dumps(str(ROOT))}); '
                 'in f.homeConfigurations."bchapman@bchapman-ubnt".config.programs.keepassxc.package'),
            ],
            check=True, capture_output=True, text=True, cwd=ROOT,
        )
        package = Path(built.stdout.strip())
        manifest = json.loads(
            (package / "etc/chromium/native-messaging-hosts/org.keepassxc.keepassxc_browser.json").read_text()
        )
        proxy = str(package / "bin/keepassxc-proxy")
        self.assertEqual(manifest["path"], proxy)

        glib_lib, curl_lib, gio_modules = self.evaluated["unstableLibs"]
        polluted_env = {
            **os.environ,
            "LD_LIBRARY_PATH": f"{glib_lib}:{curl_lib}",
            "GIO_EXTRA_MODULES": gio_modules,
        }
        result = subprocess.run(
            [proxy, "--version"],
            env=polluted_env, capture_output=True, text=True, check=False, timeout=10,
        )
        self.assertEqual(result.returncode, 0, result.stderr)

    def test_gnome_autostarts_the_packaged_keepassxc(self):
        entry = configparser.ConfigParser(interpolation=None)
        self.assertIsNotNone(self.evaluated["desktop"])
        entry.read_string(self.evaluated["desktop"])
        desktop = entry["Desktop Entry"]
        self.assertEqual(desktop["Type"], "Application")
        self.assertFalse(desktop.getboolean("Hidden", fallback=False))
        keepassxc = self.evaluated["keepassxc"]
        self.assertEqual(shlex.split(desktop["Exec"])[0], f"{keepassxc}/bin/keepassxc")
        self.assertEqual(desktop["OnlyShowIn"], "GNOME;")
        self.assertEqual(desktop["X-GNOME-Autostart-enabled"], "true")

    def test_default_target_prepares_the_vault_privately_before_syncthing(self):
        prepare = self.evaluated["prepare"]
        self.assertIsNotNone(prepare)
        self.assertIn("default.target", prepare["Install"]["WantedBy"])
        self.assertIn("syncthing.service", prepare["Unit"]["Before"])
        service = prepare["Service"]
        self.assertEqual(service["Type"], "oneshot")
        self.assertEqual(service["UMask"], "0077")
        command, = service["ExecStart"]
        argv = shlex.split(command)
        if Path(argv[0]).name == "python3":
            argv = argv[1:]
        self.assertEqual(Path(argv[0]).name, "vault-service")
        self.assertEqual(argv[1], "prepare")


class SyncthingStub(BaseHTTPRequestHandler):
    folders_path = "/rest/config/folders"
    restart_required_path = "/rest/config/restart-required"
    restart_path = "/rest/system/restart"

    def log_message(self, format, *args):
        pass

    def handle_request(self):
        state = self.server
        state.requests.append((self.command, self.path))
        if self.headers.get("X-API-Key") != state.api_key:
            self.send_json(403, {"error": "Invalid API key"})
            return
        folder_path = f"{self.folders_path}/keepass-vault"
        route = (self.command, self.path)
        if route == ("GET", folder_path):
            if state.lookup_failure:
                status, headers = state.lookup_failure
                self.send_json(status, {"error": state.api_key}, headers)
            elif state.folder is None:
                self.send_json(404, {"error": "Folder not found"})
            else:
                self.send_json(200, state.folder)
        elif route == ("POST", self.folders_path):
            state.folder = self.read_json()
            self.send_json(200, None)
        elif route == ("PATCH", folder_path) and state.folder is not None:
            if state.device_paired_during_update:
                state.folder["devices"].append(state.device_paired_during_update)
            state.folder.update(self.read_json())
            self.send_json(200, None)
        elif route == ("GET", self.restart_required_path):
            self.send_json(200, {"requiresRestart": state.requires_restart})
        elif route == ("POST", self.restart_path):
            state.restarts += 1
            self.send_json(200, {"ok": "restarting"})
        else:
            self.send_json(404, {"error": "Unknown endpoint"})

    def read_json(self):
        return json.loads(self.rfile.read(int(self.headers["Content-Length"])))

    def send_json(self, status, data, headers=None):
        body = json.dumps(data).encode() if data is not None else b""
        self.send_response(status)
        self.send_header("Content-Type", "application/json")
        self.send_header("Content-Length", str(len(body)))
        for key, value in (headers or {}).items():
            self.send_header(key, value)
        self.end_headers()
        self.wfile.write(body)

    do_GET = do_POST = do_PATCH = handle_request


class TestVaultSyncthingCli(unittest.TestCase):
    def setUp(self):
        scratch = ROOT / "tmp"
        scratch.mkdir(exist_ok=True)
        temporary = tempfile.TemporaryDirectory(prefix="vault-syncthing-", dir=scratch)
        self.addCleanup(temporary.cleanup)
        self.root = Path(temporary.name)
        self.vault = self.root / ".keepass"
        self.vault.mkdir(mode=0o700)
        state_home = self.root / "state"
        config_home = self.root / "config"
        self.env = {**os.environ, "XDG_STATE_HOME": str(state_home), "XDG_CONFIG_HOME": str(config_home)}
        self.config = state_home / "syncthing/config.xml"
        self.config.parent.mkdir(parents=True)
        self.legacy_config = config_home / "syncthing/config.xml"
        self.api_key = "private-test-syncthing-key"
        self.config.write_text(
            f"<configuration><gui><apikey>{self.api_key}</apikey></gui></configuration>",
            encoding="utf-8",
        )
        self.server = ThreadingHTTPServer(("127.0.0.1", 0), SyncthingStub)
        self.addCleanup(self.server.server_close)
        self.server.api_key = self.api_key
        self.server.folder = None
        self.server.requires_restart = False
        self.server.lookup_failure = None
        self.server.device_paired_during_update = None
        self.server.restarts = 0
        self.server.requests = []
        self.address = f"127.0.0.1:{self.server.server_port}"
        thread = Thread(target=self.server.serve_forever, kwargs={"poll_interval": 0.05})
        thread.start()
        self.addCleanup(thread.join)
        self.addCleanup(self.server.shutdown)

    def reconcile(self, address=None, config=None):
        argv = [str(ROOT / "bin/vault-service"), "syncthing-folder", "--vault-dir", str(self.vault),
                "--gui-address", address or self.address]
        if config is not None:
            argv.extend(["--config-xml", str(config)])
        result = subprocess.run(argv, env=self.env, capture_output=True, text=True, check=False, timeout=10)
        self.assertNotIn(self.api_key, result.stdout + result.stderr)
        return result

    def assert_managed_folder(self):
        folder = self.server.folder
        self.assertEqual(folder["id"], "keepass-vault")
        self.assertEqual(Path(folder["path"]), self.vault)
        self.assertEqual(folder["type"], "sendreceive")
        self.assertEqual(folder["versioning"]["type"], "simple")
        self.assertEqual(folder["versioning"]["params"]["keep"], "10")

    def test_creates_the_vault_folder_without_restarting_if_not_required(self):
        result = self.reconcile()
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assert_managed_folder()
        self.assertIn(("GET", SyncthingStub.restart_required_path), self.server.requests)
        self.assertEqual(self.server.restarts, 0)

    def test_reads_the_legacy_config_if_no_state_config_exists(self):
        self.legacy_config.parent.mkdir(parents=True)
        self.config.rename(self.legacy_config)
        result = self.reconcile()
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assert_managed_folder()

    def test_repairs_drift_and_preserves_paired_devices_when_restart_is_required(self):
        android = {"deviceId": "android-device", "encryptionPassword": ""}
        newly_paired = {"deviceId": "new-device", "encryptionPassword": ""}
        self.server.folder = {
            "id": "keepass-vault", "label": "Personal", "path": str(self.root / "old"),
            "type": "sendonly", "versioning": {"type": "staggered", "params": {"maxAge": "60"}},
            "devices": [android],
        }
        self.server.device_paired_during_update = newly_paired
        self.server.requires_restart = True

        result = self.reconcile()
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assert_managed_folder()
        self.assertEqual(self.server.folder["devices"], [android, newly_paired])
        self.assertEqual(self.server.folder["label"], "Personal")
        self.assertEqual(self.server.restarts, 1)
        self.assertLess(
            self.server.requests.index(("GET", SyncthingStub.restart_required_path)),
            self.server.requests.index(("POST", SyncthingStub.restart_path)),
        )

        self.server.requires_restart = False
        self.server.requests.clear()
        result = self.reconcile()
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assert_managed_folder()
        self.assertEqual(self.server.folder["devices"], [android, newly_paired])
        self.assertTrue(all(method == "GET" for method, _ in self.server.requests))
        self.assertEqual(self.server.restarts, 1)

    def test_refuses_non_loopback_and_url_like_addresses_before_issuing_requests(self):
        port = self.server.server_port
        for address in (f"0.0.0.0:{port}", f"192.0.2.1:{port}", f"localhost:{port}",
                        f"192.0.2.1@{self.address}", f"http://{self.address}"):
            with self.subTest(address=address):
                self.assertNotEqual(self.reconcile(address=address).returncode, 0)
                self.assertEqual(self.server.requests, [])

    def test_refuses_symlink_config_and_ancestor_before_issuing_requests(self):
        link = self.root / "linked.xml"
        link.symlink_to(self.config)
        ancestor = self.root / "linked-dir"
        ancestor.symlink_to(self.config.parent, target_is_directory=True)
        original = self.config.read_bytes()
        for config in (link, ancestor / self.config.name):
            with self.subTest(config=config):
                self.assertNotEqual(self.reconcile(config=config).returncode, 0)
                self.assertEqual(self.server.requests, [])
                self.assertEqual(self.config.read_bytes(), original)

    def test_failed_lookup_does_not_leak_the_key_follow_redirects_or_create_a_folder(self):
        for status, headers in ((500, {}), (302, {"Location": f"http://{self.address}/redirect"})):
            with self.subTest(status=status):
                self.server.requests.clear()
                self.server.lookup_failure = (status, headers)
                self.assertNotEqual(self.reconcile().returncode, 0)
                self.assertEqual(self.server.requests, [("GET", "/rest/config/folders/keepass-vault")])
                self.assertIsNone(self.server.folder)
                self.assertEqual(self.server.restarts, 0)


class TestVaultSyncthingConfig(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.evaluated = evaluate('''
          let
            st = h.config.services.syncthing;
          in {
            inherit (st) enable guiAddress overrideDevices overrideFolders;
            inherit (st.settings) folders options;
            reconcile = h.config.systemd.user.services.vault-syncthing-folder or null;
          }
        ''')

    def test_syncthing_operates_on_the_lan_without_overriding_devices_or_folders(self):
        syncthing = self.evaluated
        self.assertTrue(syncthing["enable"])
        self.assertEqual(syncthing["guiAddress"], "127.0.0.1:8384")
        self.assertFalse(syncthing["overrideDevices"])
        self.assertFalse(syncthing["overrideFolders"])
        self.assertEqual(syncthing["folders"], {})
        self.assertFalse(syncthing["options"]["globalAnnounceEnabled"])
        self.assertTrue(syncthing["options"]["localAnnounceEnabled"])
        self.assertFalse(syncthing["options"]["natEnabled"])
        self.assertFalse(syncthing["options"]["relaysEnabled"])
        self.assertEqual(syncthing["options"]["urAccepted"], -1)
        self.assertFalse(syncthing["options"]["crashReportingEnabled"])
        self.assertEqual(syncthing["options"]["autoUpgradeIntervalH"], 0)

    def test_default_target_reconciles_the_folder_privately_after_syncthing_init(self):
        reconcile = self.evaluated["reconcile"]
        self.assertIsNotNone(reconcile)
        self.assertIn("default.target", reconcile["Install"]["WantedBy"])
        self.assertIn("syncthing-init.service", reconcile["Unit"]["After"])
        self.assertIn("syncthing-init.service", reconcile["Unit"]["Requires"])
        service = reconcile["Service"]
        self.assertEqual(service["Type"], "oneshot")
        self.assertEqual(service["UMask"], "0077")
        command, = service["ExecStart"]
        argv = shlex.split(command)
        if Path(argv[0]).name == "python3":
            argv = argv[1:]
        self.assertEqual(Path(argv[0]).name, "vault-service")
        self.assertEqual(argv[1], "syncthing-folder")
        self.assertEqual(argv[argv.index("--gui-address") + 1], self.evaluated["guiAddress"])

    def test_nixos_firewall_allows_sync_and_discovery_but_not_the_gui(self):
        firewall = evaluate_nixos_config(
            "networking.firewall", "--apply", '''
                { enable, allowedTCPPorts, allowedUDPPorts, ... }:
                { inherit enable allowedTCPPorts allowedUDPPorts; }
            ''',
        )
        self.assertTrue(firewall["enable"])
        self.assertIn(22000, firewall["allowedTCPPorts"])
        self.assertTrue({22000, 21027}.issubset(firewall["allowedUDPPorts"]))
        self.assertNotIn(8384, firewall["allowedTCPPorts"])
        self.assertNotIn(8384, firewall["allowedUDPPorts"])
