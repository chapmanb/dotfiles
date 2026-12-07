"""Offline structural checks; Nix builds remain a separate host preflight gate."""

import hashlib
import json
import os
from pathlib import Path
import re
import subprocess
import tempfile
import unittest


ROOT = Path(__file__).resolve().parents[1]
UNSTABLE_PACKAGES = {
    "neovim", "uv", "pixi", "bun", "python315", "deno", "pnpm",
    "ruff", "pyright", "rclone", "restic", "glab", "brave", "google-chrome",
}
EXISTING_HOME_PACKAGES = {
    "ripgrep", "fd", "bat", "fzf", "jq", "rclone", "restic", "pkgs.unstable.zstd", "git", "glab",
    "neovim", "ghostty", "tmux", "awscli2", "snowflake-cli", "babashka", "clojure", "leiningen",
    "ruff", "pyright", "tree-sitter", "xclip", "wl-clipboard", "pass", "gnupg",
    "pkgs.unstable.nodejs_24", "python315", "uv", "pixi", "bun", "deno", "pnpm",
    "brave", "libreoffice", "inkscape",
    "gh", "go-task", "glow", "pkgs.unstable.mdfried", "lazygit", "gitu", "mdbook", "pandoc", "pkgs.unstable.harper",
    "clj-kondo", "clojure-lsp",
    "kubectl", "kubernetes-helm", "k9s", "argo-workflows", "terraform", "terraform-docs", "google-cloud-sdk",
    "crane", "pkgs.unstable.gcx", "pre-commit", "pkgs.unstable.prek", "ffmpeg", "graphviz", "imagemagick", "qpdf", "sqlite", "ncdu", "parallel",
    "datamash", "tree", "fx", "jetbrains-mono",
}
AGENT_CONFIG_PACKAGES = {
    "bubblewrap", "gnupatch", "curl", "xdg-utils", "socat", "yt-dlp",
    "gitleaks", "semgrep", "trivy",
}
PYTHON_MATRIX = {
    "python315", "(lib.setPrio 6 python314)", "(lib.setPrio 7 python313)",
    "(lib.setPrio 8 python312)", "(lib.setPrio 9 python311)",
}
HOME_PACKAGES = (EXISTING_HOME_PACKAGES | AGENT_CONFIG_PACKAGES | PYTHON_MATRIX
                 | {"mysql84", "keyringWithGar"})
STABLE_INPUTS = (
    ("nixpkgs", "NixOS", "nixpkgs", "nixos-26.05"),
    ("home-manager", "nix-community", "home-manager", "release-26.05"),
)
# SHA-256 of the static user configs at import time, independent of production Nix.
IMPORTED_CONFIGS = {
    "config/herdr/config.toml": "8633509a5812dc6330a2ea2ca21064e78a98f9d26437bfd0c768cfa0bb351bdc",
}
RETIRED_FILES = (
    "install", "install.conf.yaml", "Xresources", "alot/config", "alot/hooks.py",
    "bootstrap/backup.sh", "bootstrap/packages.sh", "bootstrap/sync_from_drive.sh",
    "bootstrap/sync_to_drive.sh", "bootstrap/transfer.sh", "bootstrap/vim.clj",
    "emacs_d_brad/extensions.el", "emacs_d_brad/packages.el", "emacs_d_brad/secrets.el.gpg",
    "emacs_d_org-roam/packages.el", "flake8", "notmuch-config", "notmuch/notmuch-clean.sh",
    "notmuch/notmuch-poll.py", "offlineimap.py", "offlineimaprc", "pep8", "pylintrc",
    "spacemacs", "xmonad.hs", "yapf.cfg",
)


def declared_home_packages(home):
    packages = re.search(r"home\.packages = with pkgs;\s*\[([^]]+)\];", home)
    if packages is None:
        raise ValueError("home.packages declaration not found")
    return re.findall(r"\([^()]+\)|\S+", packages.group(1))


class TestFlakeAndHome(unittest.TestCase):
    def assert_home_package_baseline(self, home):
        declared = declared_home_packages(home)
        self.assertTrue(HOME_PACKAGES.issubset(declared), HOME_PACKAGES - set(declared))
        self.assertEqual(len(declared), len(set(declared)), "Duplicate home.packages entries")

    def assert_stable_lock_inputs(self, nodes):
        for name, owner, repo, ref in STABLE_INPUTS:
            with self.subTest(input=name):
                self.assertEqual(nodes[name]["original"], {
                    "owner": owner, "repo": repo, "ref": ref, "type": "github",
                })
                locked = nodes[name]["locked"]
                for key, value in {"owner": owner, "repo": repo, "type": "github"}.items():
                    self.assertEqual(locked[key], value)
                self.assertRegex(locked["rev"], r"^[0-9a-f]{40}$")
                self.assertRegex(locked["narHash"], r"^sha256-")
                self.assertIs(type(locked["lastModified"]), int)
                self.assertGreater(locked["lastModified"], 0)

    def test_flake_inputs_overlay_and_outputs(self):
        flake = (ROOT / "flake.nix").read_text()
        for declaration in (
            'nixpkgs.url = "github:NixOS/nixpkgs/nixos-26.05";',
            'nixpkgs-unstable.url = "github:NixOS/nixpkgs/nixos-unstable";',
            'url = "github:nix-community/home-manager/release-26.05";',
            'inputs.nixpkgs.follows = "nixpkgs";',
            'system = "x86_64-linux";',
            'unstable = import nixpkgs-unstable',
            'inherit unstable;',
            'semgrep = (import nixpkgs { inherit system; inherit (prev) config; }).semgrep;',
            'pkgs = import nixpkgs',
            'overlays = [ unstableOverlay ];',
            'overlays.default = unstableOverlay;',
        ):
            with self.subTest(declaration=declaration):
                self.assertIn(declaration, flake)
        overlay = re.search(r"inherit \(unstable\)([^;]+);", flake)
        self.assertIsNotNone(overlay)
        self.assertEqual(set(overlay.group(1).split()), UNSTABLE_PACKAGES)
        self.assertRegex(
            flake,
            r'homeConfigurations\."bchapman@bchapman-ubnt" = home-manager\.lib\.homeManagerConfiguration\s*\{\s*inherit pkgs;\s*modules = \[\s*./home\s*./home/ghostty\.nix\s*\{\s*targets.genericLinux.enable = true;[^}]*\}\s*\];',
        )
        self.assertRegex(
            flake,
            r'nixosConfigurations\.bchapman-ubnt = nixpkgs\.lib\.nixosSystem\s*\{\s*inherit system;\s*modules = \[\s*./hosts/bchapman-ubnt',
        )
        self.assertIn("home-manager.nixosModules.home-manager", flake)
        self.assertIn("nixpkgs.overlays = [ unstableOverlay ];", flake)
        self.assertIn("home-manager.useGlobalPkgs = true;", flake)
        self.assertIn("home-manager.useUserPackages = true;", flake)
        self.assertIn("home-manager.users.bchapman.imports = [ ./home ./home/ghostty.nix ];", flake)
        self.assertEqual(flake.count("config.allowUnfree = true;"), 3)

    def test_flake_26_05_and_daemon_profile_declaration(self):
        flake = (ROOT / "flake.nix").read_text()
        nodes = json.loads((ROOT / "flake.lock").read_text())["nodes"]
        self.assert_stable_lock_inputs(nodes)
        for name, owner, repo, ref in STABLE_INPUTS:
            with self.subTest(input=name):
                self.assertIn(f'url = "github:{owner}/{repo}/{ref}";', flake)
        self.assertEqual(nodes["home-manager"]["inputs"]["nixpkgs"], ["nixpkgs"])
        self.assertIn('home.stateVersion = "24.11";', (ROOT / "home/default.nix").read_text())
        self.assertIn('system.stateVersion = "24.11";',
                      (ROOT / "hosts/bchapman-ubnt/default.nix").read_text())

        click = re.search(
            r"click = pyPrev\.click\.overridePythonAttrs \(old: \{(.*?)\n            \}\);",
            flake, re.DOTALL,
        )
        self.assertIsNotNone(click)
        self.assertIn('version = "8.1.7";', click.group(1))
        source = re.search(r"src = unstable\.fetchFromGitHub \{(.*?)\};",
                           click.group(1), re.DOTALL)
        self.assertIsNotNone(source)
        self.assertEqual(" ".join(source.group(1).split()),
                         'owner = "pallets"; repo = "click"; tag = "8.1.7"; '
                         'hash = "sha256-8YqIKRyw5MegnRwAO7YTCZateEFQFTH2PHpE8gTPTow=";')
        self.assertNotIn("prev.python312Packages.click", flake)

        self.assertIn('system = "x86_64-linux";', flake)
        daemon = re.search(
            r"packages\.\$\{system\}\.daemonProfile = pkgs\.symlinkJoin \{(.*?)\n      \};",
            flake, re.DOTALL,
        )
        self.assertIsNotNone(daemon)
        body = daemon.group(1)
        self.assertIn('name = "nix-daemon-profile-${pkgs.unstable.nixVersions.latest.version}";', body)
        paths = re.search(r"paths = \[(.*?)\];", body, re.DOTALL)
        self.assertIsNotNone(paths)
        self.assertEqual(paths.group(1).split(), [
            "pkgs.unstable.nixVersions.latest",
            "pkgs.unstable.nixVersions.latest.man",
            "pkgs.unstable.cacert",
        ])
        self.assertIn("passthru.nixVersion = pkgs.unstable.nixVersions.latest.version;", body)

    def test_ubuntu_ghostty_and_brave_desktop_integration(self):
        home = (ROOT / "home/default.nix").read_text()
        flake = (ROOT / "flake.nix").read_text()
        desktop = (ROOT / "home/ghostty.nix").read_text()
        standalone, nixos = flake.split("nixosConfigurations.bchapman-ubnt =", 1)
        self.assertIn("ghostty", home)
        self.assertIn("./home/ghostty.nix", standalone)
        self.assertIn("targets.genericLinux.enable = true;", standalone)
        self.assertIn("xdg.mime.enable = false;", standalone)
        self.assertIn("home-manager.users.bchapman.imports = [ ./home ./home/ghostty.nix ];", nixos)
        self.assertIn("home.packages = [ pkgs.xdg-terminal-exec ];", desktop)
        self.assertNotIn("pkgs.gnome-terminal", desktop)
        self.assertIn("xdg.mimeApps = {", desktop)
        mime = desktop.split("xdg.mimeApps = {", 1)[1].split("xdg.configFile =", 1)[0]
        self.assertIn("enable = true;", mime)
        self.assertIn("defaultApplications = {", mime)
        for handler in ("x-scheme-handler/http", "x-scheme-handler/https",
                        "text/html", "application/xhtml+xml"):
            self.assertIn(f'"{handler}" = [ "brave-browser.desktop" ];', mime)
        packages = re.search(r"home\.packages = with pkgs;\s*\[([^]]+)\];", home)
        self.assertIsNotNone(packages)
        self.assertIn("brave", packages.group(1).split())
        self.assertNotIn("redshift", packages.group(1).split())
        self.assertNotIn("excludePackages", (ROOT / "hosts/bchapman-ubnt/default.nix").read_text())
        self.assertIn('ghostty = "${pkgs.ghostty}/bin/ghostty";', desktop)
        self.assertIn('brave = "${pkgs.brave}/bin/brave";', desktop)
        self.assertNotIn("redshift", desktop)
        self.assertIn('browserExtensions = builtins.fromJSON (builtins.readFile ../config/chromium/extensions.json);', desktop)
        self.assertIn("programs.brave = {", desktop)
        self.assertIn("extensions = builtins.attrNames browserExtensions.extensions;", desktop)
        self.assertIn("home.sessionVariables.TERMINAL = ghostty;", desktop)
        self.assertIn('"org/gnome/desktop/default-applications/terminal"', desktop)
        self.assertIn("exec = ghostty;", desktop)
        self.assertIn('exec-arg = "-e";', desktop)
        self.assertIn('"xdg-terminals.list" = {', desktop)
        terminals = desktop.split('"xdg-terminals.list" = {', 1)[1].split("};", 1)[0]
        self.assertIn("force = true;", terminals)
        self.assertIn('text = "com.mitchellh.ghostty.desktop\\n";', terminals)
        self.assertIn("custom-keybindings = lib.mkAfter [", desktop)
        self.assertIn('"/org/gnome/settings-daemon/plugins/media-keys/custom-keybindings/ghostty/"', desktop)
        self.assertIn('"org/gnome/settings-daemon/plugins/media-keys/custom-keybindings/ghostty"', desktop)
        self.assertIn('binding = "<Primary><Alt>t";', desktop)
        self.assertIn("command = ghostty;", desktop)
        self.assertIn('"org/gnome/settings-daemon/plugins/color" = {', desktop)
        self.assertIn("night-light-enabled = true;", desktop)
        self.assertIn("night-light-schedule-automatic = true;", desktop)
        self.assertIn("night-light-last-coordinates = lib.hm.gvariant.mkTuple [ 42.36 (-71.06) ];", desktop)
        self.assertIn("night-light-temperature = lib.hm.gvariant.mkUint32 4500;", desktop)
        self.assertIn('"org/gnome/shell" = {', desktop)
        self.assertIn("disable-user-extensions = false;", desktop)
        self.assertIn('"auto-move-windows@gnome-shell-extensions.gcampax.github.com"', desktop)
        self.assertIn('"org/gnome/shell/extensions/auto-move-windows" = {', desktop)
        for placement in (
            '"brave-browser.desktop:2"',
            '"com.brave.Browser.desktop:2"',
            '"com.mitchellh.ghostty.desktop:3"',
        ):
            self.assertIn(placement, desktop)
        legacy, login = desktop.split('"autostart/com.mitchellh.ghostty.desktop".text =', 1)
        legacy = legacy.split('"autostart/gnome-terminal.desktop" =', 1)[1]
        self.assertIn("force = true;", legacy)
        self.assertIn("Hidden=true", legacy)
        ghostty_login, brave_login = login.split('"autostart/brave-browser.desktop" =', 1)
        for line in ("Type=Application", "Exec=${ghostty}", "TryExec=${ghostty}",
                     "Terminal=false", "OnlyShowIn=GNOME;", "X-GNOME-Autostart-enabled=true"):
            self.assertIn(line, ghostty_login)
        self.assertNotIn("Hidden=true", ghostty_login)
        self.assertIn("force = true;", brave_login)
        for line in ("Type=Application", "Name=Brave Web Browser", "Exec=${brave}",
                     "TryExec=${brave}", "Terminal=false", "OnlyShowIn=GNOME;",
                     "X-GNOME-Autostart-enabled=true"):
            self.assertIn(line, brave_login)
        self.assertNotIn("/usr/bin/gnome-terminal", desktop)
        self.assertNotIn("/usr/bin/brave-browser", desktop)

    def test_ghostty_desktop_launcher_bypasses_systemd_activation(self):
        desktop = (ROOT / "home/ghostty.nix").read_text()
        self.assertIn('ghostty = "${pkgs.ghostty}/bin/ghostty";', desktop)
        entry = re.search(
            r'xdg\.desktopEntries\."com\.mitchellh\.ghostty" = '
            r'lib\.mkIf config\.targets\.genericLinux\.enable \{(.*?)\n  \};',
            desktop, re.DOTALL,
        )
        self.assertIsNotNone(entry, "Ubuntu needs an override of the existing desktop ID")
        body = entry.group(1)
        for declaration in (
            'name = "Ghostty";',
            'exec = "${ghostty} --gtk-single-instance=true";',
            'icon = "com.mitchellh.ghostty";',
            'categories = [ "System" "TerminalEmulator" ];',
            'terminal = false;',
            'startupNotify = true;',
            'Version = "1.0";',
            'DBusActivatable = "false";',
            'TryExec = ghostty;',
            'StartupWMClass = "com.mitchellh.ghostty";',
            'Keywords = "terminal;tty;pty;";',
            'X-GNOME-UsesNotifications = "true";',
            'X-TerminalArgExec = "-e";',
            'X-TerminalArgTitle = "--title=";',
            'X-TerminalArgAppId = "--class=";',
            'X-TerminalArgDir = "--working-directory=";',
            'X-TerminalArgHold = "--wait-after-command";',
        ):
            with self.subTest(declaration=declaration):
                self.assertIn(declaration, body)
        self.assertRegex(
            body,
            r'actions\.new-window = \{\s*name = "New Window";\s*'
            r'exec = "\$\{ghostty\} --gtk-single-instance=true";\s*\};',
        )
        self.assertNotIn("systemd.user.services", desktop)

    def test_ghostty_jetbrains_mono_font_is_nix_managed(self):
        desktop = (ROOT / "home/ghostty.nix").read_text()
        entry = re.search(
            r'"ghostty/config\.ghostty"\.text = \'\'(.*?)\'\';',
            desktop, re.DOTALL,
        )
        self.assertIsNotNone(entry, "Ghostty's active config filename must be managed")
        settings = [line.strip() for line in entry.group(1).splitlines() if line.strip()]
        self.assertEqual(settings, ["font-family = JetBrains Mono", "font-size = 11"])
        self.assertNotIn('"ghostty/config.ghostty".force', desktop)
        home = (ROOT / "home/default.nix").read_text()
        packages = re.search(r"home\.packages = with pkgs;\s*\[([^]]+)\];", home)
        self.assertIsNotNone(packages)
        self.assertIn("jetbrains-mono", packages.group(1).split())
        self.assertIn("fonts.fontconfig.enable = true;", home)
        self.assertNotIn("fonts.fontconfig.defaultFonts", home)

    def test_ubuntu_uses_native_mime_database(self):
        flake = (ROOT / "flake.nix").read_text()
        standalone = flake.split('homeConfigurations."bchapman@bchapman-ubnt" =', 1)[1]
        standalone, nixos = standalone.split("nixosConfigurations.bchapman-ubnt =", 1)
        self.assertIn("xdg.mime.enable = false;", standalone)
        self.assertNotIn("xdg.mime.enable", nixos)
        self.assertNotIn("xdg.mime.enable", (ROOT / "home/default.nix").read_text())

    def test_readme_documents_root_backup_stage_helper_and_host_recovery(self):
        readme = (ROOT / "README.md").read_text()
        for required in (
            "/usr/local/sbin/dotfiles-backup-stage", "protected-host-config.tar.gz",
            "protected-host-config.SHA256SUMS", "host-inventory/",
            "~/.vpn/installers/cisco-secure-client-linux64-5.1.18.314-predeploy-deb-k9.tgz",
            "install-root-helper --execute --confirm", "sudo -n", "0600",
        ):
            with self.subTest(required=required):
                self.assertIn(required, readme)

    def test_home_manager_symlinks_packages_ca_vars_and_backup_timer(self):
        home = (ROOT / "home/default.nix").read_text()
        self.assertIn('dotfiles = "${config.home.homeDirectory}/.dotfiles";', home)
        links = {
            ".bashrc": "bashrc",
            ".gitconfig": "gitconfig",
            ".inputrc": "inputrc",
            ".tmux.conf": "tmux.conf",
            ".vimrc": "vimrc",
            ".config/pip/pip.conf": "pip.conf",
            ".config/uv/uv.toml": "config/uv/uv.toml",
            ".config/msmtp/config": "msmtprc",
            ".config/nvim/init.lua": "config/nvim/init.lua",
            ".config/nvim/nvim-pack-lock.json": "config/nvim/nvim-pack-lock.json",
            ".config/herdr/config.toml": "config/herdr/config.toml",
        }
        declared_links = dict(re.findall(
            r'^\s*"([^"]+)"\.source\s*=\s*config\.lib\.file\.mkOutOfStoreSymlink\s+'
            r'"\$\{dotfiles\}(?:/([^"]+))?"\s*;',
            home, re.MULTILINE,
        ))
        for destination, source in links.items():
            with self.subTest(destination=destination):
                self.assertEqual(declared_links.get(destination), source)
                self.assertTrue((ROOT / source).is_file())
        for destination, source in declared_links.items():
            with self.subTest(destination=destination):
                self.assertTrue((ROOT / source).exists(), source)
        for source, digest in IMPORTED_CONFIGS.items():
            with self.subTest(imported=source):
                self.assertEqual(hashlib.sha256((ROOT / source).read_bytes()).hexdigest(), digest)
        nvim_lock = json.loads((ROOT / "config/nvim/nvim-pack-lock.json").read_text())
        plugins = nvim_lock["plugins"]
        self.assertIn("vim-gnupg", plugins)
        for name, entry in plugins.items():
            with self.subTest(nvim_plugin=name):
                self.assertRegex(entry["rev"], r"^[0-9a-f]{40}$")
                self.assertTrue(entry["src"].startswith("https://"))
        scratch = ROOT / "tmp"
        scratch.mkdir(exist_ok=True)
        with tempfile.TemporaryDirectory(prefix="nvim-", dir=scratch) as temporary:
            work = Path(temporary)
            runtime = work / "runtime"
            runtime.mkdir(mode=0o700)
            subprocess.run(
                ["nvim", "--headless", "-u", "NONE", "-i", "NONE", "-c",
                 f'lua assert(loadfile({json.dumps(str(ROOT / "config/nvim/init.lua"))}))',
                 "-c", "qa!"],
                cwd=work,
                env={
                    **os.environ,
                    "NVIM_LOG_FILE": str(work / "nvim.log"),
                    "XDG_STATE_HOME": str(work / "state"),
                    "XDG_RUNTIME_DIR": str(runtime),
                },
                check=True,
                capture_output=True,
                text=True,
            )
        self.assert_home_package_baseline(home)
        variables = re.search(r"home\.sessionVariables = \{([^}]+)\};", home)
        self.assertIsNotNone(variables)
        for name in ("SSL_CERT_FILE", "REQUESTS_CA_BUNDLE", "CURL_CA_BUNDLE",
                     "NODE_EXTRA_CA_CERTS", "GIT_SSL_CAINFO"):
            self.assertIn(f'{name} = "/etc/ssl/certs/ca-certificates.crt";', variables.group(1))
        self.assertNotIn("LD_LIBRARY_PATH", variables.group(1))
        self.assertIn('home.username = "bchapman";', home)
        self.assertIn('home.homeDirectory = "/home/bchapman";', home)
        self.assertIn('home.stateVersion = "24.11";', home)
        self.assertIn('programs.home-manager.enable = true;', home)
        service, timer = home.split("systemd.user.timers.dotfiles-daily-backup =", 1)
        self.assertIn("systemd.user.services.dotfiles-daily-backup =", service)
        self.assertIn('X-SwitchMethod = "keep-old";', service)
        self.assertIn('Type = "oneshot";', service)
        self.assertIn('ExecStart = "/home/bchapman/.dotfiles/bin/daily-backup run";', service)
        self.assertIn('ExecStartPost = "/home/bchapman/.dotfiles/bin/nightly-maintenance";', service)
        self.assertIn('Environment = lib.mapAttrsToList (name: value: "${name}=${value}")', service)
        self.assertIn("config.home.sessionVariables //", service)
        self.assertIn('PATH = "${lib.makeBinPath config.home.packages}:/usr/bin:/bin";', service)
        self.assertIn('UMask = "0077";', service)
        self.assertIn('OnCalendar = "*-*-* 22:00:00 America/New_York";', timer)
        self.assertIn('Persistent = true;', timer)
        self.assertIn('Unit = "dotfiles-daily-backup.service";', timer)
        self.assertIn('Install.WantedBy = [ "timers.target" ];', timer)

    def test_declarative_userspace_packages_opengl_bridge_and_wezterm_retirement(self):
        home = (ROOT / "home/default.nix").read_text()
        self.assert_home_package_baseline(home)
        self.assertIn('".local/state/nix-opengl-driver".source = pkgs.unstable.mesa;', home)
        for source in ("flake.nix", "home/default.nix", "lib/dotfiles_migrate/daily_backup.py"):
            with self.subTest(source=source):
                self.assertNotIn("wezterm", (ROOT / source).read_text().lower())
        self.assertFalse((ROOT / "config/wezterm").exists())
        self.assertFalse((ROOT / "config/wezterm/wezterm.lua").exists())

    def test_mysql_clients_added_without_retiring_tools_or_adding_java(self):
        home = (ROOT / "home/default.nix").read_text()
        self.assert_home_package_baseline(home)

    def test_baseline_package_subset_gate_allows_additional_packages_and_structural_lock(self):
        home = (ROOT / "home/default.nix").read_text()
        self.assert_home_package_baseline(home)
        expanded = home.replace("    mysql84\n", "    mysql84 additional-agent-tool\n", 1)
        self.assertIn("additional-agent-tool", declared_home_packages(expanded))
        self.assert_home_package_baseline(expanded)
        for invalid in (
            home.replace("    mysql84\n", "    mysql84 mysql84\n", 1),
            home.replace("    mysql84\n", "", 1),
        ):
            with self.assertRaises(AssertionError):
                self.assert_home_package_baseline(invalid)

        nodes = json.loads((ROOT / "flake.lock").read_text())["nodes"]
        self.assert_stable_lock_inputs(nodes)
        for name, owner, repo, ref in STABLE_INPUTS:
            locked = nodes[name]["locked"]
            locked["rev"] = "a" * 40 if locked["rev"] != "a" * 40 else "b" * 40
            locked["narHash"] = "sha256-AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA="
            locked["lastModified"] += 1
        self.assert_stable_lock_inputs(nodes)

    def test_declarative_python_matrix_and_gar_keyring(self):
        home = (ROOT / "home/default.nix").read_text()
        declared = declared_home_packages(home)
        self.assertTrue(PYTHON_MATRIX.issubset(declared))
        for package in PYTHON_MATRIX | {"keyringWithGar"}:
            with self.subTest(package=package):
                self.assertEqual(declared.count(package), 1)
        composition = re.search(
            r'keyringWithGar = pkgs\.runCommand "keyring-with-gar" \{(.*?)\n  \'\';',
            home, re.DOTALL,
        )
        self.assertIsNotNone(composition, "keyring needs a scoped GAR-enabled runtime")
        self.assertEqual(
            " ".join(composition.group(1).split()),
            'meta.mainProgram = "keyring"; } \'\' '
            'mkdir -p "$out/bin" '
            'ln -s "${pkgs.python3.withPackages (ps: [ ps.keyring '
            'ps.keyrings-google-artifactregistry-auth ])}/bin/keyring" "$out/bin/keyring"',
        )
        wrapper = re.search(
            r"wrapManylinuxPython = python: pkgs\.symlinkJoin \{(.*?)\n  \};",
            home, re.DOTALL,
        )
        self.assertIsNotNone(wrapper, "Nix Python runtimes must resolve manylinux libraries via ELF RPATH")
        for token in (
            'nativeBuildInputs = [ pkgs.patchelf ];',
            '--add-needed libstdc++.so.6',
            '--add-needed libz.so.1',
            '--force-rpath',
            '--set-rpath "${manylinuxLibraryPath}:$existingRpath"',
        ):
            with self.subTest(token=token):
                self.assertIn(token, wrapper.group(1))
        for version in ("315", "314", "313", "312", "311"):
            with self.subTest(python=version):
                self.assertIn(f"python{version} = wrapManylinuxPython pkgs.python{version};", home)
        uv_wrapper = re.search(r"uv = pkgs\.symlinkJoin \{(.*?)\n  \};", home, re.DOTALL)
        self.assertIsNotNone(uv_wrapper, "uv must prefer Nix Python runtimes with prebuilt wheel support")
        for token in (
            "paths = [ pkgs.uv ];",
            '--prefix PATH : "${config.home.profileDirectory}/libexec/uv-python:${python314}/bin"',
        ):
            with self.subTest(uv=token):
                self.assertIn(token, uv_wrapper.group(1))

    def test_bashrc_cd_activates_healthy_venv_and_skips_broken_python_symlink(self):
        shell = (ROOT / "bashrc").read_text()
        cd_function = re.search(r"function cd\(\) \{.*?\n\}", shell, re.DOTALL)
        self.assertIsNotNone(cd_function)
        self.assertIn(
            '[[ -f "${DEFAULT_ENV_PATH}/bin/activate" && '
            '-x "${DEFAULT_ENV_PATH}/bin/python" ]]', cd_function.group(0),
        )
        # Exercise only the cd hook, without sourcing host-specific shell startup files.
        with tempfile.TemporaryDirectory(prefix="test-cd-venv-") as temporary:
            home = Path(temporary)
            for state in ("broken", "healthy", "not-executable", "missing-activate"):
                with self.subTest(venv=state):
                    project = home / state
                    bindir = project / ".venv/bin"
                    bindir.mkdir(parents=True)
                    if state != "missing-activate":
                        (bindir / "activate").write_text(
                            'export VIRTUAL_ENV="$PWD/.venv"\n'
                            'deactivate() { unset VIRTUAL_ENV; }\n'
                        )
                    python = bindir / "python"
                    if state == "broken":
                        python.symlink_to(home / "retired-python")
                        self.assertTrue(python.is_symlink())
                        self.assertFalse(python.exists())
                    else:
                        python.write_text("#!/bin/sh\nexit 0\n")
                        python.chmod(0o644 if state == "not-executable" else 0o755)
                    result = subprocess.run(
                        ["bash", "--noprofile", "--norc", "-c",
                         cd_function.group(0) + '\ncd "$1"\nprintf "VIRTUAL_ENV=%s\\n" "${VIRTUAL_ENV-}"',
                         "bash", str(project)],
                        cwd=home, env={"HOME": str(home), "PATH": "/usr/bin:/bin"},
                        check=True, text=True, capture_output=True,
                    )
                    self.assertEqual(result.stderr, "")
                    if state == "healthy":
                        venv = project / ".venv"
                        self.assertEqual(result.stdout, f"Activating {venv}\nVIRTUAL_ENV={venv}\n")
                    else:
                        self.assertEqual(result.stdout, "VIRTUAL_ENV=\n")
                        self.assertNotIn("Activating ", result.stdout)

    def test_mysql84_slowlog_runtime_is_declared_and_scoped(self):
        home = (ROOT / "home/default.nix").read_text()
        # Check the declaration offline; built help and log parsing are separate gates.
        composition = re.search(r"mysql84 = pkgs\.symlinkJoin \{(.*?)\n  \};", home, re.DOTALL)
        self.assertIsNotNone(composition, "mysql84 must retain upstream with a scoped runtime repair")
        body = composition.group(1)
        self.assertIn('name = "mysql-${pkgs.mysql84.version}-slowlog-runtime";', body)
        self.assertIn("paths = [ pkgs.mysql84 ];", body)
        self.assertIn("nativeBuildInputs = [ pkgs.makeWrapper ];", body)
        post_build = re.search(r"postBuild = ''(.*?)'';", body, re.DOTALL)
        self.assertIsNotNone(post_build)
        # Only this link is replaced. makeWrapper adds the original script before
        # the forwarded argv and prefixes PATH only inside the helper process.
        self.assertEqual(
            " ".join(post_build.group(1).replace("\\\n", " ").split()),
            'rm "$out/bin/mysqldumpslow" '
            'makeWrapper ${pkgs.perl}/bin/perl "$out/bin/mysqldumpslow" '
            '--add-flags "${pkgs.mysql84}/bin/mysqldumpslow" '
            '--prefix PATH : "${pkgs.mysql84}/bin"',
        )
        self.assertNotIn("overrideAttrs", body)
        self.assertNotIn("home.sessionVariables.PATH", home)
        packages = re.search(r"home\.packages = with pkgs;\s*\[([^]]+)\];", home)
        self.assertIsNotNone(packages)
        self.assertEqual(packages.group(1).split().count("mysql84"), 1)
        self.assertNotIn("mysql80", home)
        self.assertNotIn("perl", packages.group(1).split())

    def test_gke_and_helm_plugins_are_declared_in_home(self):
        home = (ROOT / "home/default.nix").read_text()
        self.assertIn(
            "google-cloud-sdk = pkgs.google-cloud-sdk.withExtraComponents [\n"
            "    pkgs.google-cloud-sdk.components.gke-gcloud-auth-plugin\n"
            "  ];",
            home,
        )
        self.assertIn(
            "kubernetes-helm = pkgs.wrapHelm pkgs.kubernetes-helm {\n"
            "    plugins = [ pkgs.kubernetes-helmPlugins.helm-diff ];\n"
            "  };",
            home,
        )
        packages = re.search(r"home\.packages = with pkgs;\s*\[([^]]+)\];", home)
        self.assertIsNotNone(packages)
        for pkg in ("google-cloud-sdk", "kubernetes-helm", "crane"):
            self.assertEqual(packages.group(1).split().count(pkg), 1, pkg)

    def test_bashrc_retires_legacy_managers_and_dormant_nixos_reference(self):
        shell = (ROOT / "bashrc").read_text()
        for legacy in ("/home/linuxbrew", ".nvm", "NVM_DIR", "google-cloud-sdk"):
            self.assertNotIn(legacy, shell)
        host = (ROOT / "hosts/bchapman-ubnt/default.nix").read_text()
        self.assertIn("environment.systemPackages = with pkgs; [ brave google-chrome zoom-us ];", host)
        self.assertNotIn("wezterm", host)
        self.assertIn("imports = [ ./cisco-vpn.nix ./bind-mounts.nix ];", host)
        cisco = (ROOT / "hosts/bchapman-ubnt/cisco-vpn.nix").read_text()
        self.assertIn("/opt/.cisco/certificates/ca", cisco)
        self.assertIn("public root certificates", cisco)
        self.assertIn('test -x "$out/usr/bin/xdg-open"', cisco)
        self.assertIn('unitConfig.RequiresMountsFor = [ "/mnt/ubuntu" ];', cisco)
        mounts = (ROOT / "hosts/bchapman-ubnt/bind-mounts.nix").read_text()
        self.assertIn('"x-systemd.requires-mounts-for=/mnt/ubuntu"', mounts)
        self.assertIn('depends = [ "/mnt/ubuntu" ];', mounts)

        flake = (ROOT / "flake.nix").read_text()
        overlay = re.search(r"inherit \(unstable\)([^;]+);", flake)
        self.assertIsNotNone(overlay)
        self.assertNotIn("zstd", overlay.group(1).split())
        self.assertNotIn("nodejs_24", overlay.group(1).split())
        self.assertNotIn("harper", overlay.group(1).split())
        self.assertNotIn("prek", overlay.group(1).split())
        self.assertNotIn("gcx", overlay.group(1).split())
        self.assertNotIn("mdfried", overlay.group(1).split())
        home_module = (ROOT / "home/default.nix").read_text()
        packages = re.search(r"home\.packages = with pkgs;\s*\[([^]]+)\];", home_module)
        self.assertIsNotNone(packages)
        self.assertIn("pkgs.unstable.zstd", packages.group(1).split())
        self.assertNotIn("zstd", packages.group(1).split())
        self.assertIn("pkgs.unstable.nodejs_24", packages.group(1).split())
        self.assertNotIn("nodejs_24", packages.group(1).split())
        self.assertIn("pkgs.unstable.harper", packages.group(1).split())
        self.assertNotIn("harper", packages.group(1).split())
        self.assertIn("pkgs.unstable.prek", packages.group(1).split())
        self.assertNotIn("prek", packages.group(1).split())
        self.assertIn("pkgs.unstable.gcx", packages.group(1).split())
        self.assertNotIn("gcx", packages.group(1).split())
        self.assertIn("pkgs.unstable.mdfried", packages.group(1).split())
        self.assertNotIn("mdfried", packages.group(1).split())

        with tempfile.TemporaryDirectory(prefix="test-shell-transition-") as temporary:
            home = Path(temporary)
            nvm = home / ".nvm/nvm.sh"
            nvm.parent.mkdir()
            nvm.write_text('export PATH="$NVM_DIR/versions/node/test/bin:$PATH"\n')
            session = home / ".nix-profile/etc/profile.d/hm-session-vars.sh"
            environment = {
                "HOME": str(home), "USER": "dotfiles-transition-test", "PATH": "/usr/bin:/bin",
            }
            legacy = {
                "/home/linuxbrew/.linuxbrew/bin", "/home/linuxbrew/.linuxbrew/sbin",
                str(home / ".local/share/pnpm"), str(home / ".deno/bin"),
                str(home / ".pixi/bin"), str(home / ".nvm/versions/node/test/bin"),
            }
            agents = {str(home / ".local/bin"), str(home / ".bun/bin")}
            for activated in (False, True):
                if activated:
                    session.parent.mkdir(parents=True)
                    session.write_text('export PATH="$HOME/.nix-profile/bin:$PATH"\n')
                # Simulate a local override that would otherwise shadow Nix tools.
                (home / ".bashrc.local").write_text('export PATH="/usr/local/bin:$PATH"\n')
                for interactive in (False, True):
                    with self.subTest(home_manager=activated, interactive=interactive):
                        result = subprocess.run(
                            ["bash", "--noprofile", "--norc", *(["-i"] if interactive else []), "-c",
                             '. "$1"; printf "%s\\n" "$PATH"', "bash", str(ROOT / "bashrc")],
                            env=environment, check=True, text=True, capture_output=True,
                        )
                        paths = result.stdout.strip().split(os.pathsep)
                        self.assertTrue(agents.issubset(paths), paths)
                        self.assertIn("/usr/bin", paths)
                        self.assertIn(str(home / ".nix-profile/bin"), paths)
                        self.assertTrue(legacy.isdisjoint(paths), paths)
                        self.assertLess(paths.index(str(home / ".nix-profile/bin")),
                                        paths.index("/usr/local/bin"))

    def test_shell_git_updates_and_legacy_file_retirement(self):
        shell = (ROOT / "bashrc").read_text()
        subprocess.run(["bash", "-n", str(ROOT / "bashrc")], check=True)
        self.assertIn('. "$HOME/.nix-profile/etc/profile.d/hm-session-vars.sh"', shell)
        self.assertIn('. "/etc/profiles/per-user/$USER/etc/profile.d/hm-session-vars.sh"', shell)
        self.assertIn('export PATH="$PATH:$HOME/.local/bin:$HOME/.bun/bin"', shell)
        # Non-interactive shells also need the runtime and trust environment.
        self.assertLess(shell.index("hm-session-vars.sh"), shell.index("[[ $- == *i* ]] || return"))
        self.assertLess(shell.index("$HOME/.local/bin"), shell.index("[[ $- == *i* ]] || return"))
        self.assertNotIn("GIT_SSL_NO_VERIFY=true", shell)
        git = (ROOT / "gitconfig").read_text()
        self.assertIn("helper = !glab auth git-credential", git)
        self.assertNotIn("!/usr/bin/glab auth git-credential", git)
        for name in RETIRED_FILES:
            with self.subTest(retired=name):
                path = ROOT / name
                self.assertFalse(path.exists() or path.is_symlink(), name)
        # The checkout metadata/submodule is intentionally left for a later cleanup.
        self.assertTrue((ROOT / ".gitmodules").is_file())
        self.assertTrue((ROOT / "dotbot").is_dir())

    def _nightly_workspace(self):
        scratch = ROOT / "tmp"
        scratch.mkdir(exist_ok=True)
        return tempfile.TemporaryDirectory(prefix="test-nightly-maintenance-", dir=scratch)

    def _nightly_stub(self, path, body):
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text(
            '#!/usr/bin/env bash\n'
            'log_call() { printf "%s\\t%s\\n" "$1" "$PATH" >> "$CALL_LOG"; }\n'
            + body
        )
        path.chmod(0o755)

    def _nightly_maintenance_env(self, root):
        home = root / "home"
        downloads = root / "downloads"
        downloads.mkdir()
        for repo in ("acs-mirror", "ginkgo-software-mirror", "acs-scheduler"):
            (home / "ginkgo/code" / repo).mkdir(parents=True)
        for path, failure in (
            ("home/.dotfiles/bin/daily-backup", "FAIL_MAINTENANCE"),
            ("home/.dotfiles/bin/system-update", "FAIL_MAINTENANCE"),
            ("bin/npx", "FAIL_NPX"),
            ("bin/uv", "FAIL_UV"),
            ("bin/git", "FAIL_GIT"),
            ("bin/systemctl", None),
            ("bin/dbus-send", None),
        ):
            body = f'log_call "{Path(path).name} $*"\n'
            if failure:
                body += f'exit "${{{failure}:-0}}"\n'
            self._nightly_stub(root / path, body)
        self._nightly_stub(root / "bin/date", 'echo "${FAKE_HOUR:-22}"\n')
        self._nightly_stub(root / "bin/curl", '''
while (( $# )); do
    case "$1" in
        -o|--output) output=$2; shift ;;
        --output=*) output=${1#*=} ;;
        https://*) url=$1 ;;
    esac
    shift
done
log_call "download ${url:?}"
case "$url" in
    https://catalyst-skills.prod.ginkgo.zone/*|https://catalyst.example/*) tool=catalyst-agent ;;
    https://aa-agent-factory.prod.ginkgo.zone/*|https://factory.example/*) tool=agent-factory ;;
    https://skills.prod.ginkgo.zone/*|https://warehouse.example/*) tool=ginkgo-skills-warehouse ;;
    *) exit 1 ;;
esac
printf '%s\\n' "${output:?}" >> "$FIXTURES/download-paths"
if [[ "$tool" == catalyst-agent && ${CATALYST_RESPONSE:-} == no-shebang ]]; then
    printf '# proxy error, not an installer\\n' > "$output"
    cat "$FIXTURES/$tool" >> "$output"
else
    cp "$FIXTURES/$tool" "$output" || exit
fi
if [[ "$tool" == catalyst-agent && ${CATALYST_RESPONSE:-} == download-failure ]]; then
    exit 18
fi
''')
        fixtures = root / "fixtures"
        for tool in ("catalyst-agent", "agent-factory", "ginkgo-skills-warehouse"):
            body = f'log_call "install {tool} $#"\n'
            if tool == "ginkgo-skills-warehouse":
                body += 'printf "%s\\n" "${GINKGO_SKILLS_WAREHOUSE_NO_INSTALL_UV-}" >> "$FIXTURES/warehouse-uv"\n'
            if tool == "catalyst-agent":
                body += 'exit "${FAIL_CATALYST_INSTALL:-0}"\n'
            self._nightly_stub(fixtures / tool, body)

        return {
            "HOME": str(home),
            "PATH": f"{root / 'bin'}:/usr/bin:/bin",
            "CALL_LOG": str(root / "calls.log"),
            "FIXTURES": str(fixtures),
            "TMPDIR": str(downloads),
        }

    def _nightly_calls(self, log):
        return [line.split("\t", 1)[0] for line in log.read_text().splitlines()]

    def test_nightly_maintenance_verifies_backup_and_runs_system_update(self):
        script = ROOT / "bin/nightly-maintenance"
        subprocess.run(["bash", "-n", str(script)], check=True)
        with self._nightly_workspace() as temporary:
            base_env = self._nightly_maintenance_env(Path(temporary))
            log = Path(base_env["CALL_LOG"])

            # Off-VPN failure in acs-mirror check skips update/sync, still attempts git pull and powers off at 22:00.
            result = subprocess.run(
                [str(script)],
                env={**base_env, "FAIL_NPX": "1", "FAIL_UV": "1",
                     "FAIL_GIT": "1", "FAIL_MAINTENANCE": "1", "FAKE_HOUR": "22"},
                check=True, text=True, capture_output=True,
            )
            self.assertIn("backup verification failed", result.stderr)
            self.assertIn("system update failed", result.stderr)
            self.assertIn("agent skills update failed", result.stderr)
            self.assertIn("acs-mirror sync failed", result.stderr)
            self.assertIn("ginkgo-software-mirror sync failed", result.stderr)
            self.assertIn("acs-scheduler pull failed", result.stderr)
            self.assertEqual(
                [call for call in self._nightly_calls(log) if not call.startswith(("download ", "install "))],
                [
                    "daily-backup verify",
                    "system-update run --execute --confirm --nightly --allow-inactive-drivestrike",
                    "npx --yes skills update -g -y",
                    "uv run acs-mirror check",
                    "uv run ginkgo-mirror check",
                    "git pull origin master",
                    "systemctl poweroff -i",
                ],
            )

            # Daytime catch-up run (10:00) performs all sync steps and skips poweroff.
            log.unlink()
            subprocess.run(
                [str(script)],
                env={**base_env, "FAKE_HOUR": "10"},
                check=True, text=True, capture_output=True,
            )
            self.assertEqual(
                [call for call in self._nightly_calls(log) if not call.startswith(("download ", "install "))],
                [
                    "daily-backup verify",
                    "system-update run --execute --confirm --nightly --allow-inactive-drivestrike",
                    "npx --yes skills update -g -y",
                    "uv run acs-mirror check",
                    "uv run acs-mirror update",
                    "uv run acs-mirror sync",
                    "uv run ginkgo-mirror check",
                    "uv run ginkgo-mirror update",
                    "uv run ginkgo-mirror sync",
                    "git pull origin master",
                ],
            )

    def test_nightly_maintenance_syncs_managed_agent_tools(self):
        script = ROOT / "bin/nightly-maintenance"
        before_tools = [
            "daily-backup verify",
            "system-update run --execute --confirm --nightly --allow-inactive-drivestrike",
            "npx --yes skills update -g -y",
        ]
        after_tools = [f"uv run {mirror} {step}"
                       for mirror in ("acs-mirror", "ginkgo-mirror")
                       for step in ("check", "update", "sync")]
        after_tools += ["git pull origin master", "systemctl poweroff -i"]

        def install(tool, base_url):
            return [f"download {base_url}/distribution/install.sh", f"install {tool} 0"]

        catalyst = install("catalyst-agent", "https://catalyst-skills.prod.ginkgo.zone")
        factory = install("agent-factory", "https://aa-agent-factory.prod.ginkgo.zone")
        warehouse = install("ginkgo-skills-warehouse", "https://skills.prod.ginkgo.zone")
        doctor = ["agent-factory doctor"]
        warehouse_sync = ["ginkgo-skills-warehouse sync", "ginkgo-skills-warehouse upgrade-tools"]
        current = {"FACTORY_DOCTOR": '{"up_to_date":true,"served_version":"available"}'}
        older = {"FACTORY_DOCTOR": '{"up_to_date":false,"served_version":"available"}'}
        scenarios = (
            ("bootstrap", {}, (), catalyst + factory + warehouse, None),
            ("override installer URLs", {
                "AGENT_SKILLS_API": "https://catalyst.example",
                "AGENT_FACTORY_URL": "https://factory.example",
                "GINKGO_SKILLS_WAREHOUSE_URL": "https://warehouse.example",
            }, (".local/bin",),
             install("catalyst-agent", "https://catalyst.example")
             + install("agent-factory", "https://factory.example")
             + install("ginkgo-skills-warehouse", "https://warehouse.example"), None),
            ("factory current", {**current, "WAREHOUSE_SYNC_STATUS": "0"},
             (".local/bin", ".bun/bin"), catalyst + doctor + warehouse_sync, None),
            ("factory upgrade", {**older, "WAREHOUSE_SYNC_STATUS": "0"},
             (".bun/bin",), catalyst + doctor + factory + warehouse_sync, None),
            ("factory doctor failed", {**older, "FACTORY_DOCTOR_STATUS": "1", "WAREHOUSE_SYNC_STATUS": "0"},
             (), catalyst + doctor + warehouse_sync, "agent-factory"),
            ("factory doctor invalid JSON", {
                "FACTORY_DOCTOR": older["FACTORY_DOCTOR"] + "\ninvalid trailing output",
                "WAREHOUSE_SYNC_STATUS": "0",
            }, (), catalyst + doctor + warehouse_sync, "agent-factory"),
            ("factory has no served version", {"FACTORY_DOCTOR": '{"up_to_date":false,"served_version":null}'},
             (), catalyst + doctor + warehouse, "agent-factory"),
            ("warehouse sync failed", {"WAREHOUSE_SYNC_STATUS": "1"},
             (), catalyst + factory + warehouse_sync[:1], "ginkgo-skills-warehouse"),
            ("installer missing leading shebang", {"CATALYST_RESPONSE": "no-shebang"},
             (), catalyst[:1] + factory + warehouse, "catalyst-agent"),
            ("installer download failed", {"CATALYST_RESPONSE": "download-failure"},
             (), catalyst[:1] + factory + warehouse, "catalyst-agent"),
            ("installer execution failed", {"FAIL_CATALYST_INSTALL": "1"},
             (), catalyst + factory + warehouse, "catalyst-agent"),
        )
        for scenario, options, present, managed_calls, failed_tool in scenarios:
            with self.subTest(scenario=scenario), self._nightly_workspace() as temporary:
                root = Path(temporary)
                env = self._nightly_maintenance_env(root)
                env.update(options, GINKGO_SKILLS_WAREHOUSE_NO_INSTALL_UV="0")
                home = Path(env["HOME"])
                if "FACTORY_DOCTOR" in options:
                    self._nightly_stub(home / ".local/bin/agent-factory", '''
log_call "agent-factory $*"
printf '%s\\n' "$FACTORY_DOCTOR"
exit "${FACTORY_DOCTOR_STATUS:-0}"
''')
                if "WAREHOUSE_SYNC_STATUS" in options:
                    self._nightly_stub(home / ".local/bin/ginkgo-skills-warehouse", '''
log_call "ginkgo-skills-warehouse $*"
printf '%s\\n' "$GINKGO_SKILLS_WAREHOUSE_NO_INSTALL_UV" >> "$FIXTURES/warehouse-uv"
if [[ "$1" == sync ]]; then exit "$WAREHOUSE_SYNC_STATUS"; fi
''')
                base_path = ":".join([str(root / "bin"), *(str(home / p) for p in present), "/usr/bin", "/bin"])
                env["PATH"] = base_path
                managed_path = ":".join([base_path, *(str(home / p) for p in (".local/bin", ".bun/bin")
                                                     if p not in present)])

                result = subprocess.run([str(script), "run"], env=env, check=True,
                                        text=True, capture_output=True)
                expected_trace = [f"{call}\t{path}" for calls, path in (
                    (before_tools, base_path), (managed_calls, managed_path), (after_tools, base_path),
                ) for call in calls]
                self.assertEqual(Path(env["CALL_LOG"]).read_text().splitlines(), expected_trace)
                for tool in ("catalyst-agent", "agent-factory", "ginkgo-skills-warehouse"):
                    warning = f"{tool} sync failed"
                    if tool == failed_tool:
                        self.assertIn(warning, result.stderr)
                        self.assertNotIn(warning, result.stdout)
                    else:
                        self.assertNotIn(warning, result.stderr)

                fixtures = Path(env["FIXTURES"])
                warehouse_calls = sum(call.startswith(("ginkgo-skills-warehouse ",
                                                       "install ginkgo-skills-warehouse "))
                                      for call in managed_calls)
                self.assertEqual((fixtures / "warehouse-uv").read_text().splitlines(), ["1"] * warehouse_calls)
                files = (fixtures / "download-paths").read_text().splitlines()
                download_dir = Path(env["TMPDIR"])
                self.assertEqual(len(files), sum(call.startswith("download ") for call in managed_calls))
                for file in files:
                    self.assertTrue(Path(file).is_relative_to(download_dir), file)
                self.assertEqual(list(download_dir.iterdir()), [])

    def test_nightly_maintenance_can_disable_and_reenable_shutdown(self):
        script = ROOT / "bin/nightly-maintenance"
        with self._nightly_workspace() as temporary:
            base_env = self._nightly_maintenance_env(Path(temporary))
            log = Path(base_env["CALL_LOG"])

            initial_status = subprocess.run(
                [str(script), "status"],
                env=base_env,
                check=True, text=True, capture_output=True,
            )
            self.assertIn("enabled", initial_status.stdout.lower())

            subprocess.run(
                [str(script), "disable-shutdown"],
                env=base_env,
                check=True, text=True, capture_output=True,
            )
            disabled_status = subprocess.run(
                [str(script), "status"],
                env=base_env,
                check=True, text=True, capture_output=True,
            )
            self.assertIn("disabled", disabled_status.stdout.lower())

            # Nightly run at 22:00 skips poweroff while shutdown is disabled.
            subprocess.run(
                [str(script)],
                env=base_env,
                check=True, text=True, capture_output=True,
            )
            calls = self._nightly_calls(log)
            self.assertNotIn("systemctl poweroff -i", calls)
            self.assertIn("daily-backup verify", calls)
            self.assertIn("git pull origin master", calls)

            # Re-enabling shutdown restores poweroff during the nightly window.
            log.unlink()
            subprocess.run(
                [str(script), "enable-shutdown"],
                env=base_env,
                check=True, text=True, capture_output=True,
            )
            subprocess.run(
                [str(script)],
                env=base_env,
                check=True, text=True, capture_output=True,
            )
            self.assertIn("systemctl poweroff -i", self._nightly_calls(log))

            bad = subprocess.run(
                [str(script), "unknown-subcommand"],
                env=base_env,
                text=True, capture_output=True,
            )
            self.assertNotEqual(bad.returncode, 0)


if __name__ == "__main__":
    unittest.main()
