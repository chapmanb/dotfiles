"""Exercise uv and uvx through the built Home Manager profile."""

import os
from pathlib import Path
import shutil
import subprocess
import tempfile
import unittest


ROOT = Path(__file__).resolve().parents[1]
HOME_PROFILE = Path.home() / ".nix-profile"
PYTHON_FIND = ("uv", "python", "find", "--system", "--no-python-downloads")


class TestUvPythonPreference(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        scratch = ROOT / "tmp"
        scratch.mkdir(exist_ok=True)
        cls.work = Path(cls.enterClassContext(
            tempfile.TemporaryDirectory(prefix="uv-python-", dir=scratch)
        ))
        build = subprocess.run(
            ["nix", "build", "--no-link", "--print-out-paths", "--no-write-lock-file",
             '.#homeConfigurations."bchapman@bchapman-ubnt".config.home.path'],
            cwd=ROOT, env={**os.environ, "XDG_CACHE_HOME": str(cls.work / "nix-cache")},
            capture_output=True, text=True, timeout=90,
        )
        if build.returncode:
            raise RuntimeError(build.stderr.strip())
        cls.profile = Path(build.stdout.strip())

        cls.user_config = cls.work / "config"
        config_file = cls.user_config / "uv/uv.toml"
        config_file.parent.mkdir(parents=True)
        config_file.symlink_to(ROOT / "config/uv/uv.toml")

        # Use existing uv-managed runtimes without touching the live install directory.
        data_home = Path(os.environ.get("XDG_DATA_HOME") or Path.home() / ".local/share")
        installed = data_home / "uv/python"
        cls.managed = cls.work / "managed-python"
        cls.managed.mkdir()
        for runtime in installed.glob("cpython-*"):
            if runtime.is_dir() and not runtime.is_symlink():
                shutil.copytree(runtime, cls.managed / runtime.name, symlinks=True)
        if not any(cls.managed.iterdir()):
            raise RuntimeError("Install a uv-managed CPython before running this test.")

    def run_cli(self, *args, config_home=None):
        result = subprocess.run(
            ["bash", "--noprofile", "--norc", "-ec",
             'unset __HM_SESS_VARS_SOURCED UV_PYTHON_PREFERENCE UV_CONFIG_FILE VIRTUAL_ENV\n'
             '. "$1"\n'
             'shift\n'
             'exec "$@"',
             "bash", str(self.profile / "etc/profile.d/hm-session-vars.sh"), *args],
            cwd=self.work,
            env={
                "HOME": str(self.work),
                "PATH": f"{self.profile}/bin:/usr/bin:/bin",
                "XDG_CONFIG_HOME": str(config_home or self.user_config),
                "UV_CACHE_DIR": str(self.work / "cache"),
                "UV_TOOL_DIR": str(self.work / "tools"),
                "UV_PYTHON_INSTALL_DIR": str(self.managed),
                "UV_OFFLINE": "1",
            },
            capture_output=True, text=True, timeout=5,
        )
        self.assertEqual(result.returncode, 0, f"{args}:\n{result.stderr}")
        return result.stdout.strip()

    def assert_managed_python(self, path):
        python = Path(path)
        self.assertFalse(python.is_relative_to(HOME_PROFILE), path)
        self.assertTrue(python.is_relative_to(self.managed), path)

    def test_user_config_prefers_nix_python_314(self):
        self.assertEqual(Path(self.run_cli(*PYTHON_FIND)),
                         HOME_PROFILE / "libexec/uv-python/python")
        self.assertRegex(self.run_cli(*PYTHON_FIND, "--show-version"), r"^3\.14\.")

    def test_managed_python_flag_overrides_user_config(self):
        self.assert_managed_python(self.run_cli(*PYTHON_FIND, "--managed-python"))

    def test_tool_entrypoints_accept_managed_python_flag(self):
        for entrypoint in (("uv", "tool", "run"), ("uvx",)):
            with self.subTest(entrypoint=entrypoint):
                output = self.run_cli(*entrypoint, "--managed-python", "--no-python-downloads",
                                      "python", "-c", "print('ok')")
                self.assertEqual(output, "ok")

    def test_empty_user_config_uses_default_managed_preference(self):
        empty_config = self.work / "empty-config"
        config_file = empty_config / "uv/uv.toml"
        config_file.parent.mkdir(parents=True)
        config_file.touch()
        self.assert_managed_python(self.run_cli(*PYTHON_FIND, config_home=empty_config))
