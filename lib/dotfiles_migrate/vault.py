"""Prepare the private Vault and reconcile KeePassXC and Syncthing settings."""

import argparse
import configparser
from contextlib import closing, ExitStack
from http.client import HTTPConnection, HTTPException
from ipaddress import ip_address
import json
import os
from pathlib import Path
import re
import secrets
import stat
import sys
from xml.etree import ElementTree


FOLDER_ID = "keepass-vault"
FOLDERS_ENDPOINT = "/rest/config/folders"
FOLDER_ENDPOINT = f"{FOLDERS_ENDPOINT}/{FOLDER_ID}"

MANAGED_SETTINGS = {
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


def open_directory(stack, name, parent=None):
    descriptor = os.open(name, os.O_RDONLY | os.O_DIRECTORY | os.O_NOFOLLOW, dir_fd=parent)
    stack.callback(os.close, descriptor)
    return descriptor


def directory_prefix(stack, path):
    if ".." in path.parts:
        raise ValueError("Paths must not contain parent traversal")
    descriptor = open_directory(stack, "/")
    parts = path.absolute().parts[1:]
    for index, part in enumerate(parts):
        try:
            descriptor = open_directory(stack, part, descriptor)
        except FileNotFoundError:
            return descriptor, parts[index:]
    return descriptor, ()


def create_directories(stack, descriptor, missing):
    for part in missing:
        try:
            os.mkdir(part, mode=0o700, dir_fd=descriptor)
        except FileExistsError:
            pass
        descriptor = open_directory(stack, part, descriptor)
    return descriptor


def read_existing_ini(settings, directory, name):
    try:
        info = os.stat(name, dir_fd=directory, follow_symlinks=False)
    except FileNotFoundError:
        return
    if not stat.S_ISREG(info.st_mode):
        raise ValueError("KeePassXC INI must be a regular file, not a symlink")
    descriptor = os.open(name, os.O_RDONLY | os.O_NOFOLLOW | os.O_NONBLOCK, dir_fd=directory)
    with os.fdopen(descriptor, encoding="utf-8") as stream:
        if not stat.S_ISREG(os.fstat(stream.fileno()).st_mode):
            raise ValueError("KeePassXC INI must be a regular file")
        settings.read_file(stream)


def write_settings(directory, name, settings):
    temporary = f".{name}-{secrets.token_hex(16)}"
    descriptor = os.open(temporary, os.O_WRONLY | os.O_CREAT | os.O_EXCL | os.O_NOFOLLOW,
                         0o600, dir_fd=directory)
    try:
        with os.fdopen(descriptor, "w", encoding="utf-8") as stream:
            settings.write(stream, space_around_delimiters=False)
            stream.flush()
            os.fsync(stream.fileno())
        os.replace(temporary, name, src_dir_fd=directory, dst_dir_fd=directory)
        os.fsync(directory)
    finally:
        try:
            os.unlink(temporary, dir_fd=directory)
        except FileNotFoundError:
            pass


def prepare(vault, ini):
    vault, ini = vault.expanduser(), ini.expanduser()
    with ExitStack() as stack:
        # Check both destinations before creating directories or changing permissions.
        vault_parent, vault_missing = directory_prefix(stack, vault)
        ini_parent, ini_missing = directory_prefix(stack, ini.parent)
        if ini.name in ("", ".."):
            raise ValueError("An INI filename is required without parent traversal")
        settings = configparser.ConfigParser(interpolation=None, delimiters=("=",))
        settings.optionxform = str
        if not ini_missing:
            read_existing_ini(settings, ini_parent, ini.name)
        for section, options in MANAGED_SETTINGS.items():
            if not settings.has_section(section):
                settings.add_section(section)
            settings[section].update(options)
        directory = create_directories(stack, vault_parent, vault_missing)
        os.fchmod(directory, 0o700)
        ini_directory = create_directories(stack, ini_parent, ini_missing)
        write_settings(ini_directory, ini.name, settings)


class SyncthingError(Exception):
    pass


def syncthing_endpoint(address):
    match = re.fullmatch(r"(?:([0-9.]+)|\[([0-9a-fA-F:]+)\]):([0-9]{1,5})", address)
    if match:
        ipv4, ipv6, port = match.groups()
        try:
            ip = ip_address(ipv4 or ipv6)
        except ValueError:
            pass
        else:
            if ip.is_loopback and 0 < int(port) <= 65535:
                return str(ip), int(port)
    raise SyncthingError("--gui-address must be a numeric loopback address with a port")


def xdg_home(variable, fallback):
    path = Path(os.environ.get(variable, ""))
    return path if path.is_absolute() else Path.home() / fallback


def syncthing_config_path():
    state = xdg_home("XDG_STATE_HOME", ".local/state") / "syncthing/config.xml"
    legacy = xdg_home("XDG_CONFIG_HOME", ".config") / "syncthing/config.xml"
    # Match syncthing-init's legacy path fallback, without bypassing a dangling symlink.
    return legacy if not os.path.lexists(state) and legacy.exists() else state


def read_syncthing_key(config):
    try:
        path = config.expanduser()
        with ExitStack() as stack:
            parent, missing = directory_prefix(stack, path.parent)
            if missing or path.name in ("", ".."):
                raise ValueError
            descriptor = os.open(path.name, os.O_RDONLY | os.O_NOFOLLOW | os.O_NONBLOCK,
                                 dir_fd=parent)
            with os.fdopen(descriptor, "rb") as stream:
                if not stat.S_ISREG(os.fstat(stream.fileno()).st_mode):
                    raise ValueError
                key = ElementTree.parse(stream).findtext("gui/apikey", default="").strip()
        if not key or any(not 33 <= ord(char) <= 126 for char in key):
            raise ValueError
        return key
    except (OSError, ValueError, RuntimeError, LookupError, ElementTree.ParseError):
        raise SyncthingError("cannot read an API key from a regular, symlink-free config.xml") from None


def syncthing_request(connection, api_key, method, endpoint, fields=None):
    headers = {"X-API-Key": api_key}
    body = None
    if fields is not None:
        headers["Content-Type"] = "application/json"
        body = json.dumps(fields).encode()
    try:
        connection.request(method, endpoint, body=body, headers=headers)
        with connection.getresponse() as response:
            data = response.read()
            if method == "GET" and endpoint == FOLDER_ENDPOINT and response.status == 404:
                return None
            if not 200 <= response.status < 300:
                raise SyncthingError(f"Syncthing {method} {endpoint} returned HTTP {response.status}")
        if method == "GET":
            result = json.loads(data)
            if isinstance(result, dict):
                return result
            raise ValueError
    except (HTTPException, OSError, ValueError, RecursionError):
        raise SyncthingError(f"could not complete Syncthing {method} {endpoint}") from None


def syncthing_folder_fields(vault, existing):
    versioning = existing.get("versioning") or {}
    if not isinstance(versioning, dict):
        raise SyncthingError("unexpected Syncthing versioning configuration")
    params = versioning.get("params") or {}
    if not isinstance(params, dict):
        raise SyncthingError("unexpected Syncthing versioning parameters")
    return {
        "path": str(vault),
        "type": "sendreceive",
        "versioning": {**versioning, "type": "simple", "params": {**params, "keep": "10"}},
    }


def reconcile_syncthing_folder(vault, address, config):
    host, port = syncthing_endpoint(address)
    api_key = read_syncthing_key(config or syncthing_config_path())
    try:
        vault = vault.expanduser().absolute()
        with ExitStack() as stack:
            _, missing = directory_prefix(stack, vault)
            if missing:
                raise ValueError
    except (OSError, ValueError, RuntimeError):
        raise SyncthingError("the Vault must be prepared in a symlink-free directory") from None

    # Talk directly to the loopback socket; never use a proxy or follow a redirect.
    with closing(HTTPConnection(host, port, timeout=5)) as connection:
        def request(method, endpoint, fields=None):
            return syncthing_request(connection, api_key, method, endpoint, fields)

        existing = request("GET", FOLDER_ENDPOINT)
        if existing is None:
            fields = syncthing_folder_fields(vault, {})
            request("POST", FOLDERS_ENDPOINT, {"id": FOLDER_ID, "label": "KeePass Vault", **fields})
        else:
            if existing.get("id") != FOLDER_ID:
                raise SyncthingError("unexpected Syncthing folder configuration")
            fields = syncthing_folder_fields(vault, existing)
            changed = {key: value for key, value in fields.items() if existing.get(key) != value}
            if changed:
                # Patch only managed fields so a phone paired since the GET stays paired.
                request("PATCH", FOLDER_ENDPOINT, changed)

        restart = request("GET", "/rest/config/restart-required").get("requiresRestart")
        if not isinstance(restart, bool):
            raise SyncthingError("unexpected Syncthing restart status")
        if restart:
            request("POST", "/rest/system/restart")


def main(argv=None):
    parser = argparse.ArgumentParser(description=__doc__)
    subparsers = parser.add_subparsers(dest="command", required=True)
    vault_home = Path.home() / ".keepass"
    setup = subparsers.add_parser("prepare")
    setup.add_argument("--vault-dir", type=Path, default=vault_home)
    setup.add_argument("--ini", type=Path,
                       default=xdg_home("XDG_CONFIG_HOME", ".config") / "keepassxc/keepassxc.ini")
    sync = subparsers.add_parser("syncthing-folder")
    sync.add_argument("--vault-dir", type=Path, default=vault_home)
    sync.add_argument("--gui-address", default="127.0.0.1:8384")
    sync.add_argument("--config-xml", type=Path)
    args = parser.parse_args(argv)
    if args.command == "syncthing-folder":
        try:
            reconcile_syncthing_folder(args.vault_dir, args.gui_address, args.config_xml)
        except SyncthingError as error:
            print(f"vault-service: {error}", file=sys.stderr)
            return 1
        return 0

    previous_umask = os.umask(0o077)
    try:
        prepare(args.vault_dir, args.ini)
    except (configparser.Error, UnicodeError):
        print("vault-service: cannot reconcile the KeePassXC INI", file=sys.stderr)
        return 1
    except (OSError, ValueError, RuntimeError) as error:
        print(f"vault-service: {error}", file=sys.stderr)
        return 1
    finally:
        os.umask(previous_umask)
    return 0
