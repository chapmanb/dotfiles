"""Initialize a private, metadata-only linkding store without rotating credentials."""

import argparse
import json
import os
import re
import secrets
import shlex
import stat
import subprocess
import sys
import tempfile
from pathlib import Path

RUNTIME_DIRECTORIES = ("favicons", "previews", "assets", "backup")
CREDENTIAL_KEYS = {"LINKDING_URL", "LINKDING_USERNAME", "LINKDING_PASSWORD", "LINKDING_API_TOKEN"}

# Django's shell reads this from stdin; credentials never become process arguments.
PROVISION = """
import json
import os
from django.contrib.auth import get_user_model
from django.db import transaction
from bookmarks.models import ApiToken, UserProfile

credentials = json.loads(os.environ['BOOKMARK_CREDENTIALS'])
with transaction.atomic():
    user, created = get_user_model().objects.get_or_create(
        username=credentials['LINKDING_USERNAME'],
        defaults={'is_superuser': True, 'is_staff': True},
    )
    if (not created and os.environ['BOOKMARK_UNPUBLISHED_CREDENTIALS'] == '1'
            and not user.check_password(credentials['LINKDING_PASSWORD'])):
        raise ValueError('Restore credentials.env for the existing user before bootstrapping')
    if created:
        user.set_password(credentials['LINKDING_PASSWORD'])
        user.save()
    profile, profile_created = UserProfile.objects.get_or_create(user=user)
    if created or profile_created:
        profile.enable_automatic_html_snapshots = False
        profile.enable_favicons = False
        profile.enable_preview_images = False
        profile.web_archive_integration = 'disabled'
        profile.save()
    ApiToken.objects.get_or_create(
        user=user, key=credentials['LINKDING_API_TOKEN'],
        defaults={'name': 'Default Token'},
    )
"""


class LinkdingRunner:
    def run(self, args, *, env, input=None):
        return subprocess.run(args, env=env, input=input, check=True,
                              text=True, capture_output=True)


def check_directory(path):
    for component in (*reversed(path.parents), path):
        try:
            mode = component.lstat().st_mode
        except FileNotFoundError:
            continue
        if not stat.S_ISDIR(mode):
            raise ValueError(f"Not a symlink-free directory: {component}")


def check_file(path):
    try:
        mode = path.lstat().st_mode
    except FileNotFoundError:
        return
    if not stat.S_ISREG(mode):
        raise ValueError(f"Not a regular file: {path}")


def atomic_private_write(path, content):
    descriptor, temporary = tempfile.mkstemp(prefix=f".{path.name}-", dir=path.parent)
    try:
        with os.fdopen(descriptor, "w") as stream:
            stream.write(content)
            stream.flush()
            os.fsync(stream.fileno())
        os.replace(temporary, path)
        directory = os.open(path.parent, os.O_RDONLY | os.O_DIRECTORY | os.O_NOFOLLOW)
        try:
            os.fsync(directory)
        finally:
            os.close(directory)
    finally:
        if os.path.exists(temporary):
            os.unlink(temporary)


def read_credentials(path):
    descriptor = os.open(path, os.O_RDONLY | os.O_NOFOLLOW)
    with os.fdopen(descriptor) as stream:
        entries = shlex.split(stream.read(), comments=True)
    credentials = {}
    for entry in entries:
        key, separator, value = entry.partition("=")
        if not separator or key in credentials or not value or "\n" in value:
            raise ValueError("Invalid bookmark credentials")
        credentials[key] = value
    if set(credentials) != CREDENTIAL_KEYS:
        raise ValueError("Incomplete bookmark credentials")
    if not re.fullmatch(r"[0-9a-f]{40}", credentials["LINKDING_API_TOKEN"]):
        raise ValueError("Invalid bookmark API token")
    return credentials


def bootstrap(store, linkding, runner):
    store = store.expanduser().absolute()
    if ".." in store.parts:
        raise ValueError("Store path must not contain parent traversal")
    directories = [store, *(store / name for name in RUNTIME_DIRECTORIES)]
    # Validate every destination before chmod, mkdir, or any database command.
    for directory in directories:
        check_directory(directory)
    files = [store / name for name in (
        "secretkey.txt", "credentials.env", "credentials.env.pending",
        "db.sqlite3", "db.sqlite3-wal", "db.sqlite3-shm",
        "tasks.sqlite3", "tasks.sqlite3-wal", "tasks.sqlite3-shm",
    )]
    for path in files:
        check_file(path)
    credential_path = store / "credentials.env"
    pending = store / "credentials.env.pending"
    source = credential_path if credential_path.exists() else pending
    credentials = read_credentials(source) if source.exists() else {
        "LINKDING_URL": "http://127.0.0.1:9990",
        "LINKDING_USERNAME": "bchapman",
        "LINKDING_PASSWORD": secrets.token_urlsafe(36),
        "LINKDING_API_TOKEN": secrets.token_hex(20),
    }
    for directory in directories:
        directory.mkdir(mode=0o700, parents=True, exist_ok=True)
        descriptor = os.open(directory, os.O_RDONLY | os.O_DIRECTORY | os.O_NOFOLLOW)
        try:
            os.fchmod(descriptor, 0o700)
        finally:
            os.close(descriptor)
    key = store / "secretkey.txt"
    if not key.exists():
        atomic_private_write(key, secrets.token_urlsafe(64) + "\n")
    for path in (key, credential_path, pending):
        if path.exists():
            descriptor = os.open(path, os.O_RDONLY | os.O_NOFOLLOW)
            try:
                os.fchmod(descriptor, 0o600)
            finally:
                os.close(descriptor)
    env = os.environ | {
        "DJANGO_SETTINGS_MODULE": "bookmarks.settings.prod",
        "_NIXOS_LINKDING_DATA_DIR": str(store),
        "LD_DISABLE_BACKGROUND_TASKS": "True",
        "LD_DISABLE_URL_VALIDATION": "True",
        "PYTHONDONTWRITEBYTECODE": "1",
    }
    for command in (["migrate", "--noinput"], ["enable_wal"], ["migrate_tasks"]):
        runner.run([linkding, *command], env=env)
    unpublished = not credential_path.exists()
    if unpublished:
        # Retain recovery credentials if initialization stops after the database commits.
        atomic_private_write(pending, "".join(
            f"{key}={shlex.quote(credentials[key])}\n" for key in sorted(credentials)
        ))
    runner.run([linkding, "shell"], input=PROVISION, env=env | {
        "BOOKMARK_CREDENTIALS": json.dumps(credentials),
        "BOOKMARK_UNPUBLISHED_CREDENTIALS": "1" if unpublished else "0",
    })
    if unpublished:
        os.replace(pending, credential_path)


def main(argv=None, runner=None):
    parser = argparse.ArgumentParser(description=__doc__)
    subparsers = parser.add_subparsers(dest="command", required=True)
    setup = subparsers.add_parser("bootstrap")
    setup.add_argument("--store", type=Path, default=Path.home() / ".local/share/linkding")
    setup.add_argument("--linkding", default="linkding")
    args = parser.parse_args(argv)
    previous_umask = os.umask(0o077)
    try:
        bootstrap(args.store, args.linkding, runner or LinkdingRunner())
    except subprocess.CalledProcessError:
        # Third-party diagnostics may include credentials; keep them out of journals.
        print("bookmark-service: linkding initialization failed", file=sys.stderr)
        return 1
    except (OSError, ValueError) as error:
        print(f"bookmark-service: {error}", file=sys.stderr)
        return 1
    finally:
        os.umask(previous_umask)
    return 0
