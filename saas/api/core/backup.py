"""Offline backups of the database and immutable private volume, without shell commands."""

import json
import os
import shutil
import subprocess
from pathlib import Path

from django.conf import settings
from django.core.management.base import CommandError
from django.db import connection
from django.utils import timezone

from .models import Job
from .storage import atomic_json, sha256


def pg_environment():
    db = settings.DATABASES["default"]
    env = {k: v for k, v in os.environ.items() if not k.startswith("PG")}
    env.update(
        PGHOST=db["HOST"],
        PGPORT=str(db["PORT"]),
        PGDATABASE=db["NAME"],
        PGUSER=db["USER"] or os.environ.get("USER", ""),
        PGPASSWORD=db["PASSWORD"],
    )
    return env


def pg(args):
    result = subprocess.run(args, env=pg_environment(), capture_output=True, text=True, timeout=600)
    if result.returncode:
        raise CommandError(
            "PostgreSQL backup/restore failed; inspect database availability and client compatibility"
        )


def create_backup(destination):
    destination = Path(destination).resolve()
    if destination.exists():
        raise CommandError("Choose a new, empty backup destination")
    if settings.DATA_DIR == destination or settings.DATA_DIR in destination.parents:
        raise CommandError("Backups must be outside the live data directory")
    if Job.objects.filter(state__in=["running", "cancel_requested"]).exists():
        raise CommandError("Stop API/workers and recover or finish active leases before backup")
    destination.mkdir(parents=True, mode=0o700)
    volume = destination / "volume"
    volume.mkdir()
    pg(
        [
            "pg_dump",
            "--format=custom",
            "--no-owner",
            "--no-acl",
            "--file",
            str(destination / "database.dump"),
        ]
    )
    for name in ["private", "r-library", "r-releases", "development-secret"]:
        source = settings.DATA_DIR / name
        if source.is_dir():
            shutil.copytree(source, volume / name)
        elif source.is_file():
            shutil.copy2(source, volume / name)
    if settings.DELETION_JOURNAL.exists():
        shutil.copytree(settings.DELETION_JOURNAL, destination / "deletion-journal")
    manifest = {
        "schema": 1,
        "created_at": timezone.now().isoformat(),
        "data_path": str(settings.DATA_DIR),
        "storage_path": str(settings.STORAGE_ROOT),
        "database": settings.DATABASES["default"]["NAME"],
        "files": {},
    }
    for file in sorted(destination.rglob("*")):
        if file.is_file():
            manifest["files"][str(file.relative_to(destination))] = sha256(file)
    atomic_json(destination / "manifest.json", manifest)
    return manifest


def restore_backup(source, confirm_database, database_only=False):
    source = Path(source).resolve()
    manifest = json.loads((source / "manifest.json").read_text())
    if manifest.get("schema") != 1:
        raise CommandError("Unsupported backup schema")
    if confirm_database != settings.DATABASES["default"]["NAME"]:
        raise CommandError(
            "--confirm-database must exactly match the configured destination database"
        )
    if manifest["data_path"] != str(settings.DATA_DIR) or manifest["storage_path"] != str(
        settings.STORAGE_ROOT
    ):
        raise CommandError(
            "Restore at the original absolute data paths: RDS artifacts contain internal paths"
        )
    with connection.cursor() as cursor:
        cursor.execute("SELECT COUNT(*) FROM pg_tables WHERE schemaname='public'")
        if cursor.fetchone()[0]:
            raise CommandError(
                "Restore only into an EMPTY dedicated database; this command never drops tables"
            )
    for key, expected in manifest["files"].items():
        file = (source / key).resolve()
        if source not in file.parents or not file.is_file() or sha256(file) != expected:
            raise CommandError("Backup integrity validation failed")
        if database_only and key.startswith("volume/"):
            current = settings.DATA_DIR / key.removeprefix("volume/")
            if not current.is_file() or sha256(current) != expected:
                raise CommandError(
                    "Database-only restore requires all matching private volume artifacts"
                )
    if not database_only:
        for item in (source / "volume").iterdir():
            target = settings.DATA_DIR / item.name
            if target.is_dir() and any(target.iterdir()):
                raise CommandError("Restore private files into empty destination directories only")
            if target.is_file() and target.name != "development-secret":
                raise CommandError("Refusing to overwrite an existing file")
        for item in (source / "volume").iterdir():
            target = settings.DATA_DIR / item.name
            if item.is_dir():
                shutil.copytree(item, target, dirs_exist_ok=True)
            else:
                shutil.copy2(item, target)
    # Merge deletion intents. Never replace the current journal with an older copy.
    settings.DELETION_JOURNAL.mkdir(parents=True, exist_ok=True)
    for file in (source / "deletion-journal").glob("*.json"):
        target = settings.DELETION_JOURNAL / file.name
        if not target.exists():
            shutil.copy2(file, target)
    pg(
        [
            "pg_restore",
            "--no-owner",
            "--no-acl",
            "--exit-on-error",
            "--single-transaction",
            "--dbname",
            confirm_database,
            str(source / "database.dump"),
        ]
    )
    connection.close()
    from django.core.management import call_command

    call_command("migrate", interactive=False, verbosity=0)
    from .privacy import reapply_journal
    from .retention import purge_deleted

    reapply_journal()
    purge_deleted()
    return manifest
