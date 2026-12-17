import json
import os
import time

from django.conf import settings
from django.db import connection

from .storage import atomic_json


def worker_heartbeat():
    atomic_json(
        settings.STORAGE_ROOT.parent / ".worker-heartbeat.json",
        {
            "at": time.time(),
            "pid": os.getpid(),
            "provider_mode": settings.PROVIDER_MODE,
        },
    )


def worker_ready():
    try:
        state = json.loads((settings.STORAGE_ROOT.parent / ".worker-heartbeat.json").read_text())
        return (
            time.time() - state["at"] < settings.JOB_LEASE_SECONDS * 2
            and state["provider_mode"] == settings.PROVIDER_MODE
        )
    except (OSError, ValueError, KeyError):
        return False


def maintenance():
    # One supervisor maintains retention/billing at a time, without holding a DB transaction.
    with connection.cursor() as cursor:
        cursor.execute("SELECT pg_try_advisory_lock(81923193)")
        acquired = cursor.fetchone()[0]
    if not acquired:
        return
    try:
        from .payments import process_pending_events
        from .retention import purge_deleted

        purge_deleted()
        process_pending_events()
    finally:
        with connection.cursor() as cursor:
            cursor.execute("SELECT pg_advisory_unlock(81923193)")
