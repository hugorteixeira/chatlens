from datetime import timedelta

import pytest
from django.utils import timezone
from test_pipeline import upload_import

from core.billing import reserve, settle
from core.jobs import LeaseLost, claim_job, execute_job, heartbeat, recover_expired, run_r
from core.models import (
    Job,
    JobAttempt,
    Ledger,
    ProviderUsage,
    Quote,
    RuntimeRelease,
    Snapshot,
    Wallet,
)
from core.storage import atomic_json, path_for


@pytest.mark.django_db(transaction=True)
def test_claim_capacity_fencing_and_expired_import(tenant):
    _, user, ws = tenant
    runtime = RuntimeRelease.objects.get(active=True)
    Job.objects.create(workspace=ws, user=user, runtime=runtime, kind="import")
    Job.objects.create(workspace=ws, user=user, runtime=runtime, kind="import")
    first = claim_job()
    assert first is not None
    assert claim_job() is None
    Job.objects.filter(pk=first.pk).update(lease_until=timezone.now() - timedelta(seconds=1))
    recover_expired()
    with pytest.raises(LeaseLost):
        heartbeat(first)
    recovered = claim_job()
    assert recovered.id == first.id
    assert recovered.fence != first.fence
    assert recovered.attempt == 2


def test_only_native_audio_gets_extra_virtual_address_space(settings, tmp_path, monkeypatch):
    import resource

    from core.genflow import r_environment

    settings.NATIVE_STT_ADDRESS_SPACE_GIB = 12
    settings.R_SCRIPT = tmp_path / "inspect.R"
    settings.R_SCRIPT.write_text(
        "spec <- jsonlite::read_json(commandArgs(trailingOnly = TRUE)[1])\n"
        'limit <- grep("^Max address space", readLines("/proc/self/limits"), value = TRUE)\n'
        "jsonlite::write_json(list(ok = TRUE, result = limit), spec$output, auto_unbox = TRUE)\n"
    )
    monkeypatch.setattr("core.jobs.r_environment", lambda directory, *_: r_environment(directory))
    hard = resource.getrlimit(resource.RLIMIT_AS)[1]
    for action, service, gib in [
        ("audio", "local-native", 12),
        ("audio", "local-openai", 4),
        ("audio", "gemini", 4),
        ("image", "local-native", 4),
        ("import", None, 4),
    ]:
        spec = {"action": action, "profile": {"service": service} if service else None}
        limits = run_r(spec, tmp_path / f"{action}-{service}")
        expected = gib * 1024**3
        if hard != resource.RLIM_INFINITY:
            expected = min(hard, expected)
        assert limits.split()[3:5] == [str(expected), str(expected)]


@pytest.mark.django_db(transaction=True)
@pytest.mark.parametrize("service", [None, "local-native", "local-openai", "gemini"])
@pytest.mark.parametrize("interrupted", [False, True])
def test_unconfirmed_audio_has_no_replay_and_only_external_risk_holds_credits(
    tenant, chat_zip, monkeypatch, service, interrupted
):
    _, user, ws = tenant
    snapshot, conversation_id = upload_import(tenant, chat_zip)
    audio = {"action": "audio", "ordinals": [5], "credits": 3}
    if service:
        audio["profile"] = {"id": "test", "service": service}
    payload = {
        "snapshot_id": str(snapshot.id),
        "conversation_id": conversation_id,
        "steps": [
            audio,
            {
                "action": "image",
                "ordinals": [4],
                "credits": 2,
                "profile": {"id": "test", "service": "openai"},
            },
        ],
    }
    job = Job.objects.create(
        workspace=ws,
        user=user,
        runtime=RuntimeRelease.objects.get(active=True),
        kind="processing",
        payload=payload,
    )
    quote = Quote.objects.create(
        workspace=ws,
        user=user,
        kind="processing",
        payload=payload,
        units=2,
        max_credits=5,
        expires_at=timezone.now() + timedelta(minutes=5),
        job=job,
    )
    reserve(quote, job)
    claimed = claim_job()
    if interrupted:
        attempt = JobAttempt.objects.get(job=claimed)
        atomic_json(path_for(attempt.storage_key) / "task-0000" / "started.json", {"paid": True})
        Job.objects.filter(pk=claimed.pk).update(lease_until=timezone.now() - timedelta(seconds=1))
        recover_expired()
        claimed = claim_job()
    calls = []

    def fail_audio(spec, *args):
        calls.append(spec["action"])
        raise RuntimeError("private engine detail")

    monkeypatch.setattr("core.planning.enabled_profile", lambda *a, **kw: None)
    monkeypatch.setattr("core.jobs.run_r", fail_audio)
    execute_job(claimed)
    job.refresh_from_db()
    assert calls == ([] if interrupted else ["audio"])
    assert "private engine detail" not in job.error["message"]
    assert job.progress["confirmed_credits"] == 0
    assert not ProviderUsage.objects.filter(job=job).exists()
    assert not Snapshot.objects.filter(job=job).exists()
    wallet = Wallet.objects.get(workspace=ws)
    if service == "local-native":
        assert job.state == "failed" and job.error["code"] == "native_transcription_failed"
        assert "transcrição" in job.error["message"]
        assert wallet.available == 1000 and wallet.reserved == 0
        assert Ledger.objects.get(job=job, kind="settlement").details["charged_credits"] == 0
    else:
        assert job.state == "needs_review" and job.error["code"] == "outcome_unknown"
        assert wallet.reserved == 5
        assert not Ledger.objects.filter(job=job, kind="settlement").exists()


@pytest.mark.django_db(transaction=True)
def test_settlement_is_idempotent_and_capped(tenant):
    _, user, ws = tenant
    job = Job.objects.create(workspace=ws, user=user, kind="analysis")
    quote = Quote.objects.create(
        workspace=ws,
        user=user,
        kind="analysis",
        units=1,
        max_credits=5,
        expires_at=timezone.now(),
        job=job,
    )
    reserve(quote, job)
    reserve(quote, job)
    with pytest.raises(ValueError):
        settle(job, 6)
    settle(job, 3)
    settle(job, 3)
    wallet = Wallet.objects.get(workspace=ws)
    assert wallet.available == 997 and wallet.reserved == 0
    assert Ledger.objects.count() == 2


@pytest.mark.django_db(transaction=True)
def test_deletion_hides_and_purges_private_artifacts(tenant, chat_zip):
    client, _, _ = tenant
    snapshot, conversation_id = upload_import(tenant, chat_zip)
    old_path = path_for(snapshot.storage_key)
    assert old_path.exists()
    assert client.delete(f"/api/v1/conversations/{conversation_id}").status_code == 204
    assert client.get("/api/v1/messages", {"snapshot_id": str(snapshot.id)}).status_code == 404
    from core.retention import purge_deleted

    purge_deleted()
    assert not old_path.exists()
    assert not Snapshot.objects.filter(id=snapshot.id).exists()


@pytest.mark.django_db(transaction=True)
def test_completed_checkpoints_resume_without_new_calls(tenant, chat_zip, monkeypatch):
    import uuid

    import core.jobs as engine
    from core.models import Analysis, ModelProfile, PromptVersion

    client, _, ws = tenant
    snapshot, _ = upload_import(tenant, chat_zip)
    quote = client.post(
        "/api/v1/analysis-quotes",
        {
            "snapshot_id": str(snapshot.id),
            "profile_id": str(ModelProfile.objects.get(kind="analysis").id),
            "prompt_version_id": str(PromptVersion.objects.filter(prompt__workspace=ws).first().id),
            "period": "day",
        },
        format="json",
    )
    run = client.post(
        "/api/v1/analysis-runs",
        {"quote_id": quote.data["id"]},
        format="json",
        HTTP_IDEMPOTENCY_KEY=str(uuid.uuid4()),
    )
    assert run.status_code == 202
    job = claim_job()
    real_settle = engine.settle

    def crash_before_commit(*args, **kwargs):
        raise SystemExit("simulated supervisor crash")

    monkeypatch.setattr(engine, "settle", crash_before_commit)
    with pytest.raises(SystemExit):
        execute_job(job)
    assert not Analysis.objects.filter(job=job).exists()
    Job.objects.filter(pk=job.id).update(lease_until=timezone.now() - timedelta(seconds=1))
    recover_expired()
    recovered = claim_job()
    monkeypatch.setattr(engine, "settle", real_settle)
    monkeypatch.setattr(
        engine, "run_r", lambda *a, **k: pytest.fail("Completed provider calls must not repeat")
    )
    execute_job(recovered)
    recovered.refresh_from_db()
    assert recovered.state == "succeeded", recovered.error
    assert Analysis.objects.filter(job=job).count() == 1
    assert Wallet.objects.get(workspace=ws).available == 997
    assert Ledger.objects.filter(kind="settlement", job=job).count() == 1


@pytest.mark.django_db(transaction=True)
def test_concurrent_reservations_never_overspend(tenant):
    from concurrent.futures import ThreadPoolExecutor

    from django.db import close_old_connections
    from rest_framework.exceptions import ValidationError

    _, user, ws = tenant
    Wallet.objects.filter(workspace=ws).update(available=5)

    def attempt(_):
        close_old_connections()
        try:
            job = Job.objects.create(workspace=ws, user=user, kind="analysis")
            quote = Quote.objects.create(
                workspace=ws,
                user=user,
                kind="analysis",
                units=1,
                max_credits=4,
                expires_at=timezone.now(),
                job=job,
            )
            reserve(quote, job)
            return True
        except ValidationError:
            return False
        finally:
            close_old_connections()

    with ThreadPoolExecutor(max_workers=2) as pool:
        results = list(pool.map(attempt, range(2)))
    assert sorted(results) == [False, True]
    wallet = Wallet.objects.get(workspace=ws)
    assert wallet.available == 1 and wallet.reserved == 4


@pytest.mark.django_db(transaction=True)
def test_distinct_workspaces_run_concurrently_with_global_limit(tenant):
    from core.models import Workspace

    _, user, first_ws = tenant
    runtime = RuntimeRelease.objects.get(active=True)
    for ws in [
        first_ws,
        Workspace.objects.create(name="second"),
        Workspace.objects.create(name="third"),
    ]:
        Job.objects.create(workspace=ws, user=user, runtime=runtime, kind="import")
    first, second = claim_job(), claim_job()
    assert first.workspace_id != second.workspace_id
    assert claim_job() is None


@pytest.mark.django_db(transaction=True)
def test_real_supervisor_crash_and_restart_recovers_import(tenant, chat_zip, settings, tmp_path):
    import os
    import subprocess
    import sys
    import time
    import uuid
    from pathlib import Path
    from urllib.parse import quote

    from django.core.files.uploadedfile import SimpleUploadedFile

    client, _, ws = tenant
    conversation = client.post("/api/v1/conversations", {"title": "Restart fixture"}, format="json")
    uploaded = client.post(
        "/api/v1/uploads", {"file": SimpleUploadedFile("restart.zip", chat_zip)}, format="multipart"
    )
    client.post(f"/api/v1/uploads/{uploaded.data['id']}/complete", {}, format="json")
    accepted = client.post(
        "/api/v1/imports",
        {"upload_id": uploaded.data["id"], "conversation_id": conversation.data["id"]},
        format="json",
        HTTP_IDEMPOTENCY_KEY=str(uuid.uuid4()),
    )
    assert accepted.status_code == 202
    job = Job.objects.get(pk=accepted.data["job_id"])
    db = settings.DATABASES["default"]
    credentials = quote(db["USER"], safe="")
    if db["PASSWORD"]:
        credentials += ":" + quote(db["PASSWORD"], safe="")
    if credentials:
        credentials += "@"
    env = {
        **os.environ,
        "CHATLENS_DATABASE_URL": f"postgresql://{credentials}{db['HOST']}:{db['PORT']}/{db['NAME']}",
        "CHATLENS_ENV": "development",
        "PROVIDER_MODE": "fixture",
        "CHATLENS_DATA_DIR": str(settings.STORAGE_ROOT.parent),
        "CHATLENS_DELETION_JOURNAL": str(settings.DELETION_JOURNAL),
        "CHATLENS_R_LIBRARY": settings.R_LIBRARY,
        "DJANGO_SECRET_KEY": settings.SECRET_KEY,
    }
    command = [sys.executable, str(settings.BASE_DIR / "manage.py"), "worker", "--once"]
    with (tmp_path / "supervisor.log").open("wb") as log:
        process = subprocess.Popen(command, env=env, stdout=log, stderr=subprocess.STDOUT)
        try:
            deadline = time.monotonic() + 15
            child_pids = []
            while time.monotonic() < deadline:
                attempt = JobAttempt.objects.filter(job=job).first()
                if attempt and (path_for(attempt.storage_key) / "import" / "runtime.log").exists():
                    children = Path(f"/proc/{process.pid}/task/{process.pid}/children")
                    child_pids = children.read_text().split() if children.exists() else []
                    if child_pids:
                        break
                time.sleep(0.02)
            assert child_pids, "The isolated R subprocess should have started"
            process.kill()
            process.wait(timeout=5)
        finally:
            if process.poll() is None:
                process.kill()
                process.wait(timeout=5)
    for pid in child_pids:
        deadline = time.monotonic() + 5
        status = Path(f"/proc/{pid}/stat")
        while (
            status.exists() and status.read_text().split()[2] != "Z" and time.monotonic() < deadline
        ):
            time.sleep(0.05)
        assert not status.exists() or status.read_text().split()[2] == "Z", (
            "R must die with its supervisor"
        )
    Job.objects.filter(pk=job.pk).update(lease_until=timezone.now() - timedelta(seconds=1))
    result = subprocess.run(command, env=env, capture_output=True, timeout=45)
    assert result.returncode == 0, result.stderr.decode()
    job.refresh_from_db()
    assert job.state == "succeeded", job.error
    assert job.attempt == 2
    assert Snapshot.objects.filter(job=job).count() == 1
