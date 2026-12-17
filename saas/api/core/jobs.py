import ctypes
import hashlib
import json
import os
import re
import resource
import signal
import subprocess
import time
import uuid
from datetime import timedelta
from functools import partial
from pathlib import Path

from django.conf import settings
from django.db import connection, transaction
from django.db.models import Q
from django.utils import timezone
from django.utils.dateparse import parse_datetime

from .billing import settle
from .genflow import r_environment
from .models import (
    TERMINAL_STATES,
    Analysis,
    Attachment,
    Conversation,
    Import,
    Job,
    JobAttempt,
    Message,
    ProviderUsage,
    RuntimeRelease,
    Snapshot,
    Workspace,
)
from .storage import atomic_json, path_for, relative, sha256, stage_archive


def fingerprint(value):
    return hashlib.sha256(json.dumps(value, sort_keys=True).encode()).hexdigest()


class LeaseLost(Exception):
    pass


class Cancelled(Exception):
    pass


class OutcomeUnknown(Exception):
    pass


def job_data(job):
    return {
        "id": str(job.id),
        "kind": job.kind,
        "state": job.state,
        "progress": job.progress,
        "result": job.result,
        "error": job.error,
        "attempt": job.attempt,
        "created_at": job.created_at.isoformat(),
        "finished_at": job.finished_at.isoformat() if job.finished_at else None,
        "runtime_id": str(job.runtime_id) if job.runtime_id else None,
    }


def enqueue(workspace, user, kind, payload):
    from rest_framework.exceptions import ValidationError

    if Job.objects.filter(workspace=workspace).exclude(state__in=TERMINAL_STATES).count() >= 50:
        raise ValidationError(
            "Este workspace já tem 50 trabalhos pendentes. Aguarde a conclusão de alguns deles."
        )
    runtime = RuntimeRelease.objects.filter(active=True, status="ready").first()
    if not runtime:
        from .security import Unavailable

        raise Unavailable("O motor R ainda não foi instalado e validado.")
    return Job.objects.create(
        workspace=workspace, user=user, kind=kind, payload=payload, runtime=runtime
    )


def recover_expired():
    now = timezone.now()
    with transaction.atomic():
        expired = list(
            Job.objects.select_for_update(skip_locked=True).filter(
                state__in=["running", "cancel_requested"], lease_until__lt=now
            )
        )
        for job in expired:
            # Fence before looking at old files. Recovery reads committed checkpoint files only.
            was_cancelled = job.state == "cancel_requested"
            job.fence = uuid.uuid4()
            job.lease_until = None
            job.state = "cancelled" if was_cancelled else "retry_wait"
            job.available_at = now
            job.error = {
                "code": "lease_expired",
                "message": "A execução foi interrompida; os checkpoints serão verificados.",
            }
            if was_cancelled:
                job.state = "needs_review" if job.kind != "import" else "cancelled"
                job.finished_at = now
                if job.state == "cancelled":
                    settle(job, 0)
            job.save()


def claim_job():
    with transaction.atomic():
        # One short advisory transaction lock protects global and per-workspace capacity.
        with connection.cursor() as cursor:
            cursor.execute("SELECT pg_advisory_xact_lock(81923191)")
        running = Job.objects.filter(state__in=["running", "cancel_requested"])
        if running.count() >= settings.MAX_CONCURRENT_JOBS:
            return None
        busy = list(running.values_list("workspace_id", flat=True))
        job = (
            Job.objects.select_for_update(skip_locked=True)
            .filter(state__in=["queued", "retry_wait"], workspace__deleted_at=None)
            .filter(Q(available_at=None) | Q(available_at__lte=timezone.now()))
            .exclude(workspace_id__in=busy)
            .order_by("created_at")
            .first()
        )
        if not job:
            return None
        job.attempt += 1
        job.fence = uuid.uuid4()
        job.state = "running"
        job.lease_until = timezone.now() + timedelta(seconds=settings.JOB_LEASE_SECONDS)
        job.error = {}
        job.save()
        key = f"{job.workspace_id}/jobs/{job.id}/attempts/{job.fence}"
        JobAttempt.objects.create(job=job, number=job.attempt, fence=job.fence, storage_key=key)
        return job


def heartbeat(job, progress=None):
    from .operations import worker_heartbeat

    worker_heartbeat()
    current = (
        Job.objects.filter(pk=job.pk, fence=job.fence, workspace__deleted_at=None)
        .values_list("state", flat=True)
        .first()
    )
    if current == "cancel_requested":
        raise Cancelled
    if current != "running":
        raise LeaseLost
    values = {"lease_until": timezone.now() + timedelta(seconds=settings.JOB_LEASE_SECONDS)}
    if progress is not None:
        values["progress"] = progress
    if not Job.objects.filter(pk=job.pk, fence=job.fence, state="running").update(**values):
        raise LeaseLost


def is_native_transcription(step):
    return (
        step.get("action") == "audio"
        and (step.get("profile") or {}).get("service") == "local-native"
    )


def run_r(spec, directory, job=None):
    directory.mkdir(parents=True, exist_ok=True, mode=0o700)
    output = directory / "output.json"
    spec.update(work_dir=str(directory), output=str(output), provider_mode=settings.PROVIDER_MODE)
    spec_file = directory / "spec.json"
    atomic_json(spec_file, spec)
    # The native decoder maps the GGUF and Vulkan buffers into its address space.
    limit_gib = settings.NATIVE_STT_ADDRESS_SPACE_GIB if is_native_transcription(spec) else 4
    with (directory / "runtime.log").open("wb") as log:
        process = subprocess.Popen(
            ["Rscript", "--vanilla", str(settings.R_SCRIPT), str(spec_file)],
            cwd=directory,
            stdout=log,
            stderr=subprocess.STDOUT,
            env=r_environment(directory, spec.get("profile"), spec.get("library")),
            start_new_session=True,
            preexec_fn=partial(runtime_limits, limit_gib),
        )
        start, last_beat = time.monotonic(), 0
        try:
            while process.poll() is None:
                now = time.monotonic()
                if now - start > settings.JOB_TIMEOUT_SECONDS:
                    raise TimeoutError("Runtime task timed out")
                if job and now - last_beat >= 5:
                    heartbeat(job)
                    last_beat = now
                time.sleep(0.2)
        except BaseException:
            os.killpg(process.pid, signal.SIGTERM)
            try:
                process.wait(timeout=5)
            except subprocess.TimeoutExpired:
                os.killpg(process.pid, signal.SIGKILL)
                process.wait()
            raise
    if not output.exists():
        raise RuntimeError("O motor R terminou sem produzir um resultado válido.")
    result = json.loads(output.read_text())
    if not result.get("ok"):
        # The detail remains in private artifacts; API gets a safe operational message.
        raise RuntimeError(
            "O motor não concluiu esta etapa. Consulte o diagnóstico restrito da execução."
        )
    if process.returncode != 0:
        raise RuntimeError("O motor retornou um código de falha.")
    return result["result"]


def runtime_limits(limit_gib):
    # Linux worker limits apply only to the new R process and its children.
    parent = os.getppid()
    if ctypes.CDLL(None, use_errno=True).prctl(1, signal.SIGKILL) != 0:
        raise OSError("Cannot install parent-death signal")
    if os.getppid() != parent or parent == 1:
        os.kill(os.getpid(), signal.SIGKILL)
    limit = limit_gib * 1024**3
    _, hard = resource.getrlimit(resource.RLIMIT_AS)
    if hard != resource.RLIM_INFINITY:
        limit = min(limit, hard)
    resource.setrlimit(resource.RLIMIT_AS, (limit, limit))
    resource.setrlimit(
        resource.RLIMIT_CPU, (settings.JOB_TIMEOUT_SECONDS, settings.JOB_TIMEOUT_SECONDS + 5)
    )
    resource.setrlimit(resource.RLIMIT_FSIZE, (2 * 1024**3, 2 * 1024**3))
    resource.setrlimit(resource.RLIMIT_NOFILE, (512, 512))


def media_duration(path):
    try:
        result = subprocess.run(
            [
                "ffprobe",
                "-v",
                "error",
                "-show_entries",
                "format=duration",
                "-of",
                "json",
                str(path),
            ],
            capture_output=True,
            text=True,
            timeout=20,
            check=True,
        )
        duration = float(json.loads(result.stdout)["format"]["duration"])
        return duration if 0 < duration < 86400 else None
    except (subprocess.SubprocessError, ValueError, KeyError, OSError):
        return None


def prepare_snapshot(job, data, storage_key, parent=None, versions=None):
    """Resolve media and prepare rows before taking the publication transaction lock."""
    if parent:
        source_import = parent.source_import
    else:
        source_import = Import.objects.get(id=job.payload["import_id"], workspace=job.workspace)
    snapshot = Snapshot(
        workspace=job.workspace,
        conversation=source_import.conversation,
        source_import=source_import,
        parent=parent,
        job=job,
        storage_key=storage_key,
        summary={"message_count": data["count"], "participants": data.get("participants", [])},
        pseudonymized=bool(
            (parent and parent.pseudonymized) or "pseudonymize" in job.payload.get("actions", [])
        ),
    )
    messages, attachments = [], []
    previous_media = (
        {
            (a.message.ordinal, a.filename): a
            for a in Attachment.objects.filter(snapshot=parent).select_related("message")
        }
        if parent
        else {}
    )
    last_beat = time.monotonic()
    for row in data["messages"]:
        if time.monotonic() - last_beat >= 5:
            heartbeat(job)
            last_beat = time.monotonic()
        message = Message(
            workspace=job.workspace,
            snapshot=snapshot,
            ordinal=row["ordinal"],
            timestamp=parse_datetime(row["timestamp"]) if row.get("timestamp") else None,
            sender=row.get("sender", ""),
            text=row.get("text", ""),
            enriched=row.get("enriched", ""),
            media=[{k: v for k, v in a.items() if k != "path"} for a in row.get("media", [])],
        )
        messages.append(message)
        for media in row.get("media", []):
            path = Path(media["path"]) if media.get("path") else None
            key = relative(path) if path and path.is_file() else ""
            previous = previous_media.get((message.ordinal, media["filename"]))
            history = list(previous.versions) if previous else []
            history.extend((versions or {}).get((message.ordinal, media["kind"]), []))
            attachments.append(
                Attachment(
                    workspace=job.workspace,
                    snapshot=snapshot,
                    message=message,
                    filename=media["filename"],
                    kind=media["kind"],
                    status=media["status"],
                    storage_key=key,
                    sha256=(
                        previous.sha256
                        if previous and previous.storage_key == key
                        else sha256(path)
                    )
                    if key
                    else "",
                    duration_seconds=(
                        previous.duration_seconds
                        if previous and previous.storage_key == key
                        else media_duration(path)
                    )
                    if key and media["kind"] == "audio"
                    else None,
                    versions=history,
                )
            )
    return snapshot, messages, attachments


def publish_snapshot(prepared):
    snapshot, messages, attachments = prepared
    snapshot.save(force_insert=True)
    Message.objects.bulk_create(messages, batch_size=1000)
    Attachment.objects.bulk_create(attachments, batch_size=1000)
    return snapshot


def validate_checkpoint(checkpoint, directory, job, index, step):
    expected = {
        "job_id": str(job.id),
        "runtime_id": str(job.runtime_id),
        "index": index,
        "step_sha256": fingerprint(step),
        "credits": step["credits"],
    }
    try:
        valid = all(checkpoint.get(k) == v for k, v in expected.items())
        valid = valid and Path(checkpoint["directory"]).resolve() == directory.resolve()
        valid = valid and checkpoint["output_sha256"] == sha256(directory / "output.json")
        if step["action"] != "analysis":
            valid = valid and checkpoint["chat_sha256"] == sha256(directory / "chat.rds")
        if not valid:
            raise ValueError("Checkpoint identity or artifact mismatch")
    except (KeyError, ValueError, OSError) as exc:
        raise OutcomeUnknown(
            "Um checkpoint não pôde ser validado. A execução precisa de revisão."
        ) from exc


def job_failure(state, pending_step):
    if state == "needs_review":
        return {
            "code": "outcome_unknown",
            "message": "Uma chamada pode ter sido concluída pelo provedor. A reserva foi mantida para revisão. Não haverá repetição automática.",
        }
    if state == "cancelled":
        return {"code": "cancelled", "message": "Execução cancelada."}
    if is_native_transcription(pending_step):
        return {
            "code": "native_transcription_failed",
            "message": "O motor local não concluiu a transcrição deste áudio. Esta etapa não foi cobrada. Verifique o modelo e a memória disponível antes de tentar novamente.",
        }
    return {
        "code": "task_failed",
        "message": "A etapa não foi concluída. Verifique o arquivo e a configuração do motor.",
    }


def execute_job(job):
    attempt = JobAttempt.objects.get(job=job, fence=job.fence)
    root = path_for(attempt.storage_key)
    root.mkdir(parents=True, exist_ok=True, mode=0o700)
    charged, completed, results, versions = 0, 0, [], {}
    pending_step = {}
    try:
        if job.kind == "import":
            imported = Import.objects.select_related("upload").get(
                pk=job.payload["import_id"], workspace=job.workspace
            )
            stage_archive(
                path_for(imported.upload.storage_key), root / "selected.zip", imported.text_file
            )
            data = run_r(
                {
                    "action": "import",
                    "library": job.runtime.library_path,
                    "zip_path": str(root / "selected.zip"),
                    "chat_key": str(imported.id),
                    "timezone": imported.timezone,
                    "date_order": imported.date_order,
                },
                root / "import",
                job,
            )
            storage_key = relative(root / "import")
            parent = None
        else:
            if job.payload.get("provider_mode", settings.PROVIDER_MODE) != settings.PROVIDER_MODE:
                raise RuntimeError("The worker provider mode differs from the accepted quote")
            parent = Snapshot.objects.select_related("source_import", "conversation").get(
                id=job.payload["snapshot_id"],
                workspace=job.workspace,
                conversation__deleted_at=None,
            )
            input_rds = path_for(parent.storage_key) / "chat.rds"
            old_attempts = list(
                JobAttempt.objects.filter(job=job, number__lt=job.attempt).order_by("-number")
            )
            steps = job.payload["steps"]
            for index, step in enumerate(steps):
                heartbeat(
                    job, {"completed": completed, "total": len(steps), "stage": step["action"]}
                )
                task_dir = root / f"task-{index:04d}"
                checkpoint = None
                for old in old_attempts:
                    old_dir = path_for(old.storage_key) / task_dir.name
                    if (old_dir / "done.json").exists():
                        try:
                            checkpoint = json.loads((old_dir / "done.json").read_text())
                        except (ValueError, OSError) as exc:
                            raise OutcomeUnknown(
                                "Um checkpoint está ilegível e precisa de revisão."
                            ) from exc
                        validate_checkpoint(checkpoint, old_dir, job, index, step)
                        # Only validated, atomically committed checkpoints can be reused.
                        break
                    if (old_dir / "started.json").exists() and step.get("credits", 0) > 0:
                        if is_native_transcription(step):
                            pending_step = step
                            raise RuntimeError("Transcrição local interrompida sem resultado.")
                        raise OutcomeUnknown(
                            "Uma chamada externa foi interrompida sem confirmação do resultado."
                        )
                if checkpoint is None:
                    if step.get("profile"):
                        from .planning import enabled_profile

                        enabled_profile(
                            step["profile"]["id"],
                            "analysis" if step["action"] == "analysis" else step["action"],
                            library=job.runtime.library_path,
                        )
                    task_dir.mkdir(exist_ok=True)
                    spec = {
                        **step,
                        "library": job.runtime.library_path,
                        "chat_key": str(job.id),
                        "input_rds": str(input_rds),
                        "apply_aliases": parent.pseudonymized,
                    }
                    if step.get("synthesis"):
                        text = "\n\n".join(
                            f"Análise parcial {i + 1} ({results[i]['period_key']}):\n{results[i]['text']}"
                            for i in step["sources"]
                        )
                        if len(text.encode()) > step["input_budget"]:
                            raise ValueError(
                                "Synthesis inputs exceed the quoted context budget; partial analyses remain available"
                            )
                        spec["prepared_text"] = text
                        spec["ordinals"] = (
                            sorted({n for i in step["sources"] for n in results[i]["citations"]})
                            or step["ordinals"][:1]
                        )
                    atomic_json(
                        task_dir / "started.json",
                        {
                            "step": index,
                            "fence": str(job.fence),
                            "paid": step.get("credits", 0) > 0,
                        },
                    )
                    pending_step = step
                    output = run_r(spec, task_dir, job)
                    checkpoint = {
                        "result": output,
                        "directory": str(task_dir),
                        "credits": step["credits"],
                        "job_id": str(job.id),
                        "runtime_id": str(job.runtime_id),
                        "index": index,
                        "step_sha256": fingerprint(step),
                        "output_sha256": sha256(task_dir / "output.json"),
                        "chat_sha256": sha256(task_dir / "chat.rds")
                        if step["action"] != "analysis"
                        else None,
                    }
                    atomic_json(task_dir / "done.json", checkpoint)
                output = checkpoint["result"]
                task_dir = Path(checkpoint["directory"])
                pending_step = {}
                charged += checkpoint["credits"]
                completed += 1
                if step["action"] == "analysis":
                    refs = [int(n) for n in re.findall(r"\[\[MSG-(\d+)\]\]", output["text"])]
                    valid = set(step["ordinals"])
                    if step.get("synthesis"):
                        valid = {n for i in step["sources"] for n in results[i]["citations"]}
                    invalid = sorted(set(refs) - valid)
                    text = re.sub(
                        r"\[\[MSG-(\d+)\]\]",
                        lambda m, allowed=valid: (
                            m.group(0) if int(m.group(1)) in allowed else "[referência inválida]"
                        ),
                        output["text"],
                    )
                    results.append(
                        {
                            "period_key": step["period_key"],
                            "part": step["part"],
                            "text": text,
                            "citations": sorted(set(refs) & valid),
                            "invalid_citations": invalid,
                            "coverage": "part" if len(steps) > 1 else "selected_period",
                            "evidence_warning": not refs or bool(invalid),
                            "synthesis": bool(step.get("synthesis")),
                            "final_synthesis": bool(step.get("final_synthesis")),
                            "source_parts": step.get("sources", []),
                        }
                    )
                else:
                    input_rds = task_dir / "chat.rds"
                    data = output
                    for ordinal in step.get("ordinals", []):
                        versions.setdefault((ordinal, step["action"]), []).append(
                            {
                                "config": step.get("config"),
                                "status": "processed",
                                "job_id": str(job.id),
                                "profile": step.get("profile", {}).get("id"),
                                "created_at": timezone.now().isoformat(),
                            }
                        )
                # Metering explicitly states that the provider did not expose normalized usage.
                ProviderUsage.objects.get_or_create(
                    key=f"{job.id}:{index}",
                    defaults={
                        "job": job,
                        "measurement": "unknown",
                        "data": {
                            "customer_credits": checkpoint["credits"],
                            "fixture": settings.PROVIDER_MODE == "fixture",
                        },
                    },
                )
            storage_key = relative(input_rds.parent)
        prepared = (
            prepare_snapshot(job, data, storage_key, parent, versions)
            if job.kind != "analysis"
            else None
        )
        with transaction.atomic():
            locked = Job.objects.select_for_update().get(pk=job.pk)
            if (
                locked.fence != job.fence
                or locked.state not in ["running", "cancel_requested"]
                or not Workspace.objects.filter(pk=job.workspace_id, deleted_at=None).exists()
            ):
                raise LeaseLost
            if locked.state == "cancel_requested":
                raise Cancelled
            if not Conversation.objects.filter(
                pk=job.payload["conversation_id"], deleted_at=None
            ).exists():
                raise Cancelled
            if job.kind == "analysis":
                analysis = Analysis.objects.create(
                    workspace=job.workspace,
                    snapshot=parent,
                    job=job,
                    prompt_version_id=job.payload["prompt_version_id"],
                    profile_id=job.payload["profile_id"],
                    period=job.payload["period"],
                    results=results,
                    storage_key=relative(root),
                )
                result = {"analysis_id": str(analysis.id)}
            else:
                snapshot = publish_snapshot(prepared)
                result = {
                    "snapshot_id": str(snapshot.id),
                    "conversation_id": str(snapshot.conversation_id),
                }
            locked.state = "succeeded"
            locked.finished_at = timezone.now()
            locked.result = result
            locked.progress = {
                "completed": completed or 1,
                "total": len(job.payload.get("steps", [])) or 1,
                "stage": "complete",
            }
            locked.save()
            settle(locked, charged)
            attempt.state = "succeeded"
            attempt.finished_at = timezone.now()
            attempt.save()
    except LeaseLost:
        return
    except Exception as exc:
        with transaction.atomic():
            locked = Job.objects.select_for_update().get(pk=job.pk)
            if locked.fence != job.fence:
                return
            # Native audio can have a credit price, but no external provider can
            # bill an unconfirmed attempt. Only committed steps count at settlement.
            unknown = isinstance(exc, OutcomeUnknown) or (
                pending_step.get("credits", 0) > 0 and not is_native_transcription(pending_step)
            )
            if unknown:
                state = "needs_review"
            elif isinstance(exc, Cancelled):
                state = "cancelled"
            elif job.kind == "import" and job.attempt < 3:
                state = "retry_wait"
                locked.available_at = timezone.now() + timedelta(seconds=5 * job.attempt)
            else:
                state = "failed"
            if (
                results
                and job.kind == "analysis"
                and Conversation.objects.filter(
                    pk=job.payload["conversation_id"], deleted_at=None
                ).exists()
            ):
                analysis = Analysis.objects.create(
                    workspace=job.workspace,
                    snapshot=parent,
                    job=job,
                    prompt_version_id=job.payload["prompt_version_id"],
                    profile_id=job.payload["profile_id"],
                    period=job.payload["period"],
                    results=results,
                    storage_key=relative(root),
                )
                locked.result = {"analysis_id": str(analysis.id), "partial": True}
                if state == "failed":
                    state = "partially_succeeded"
            locked.state = state
            locked.error = job_failure(state, pending_step)
            locked.progress = {
                "completed": completed,
                "total": len(job.payload.get("steps", [])) or 1,
                "stage": "interrupted",
                "confirmed_credits": charged,
            }
            if state in TERMINAL_STATES:
                locked.finished_at = timezone.now()
            locked.save()
            attempt.state = state
            attempt.finished_at = timezone.now()
            attempt.save()
            atomic_json(root / "failure.json", {"type": type(exc).__name__, "message": str(exc)})
            if not unknown and state in TERMINAL_STATES:
                settle(locked, charged)
