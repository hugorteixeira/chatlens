import hashlib
import shutil
import subprocess
import time
from pathlib import Path

from django.conf import settings
from django.db import transaction
from django.utils import timezone

from .genflow import r_environment
from .jobs import Cancelled, LeaseLost, heartbeat, run_r
from .models import Job, JobAttempt, RuntimeRelease
from .storage import atomic_json, path_for


def build_release(job):
    """Build only the server's trusted checkout; no user command, URL or package name."""
    attempt = JobAttempt.objects.get(job=job, fence=job.fence)
    work = path_for(attempt.storage_key)
    work.mkdir(parents=True, exist_ok=True)
    library = settings.DATA_DIR / "r-releases" / str(job.id) / str(job.fence)
    library.mkdir(parents=True, exist_ok=True)
    try:
        for package in Path(job.runtime.library_path).iterdir():
            if (
                package.is_dir()
                and package.name != "chatlens"
                and not package.name.startswith("00LOCK")
            ):
                shutil.copytree(package, library / package.name)
        source = settings.CHATLENS_BUILD_SOURCE
        commands = [["R", "CMD", "build", str(source), "--no-build-vignettes"]]

        def command(args, stage):
            heartbeat(job, {"stage": stage, "completed": 0, "total": 3})
            with (work / f"{stage}.log").open("wb") as log:
                process = subprocess.Popen(
                    args,
                    cwd=work,
                    stdout=log,
                    stderr=subprocess.STDOUT,
                    env={**r_environment(work), "R_LIBS": str(library)},
                    start_new_session=True,
                )
                start = time.monotonic()
                try:
                    while process.poll() is None:
                        heartbeat(job)
                        if time.monotonic() - start > 600:
                            raise TimeoutError("Runtime validation timed out")
                        time.sleep(1)
                except BaseException:
                    import os
                    import signal

                    os.killpg(process.pid, signal.SIGKILL)
                    process.wait()
                    raise
                if process.returncode:
                    raise RuntimeError(f"Runtime {stage} failed")

        genflow_digest = None
        if settings.GENFLOW_BUILD_SOURCE:
            command(
                [
                    "R",
                    "CMD",
                    "build",
                    str(Path(settings.GENFLOW_BUILD_SOURCE).resolve()),
                    "--no-build-vignettes",
                ],
                "genflow-build",
            )
            genflow_tars = list(work.glob("genflow_*.tar.gz"))
            if len(genflow_tars) != 1:
                raise RuntimeError("Unexpected Genflow build artifacts")
            command(
                ["R", "CMD", "INSTALL", f"--library={library}", str(genflow_tars[0])],
                "genflow-install",
            )
            genflow_digest = hashlib.sha256(genflow_tars[0].read_bytes()).hexdigest()
        command(commands[0], "build")
        tarballs = list(work.glob("chatlens_*.tar.gz"))
        if len(tarballs) != 1:
            raise RuntimeError("Unexpected build artifacts")
        command(["R", "CMD", "INSTALL", f"--library={library}", str(tarballs[0])], "install")
        command(
            [
                "R",
                "CMD",
                "check",
                str(tarballs[0]),
                "--no-manual",
                "--no-build-vignettes",
                f"--library={library}",
            ],
            "check",
        )
        versions = run_r({"action": "probe", "library": str(library)}, work / "probe", job)
        digest = hashlib.sha256(tarballs[0].read_bytes()).hexdigest()
        with transaction.atomic():
            locked = Job.objects.select_for_update().get(pk=job.pk)
            if locked.fence != job.fence or locked.state != "running":
                raise LeaseLost
            release = RuntimeRelease.objects.create(
                name=f"chatlens-{digest[:12]}-{str(job.id)[:6]}",
                library_path=str(library),
                versions=versions,
                source_sha256=digest,
                status="ready",
                validation={
                    "built_tarball": True,
                    "R_CMD_check": True,
                    "namespace_contract": True,
                    "genflow": genflow_digest or "pinned_from_previous_release",
                },
            )
            locked.state, locked.finished_at = "succeeded", timezone.now()
            locked.result = {"runtime_id": str(release.id)}
            locked.progress = {"stage": "complete", "completed": 3, "total": 3}
            locked.save()
            attempt.state, attempt.finished_at = "succeeded", timezone.now()
            attempt.save()
    except LeaseLost:
        return
    except Exception as exc:
        state = "cancelled" if isinstance(exc, Cancelled) else "failed"
        Job.objects.filter(pk=job.pk, fence=job.fence).update(
            state=state,
            finished_at=timezone.now(),
            error={
                "code": "runtime_build_failed",
                "message": "A release não passou na construção ou validação. A versão ativa foi preservada.",
            },
        )
        attempt.state, attempt.finished_at = state, timezone.now()
        attempt.save()
        atomic_json(work / "failure.json", {"type": type(exc).__name__, "message": str(exc)})
