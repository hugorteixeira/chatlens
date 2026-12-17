import pytest

from core.jobs import claim_job
from core.models import Job, RuntimeRelease
from core.runtime import build_release


@pytest.mark.django_db(transaction=True)
def test_build_check_and_stage_runtime_without_replacing_active_release(tenant, settings, tmp_path):
    _, user, workspace = tenant
    active = RuntimeRelease.objects.get(active=True)
    settings.DATA_DIR = tmp_path
    queued = Job.objects.create(workspace=workspace, user=user, kind="runtime", runtime=active)
    job = claim_job()
    assert job.id == queued.id
    build_release(job)
    job.refresh_from_db()
    assert job.state == "succeeded", job.error
    candidate = RuntimeRelease.objects.get(id=job.result["runtime_id"])
    assert candidate.status == "ready" and not candidate.active
    assert candidate.validation["R_CMD_check"]
    assert RuntimeRelease.objects.get(active=True).id == active.id


@pytest.mark.django_db(transaction=True)
def test_admin_promotion_rollback_and_pinned_jobs(tenant, tmp_path):
    from core.jobs import enqueue

    client, user, workspace = tenant
    user.platform_admin = True
    user.save(update_fields=["platform_admin"])
    original = RuntimeRelease.objects.get(active=True)
    before = enqueue(workspace, user, "import", {})
    candidate = RuntimeRelease.objects.create(
        name="staged-test", library_path=str(tmp_path), status="staged"
    )
    assert (
        client.post(
            f"/api/v1/admin/runtime-releases/{candidate.id}/promote", {}, format="json"
        ).status_code
        == 400
    )
    candidate.status = "ready"
    candidate.save()
    assert (
        client.post(
            f"/api/v1/admin/runtime-releases/{candidate.id}/promote", {}, format="json"
        ).status_code
        == 200
    )
    after = enqueue(workspace, user, "import", {})
    assert after.runtime_id == candidate.id
    before.refresh_from_db()
    assert before.runtime_id == original.id
    assert (
        client.post(
            f"/api/v1/admin/runtime-releases/{original.id}/promote", {}, format="json"
        ).status_code
        == 200
    )
    assert RuntimeRelease.objects.get(active=True).id == original.id
