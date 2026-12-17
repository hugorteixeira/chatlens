import shutil
from datetime import timedelta

from django.db import transaction
from django.utils import timezone

from .billing import settle
from .models import (
    Contact,
    Conversation,
    DeletionTombstone,
    Idempotency,
    Import,
    Job,
    Membership,
    Prompt,
    Quote,
    Upload,
    Workspace,
)
from .storage import path_for


def purge_deleted():
    for tombstone in DeletionTombstone.objects.filter(kind="conversation", purged_at=None):
        conversation = Conversation.objects.filter(pk=tombstone.object_id_deleted).first()
        if not conversation:
            tombstone.purged_at = timezone.now()
            tombstone.save(update_fields=["purged_at"])
            continue
        jobs = Job.objects.filter(
            workspace_id=conversation.workspace_id, payload__conversation_id=str(conversation.id)
        )
        if jobs.filter(state__in=["running", "cancel_requested"]).exists():
            continue
        upload_ids = list(
            Import.objects.filter(conversation=conversation).values_list("upload_id", flat=True)
        )
        # Private attempt directories hold all derived data, including genflow outputs and alias maps.
        for job in jobs:
            folder = path_for(f"{job.workspace_id}/jobs/{job.id}")
            if folder.exists():
                shutil.rmtree(folder)
        with transaction.atomic():
            for job in jobs.select_for_update():
                if job.state == "needs_review":
                    settle(job, int(job.progress.get("confirmed_credits", 0)), reviewed=True)
                Quote.objects.filter(job=job).update(payload={})
                job.payload = {"conversation_id": str(conversation.id), "deleted": True}
                job.result = {}
                job.state = "cancelled" if job.state == "needs_review" else job.state
                job.save()
                job.providerusage_set.all().delete()
            Idempotency.objects.filter(workspace_id=conversation.workspace_id).delete()
            Quote.objects.filter(
                workspace_id=conversation.workspace_id,
                payload__conversation_id=str(conversation.id),
            ).update(payload={})
            conversation.delete()
        for uploaded in Upload.objects.filter(id__in=upload_ids):
            if not Import.objects.filter(upload=uploaded).exists():
                path = path_for(uploaded.storage_key)
                if path.parent.exists():
                    shutil.rmtree(path.parent)
                uploaded.delete()
        tombstone.purged_at = timezone.now()
        tombstone.save(update_fields=["purged_at"])

    for ws in Workspace.objects.filter(deleted_at__isnull=False):
        if (
            Job.objects.filter(workspace=ws, state__in=["running", "cancel_requested"]).exists()
            or Conversation.objects.filter(workspace=ws).exists()
        ):
            continue
        folder = path_for(str(ws.id))
        if folder.exists():
            shutil.rmtree(folder)
        with transaction.atomic():
            Upload.objects.filter(workspace=ws).delete()
            Contact.objects.filter(workspace=ws).delete()
            Prompt.objects.filter(workspace=ws).delete()
            Membership.objects.filter(workspace=ws).delete()
            Idempotency.objects.filter(workspace=ws).delete()
            Quote.objects.filter(workspace=ws).update(payload={})
            Job.objects.filter(workspace=ws).update(payload={"deleted": True}, result={})
            ws.name, ws.settings = "Workspace excluído", {}
            ws.save(update_fields=["name", "settings"])
            DeletionTombstone.objects.filter(object_id_deleted=ws.id, kind="workspace").update(
                purged_at=timezone.now()
            )
    # Abandoned uploads have no conversation references and expire after 24 hours.
    for uploaded in Upload.objects.filter(created_at__lt=timezone.now() - timedelta(hours=24)):
        with transaction.atomic():
            locked = Upload.objects.select_for_update().filter(pk=uploaded.pk).first()
            if not locked or Import.objects.filter(upload=locked).exists():
                continue
            folder = path_for(locked.storage_key).parent
            locked.delete()
        if folder.exists():
            shutil.rmtree(folder)
    Quote.objects.filter(job=None, expires_at__lt=timezone.now() - timedelta(days=1)).delete()
