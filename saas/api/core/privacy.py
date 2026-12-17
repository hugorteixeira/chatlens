"""Deletion intent survives restoring an older database through a separate journal."""

import json

from django.conf import settings
from django.contrib.auth import logout
from django.contrib.sessions.models import Session
from django.db import transaction
from django.http import FileResponse, StreamingHttpResponse
from django.utils import timezone
from rest_framework.exceptions import PermissionDenied
from rest_framework.response import Response

from .billing import settle, stripe_client
from .models import (
    TERMINAL_STATES,
    AccessToken,
    Analysis,
    Contact,
    Conversation,
    DeletionTombstone,
    Import,
    Job,
    Membership,
    Message,
    PromptVersion,
    Snapshot,
    User,
    Wallet,
    Workspace,
)
from .security import admin_access, audit, endpoint, rate_limit, scoped, string, workspace_access
from .storage import atomic_json, path_for


def journal(kind, object_id, workspace_id=None):
    record = {
        "kind": kind,
        "object_id": str(object_id),
        "workspace_id": str(workspace_id or object_id),
    }
    atomic_json(settings.DELETION_JOURNAL / f"{kind}-{object_id}.json", record)
    return record


def tombstone(record):
    DeletionTombstone.objects.update_or_create(
        kind=record["kind"],
        object_id_deleted=record["object_id"],
        defaults={"workspace_id_deleted": record["workspace_id"], "purged_at": None},
    )


def cancel_jobs(query):
    for job in query.select_for_update().exclude(state__in=TERMINAL_STATES):
        job.state = (
            "cancel_requested" if job.state in ["running", "cancel_requested"] else "cancelled"
        )
        job.save(update_fields=["state"])
        if job.state == "cancelled":
            settle(job, 0)


def delete_conversation(conversation):
    # Intent is fsynced before acknowledgement; restoring requires this latest journal.
    record = journal("conversation", conversation.id, conversation.workspace_id)
    with transaction.atomic():
        Conversation.objects.filter(pk=conversation.id).update(deleted_at=timezone.now())
        tombstone(record)
        cancel_jobs(
            Job.objects.filter(
                workspace=conversation.workspace, payload__conversation_id=str(conversation.id)
            )
        )


def apply_account_deletion(user):
    record = journal("account", user.id)
    for ws in Workspace.objects.filter(membership__user=user, membership__role="owner"):
        journal("workspace", ws.id)
        with transaction.atomic():
            Workspace.objects.filter(pk=ws.id).update(deleted_at=timezone.now())
            tombstone({"kind": "workspace", "object_id": str(ws.id), "workspace_id": str(ws.id)})
            cancel_jobs(Job.objects.filter(workspace=ws))
        for conversation in Conversation.objects.filter(workspace=ws):
            delete_conversation(conversation)
    with transaction.atomic():
        user.is_active = False
        user.email = user.username = f"deleted-{user.id}@invalid.local"
        user.first_name = user.last_name = ""
        user.email_verified = user.platform_admin = False
        user.set_unusable_password()
        user.save()
        Membership.objects.filter(user=user).delete()
        AccessToken.objects.filter(user=user).delete()
        tombstone(record)
    revoke_sessions(user)


def revoke_sessions(user, keep=None):
    # Session payloads are decoded with Django's signed serializer, never raw JSON.
    for session in Session.objects.filter(expire_date__gt=timezone.now()).iterator():
        if session.session_key != keep and session.get_decoded().get("_auth_user_id") == str(
            user.id
        ):
            session.delete()


def verify_identity(request):
    rate_limit(request, "identity-confirm", 8, 300)
    if not request.user.check_password(string(request.data, "password", maximum=256)):
        raise PermissionDenied("Senha inválida.")


@endpoint(["POST"])
def revoke_other_sessions(request):
    verify_identity(request)
    revoke_sessions(request.user, keep=request.session.session_key)
    audit(request, "account.sessions_revoked", request.user.id)
    return {"ok": True}


@endpoint(["POST"])
def admin_verify_email(request):
    admin_access(request)
    verify_identity(request)
    if not request.user.email_verified:
        request.user.email_verified = True
        request.user.save(update_fields=["email_verified"])
        audit(request, "account.email_self_verified_by_admin", request.user.id)
    return {"ok": True}


@endpoint(["DELETE"])
def delete_account(request):
    verify_identity(request)
    # Cancel subscriptions before erasure; an external failure is explicit and retryable.
    for wallet in Wallet.objects.filter(
        workspace__membership__user=request.user, workspace__membership__role="owner"
    ).exclude(subscription_id=""):
        if wallet.subscription_status not in ["canceled", "none", "incomplete_expired"]:
            stripe_client().v1.subscriptions.cancel(wallet.subscription_id)
            wallet.subscription_status = "canceled"
            wallet.save(update_fields=["subscription_status"])
    audit(request, "account.deletion_requested", request.user.id)
    apply_account_deletion(request.user)
    logout(request)
    return Response(status=204)


@endpoint(["GET"])
def export_account(request):
    owned = list(
        Membership.objects.filter(
            user=request.user, role="owner", workspace__deleted_at=None
        ).values_list("workspace_id", flat=True)
    )

    def records():
        yield {
            "type": "account",
            "name": request.user.first_name,
            "email": request.user.email,
            "format": "chatlens-account-v1",
            "media": "Download original ZIPs separately through the imports area",
        }
        for model, kind, fields in [
            (Workspace, "workspace", ["id", "name", "purpose", "timezone", "settings"]),
            (Contact, "contact", ["id", "workspace_id", "name", "kind", "notes"]),
            (
                Conversation,
                "conversation",
                ["id", "workspace_id", "title", "purpose", "contact_id"],
            ),
            (
                Import,
                "import",
                ["id", "workspace_id", "conversation_id", "text_file", "timezone", "date_order"],
            ),
            (
                Snapshot,
                "snapshot",
                [
                    "id",
                    "workspace_id",
                    "conversation_id",
                    "source_import_id",
                    "parent_id",
                    "summary",
                ],
            ),
            (
                Message,
                "message",
                [
                    "id",
                    "workspace_id",
                    "snapshot_id",
                    "ordinal",
                    "timestamp",
                    "sender",
                    "text",
                    "enriched",
                    "media",
                ],
            ),
            (
                Analysis,
                "analysis",
                ["id", "workspace_id", "snapshot_id", "prompt_version_id", "period", "results"],
            ),
        ]:
            query = model.objects.filter(
                **{"id__in" if model is Workspace else "workspace_id__in": owned}
            )
            if model is Conversation:
                query = query.filter(deleted_at=None)
            elif model is Import:
                query = query.filter(conversation__deleted_at=None)
            elif model is Snapshot:
                query = query.filter(conversation__deleted_at=None)
            elif model in [Message, Analysis]:
                query = query.filter(snapshot__conversation__deleted_at=None)
            for row in query.values(*fields).iterator():
                yield {"type": kind, **row}
        for row in (
            PromptVersion.objects.filter(prompt__workspace_id__in=owned)
            .values("id", "prompt_id", "number", "body", "prompt__name")
            .iterator()
        ):
            yield {"type": "prompt_version", **row}

    response = StreamingHttpResponse(
        (json.dumps(row, default=str, ensure_ascii=False) + "\n" for row in records()),
        content_type="application/x-ndjson",
    )
    response["Content-Disposition"] = 'attachment; filename="chatlens-account.ndjson"'
    return response


@endpoint(["GET"])
def download_import(request, pk):
    ws = workspace_access(request)
    imported = scoped(Import, ws, pk, conversation__deleted_at=None)
    return FileResponse(
        path_for(imported.upload.storage_key).open("rb"),
        as_attachment=True,
        filename=imported.upload.filename,
        content_type="application/zip",
    )


def reapply_journal():
    for path in sorted(settings.DELETION_JOURNAL.glob("*.json")):
        record = json.loads(path.read_text())
        if record["kind"] == "account":
            user = User.objects.filter(pk=record["object_id"], is_active=True).first()
            if user:
                apply_account_deletion(user)
        elif record["kind"] == "workspace":
            with transaction.atomic():
                Workspace.objects.filter(pk=record["object_id"]).update(deleted_at=timezone.now())
                cancel_jobs(Job.objects.filter(workspace_id=record["object_id"]))
                tombstone(record)
            for conversation in Conversation.objects.filter(
                workspace_id=record["object_id"], deleted_at=None
            ):
                delete_conversation(conversation)
        elif record["kind"] == "conversation":
            conversation = Conversation.objects.filter(pk=record["object_id"]).first()
            if conversation:
                delete_conversation(conversation)
