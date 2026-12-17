import json
from collections import Counter
from pathlib import Path
from zoneinfo import ZoneInfo

from django.conf import settings
from django.db import connection, transaction
from django.db.models import Prefetch, Q
from django.http import FileResponse, Http404
from django.utils import timezone
from rest_framework.exceptions import PermissionDenied, ValidationError
from rest_framework.response import Response

from .billing import reserve, settle
from .catalog import profiles, seed_prompts
from .jobs import enqueue, job_data
from .models import (
    CONTACT_KINDS,
    TERMINAL_STATES,
    Analysis,
    Attachment,
    Contact,
    Conversation,
    Import,
    Job,
    Membership,
    Message,
    Prompt,
    PromptVersion,
    Quote,
    RuntimeRelease,
    Snapshot,
    Upload,
    User,
    Wallet,
    Workspace,
)
from .planning import make_quote, quote_data, timezone_name
from .security import (
    Conflict,
    audit,
    endpoint,
    idempotent,
    object_id,
    page,
    scoped,
    string,
    workspace_access,
)
from .storage import path_for, save_upload


def contact_summary(contact):
    if not contact:
        return None
    return {
        "id": str(contact.id),
        "name": contact.name,
        "kind": contact.kind,
        "notes": contact.notes,
    }


def conversation_data(row):
    snapshots = Snapshot.objects.filter(conversation=row)
    latest = snapshots.order_by("-created_at").first()
    return {
        "id": str(row.id),
        "title": row.title,
        "purpose": row.purpose,
        "contact_id": str(row.contact_id) if row.contact_id else None,
        "contact": contact_summary(row.contact),
        "created_at": row.created_at.isoformat(),
        "import_count": Import.objects.filter(conversation=row).count(),
        "snapshot_count": snapshots.count(),
        "latest_snapshot": snapshot_data(latest) if latest else None,
    }


def snapshot_data(row):
    return {
        "id": str(row.id),
        "conversation_id": str(row.conversation_id),
        "import_id": str(row.source_import_id),
        "parent_id": str(row.parent_id) if row.parent_id else None,
        "summary": row.summary,
        "pseudonymized": row.pseudonymized,
        "created_at": row.created_at.isoformat(),
    }


def prompt_data(row):
    versions = list(row.versions.order_by("-number"))
    return {
        "id": str(row.id),
        "name": row.name,
        "category": row.category,
        "kind": row.kind,
        "archived": row.archived,
        "versions": [
            {
                "id": str(v.id),
                "number": v.number,
                "body": v.body,
                "created_at": v.created_at.isoformat(),
            }
            for v in versions
        ],
    }


def message_data(row):
    return {
        "id": str(row.id),
        "ordinal": row.ordinal,
        "timestamp": row.timestamp.isoformat() if row.timestamp else None,
        "sender": row.sender,
        "text": row.text,
        "enriched": row.enriched,
        "media": row.media,
        "attachments": [
            {
                "id": str(a.id),
                "filename": a.filename,
                "kind": a.kind,
                "status": a.status,
                "versions": a.versions,
                "duration_seconds": a.duration_seconds,
            }
            for a in row.attachment_set.all()
        ],
    }


@endpoint(["GET"], public=True)
def health(request):
    try:
        with connection.cursor() as cursor:
            cursor.execute("SELECT 1")
        from .operations import worker_ready

        return {
            "status": "ok",
            "runtime_ready": RuntimeRelease.objects.filter(active=True, status="ready").exists(),
            "worker_ready": worker_ready(),
        }
    except Exception:
        return Response({"status": "unavailable"}, status=503)


@endpoint(["GET"])
def capabilities(request):
    from .operations import worker_ready

    return {
        "provider_mode": settings.PROVIDER_MODE,
        "upload_limit_bytes": settings.MAX_UPLOAD_BYTES,
        "runtime_ready": RuntimeRelease.objects.filter(active=True, status="ready").exists(),
        "worker_ready": worker_ready(),
        "billing": {
            "enabled": bool(settings.STRIPE_SECRET_KEY and settings.STRIPE_WEBHOOK_SECRET),
            "reason": "" if settings.STRIPE_SECRET_KEY else "Pagamento ainda não configurado",
        },
        "models": profiles(),
        "formats": ["whatsapp_android_zip"],
        "mcp": {"enabled": False, "reason": "Integração prevista para uma próxima versão"},
        "analysis": {"max_parts": 200, "long_inputs": "parts_with_full_coverage"},
    }


@endpoint(["GET"])
def dashboard(request):
    ws = workspace_access(request)
    latest_jobs = Job.objects.filter(workspace=ws).order_by("-created_at")[:6]
    return {
        "conversations": Conversation.objects.filter(workspace=ws, deleted_at=None).count(),
        "imports": Import.objects.filter(workspace=ws, conversation__deleted_at=None).count(),
        "analyses": Analysis.objects.filter(
            workspace=ws, snapshot__conversation__deleted_at=None
        ).count(),
        "active_jobs": Job.objects.filter(workspace=ws).exclude(state__in=TERMINAL_STATES).count(),
        "recent_jobs": [job_data(j) for j in latest_jobs],
        "recent_conversations": [
            conversation_data(c)
            for c in Conversation.objects.filter(workspace=ws, deleted_at=None)
            .select_related("contact")
            .order_by("-created_at")[:4]
        ],
    }


@endpoint(["POST"])
def workspaces(request):
    name = string(request.data, "name", maximum=120)
    purpose = string(
        request.data, "purpose", default="both", choices=["personal", "business", "both"]
    )
    if Membership.objects.filter(user=request.user, role="owner").count() >= 10:
        raise ValidationError("Limite de dez workspaces por conta atingido.")
    with transaction.atomic():
        ws = Workspace.objects.create(name=name, purpose=purpose)
        Membership.objects.create(workspace=ws, user=request.user, role="owner")
        Wallet.objects.create(workspace=ws)
        seed_prompts(ws)
    return Response({"id": str(ws.id), "name": ws.name}, status=201)


@endpoint(["GET", "PATCH"])
def workspace_settings(request, wid):
    ws = workspace_access(request, wid, owner=request.method == "PATCH")
    if request.method == "PATCH":
        ws.name = string(request.data, "name", default=ws.display_name, maximum=120)
        ws.purpose = string(
            request.data, "purpose", default=ws.purpose, choices=["personal", "business", "both"]
        )
        ws.timezone = timezone_name(
            string(request.data, "timezone", default=ws.timezone, maximum=64)
        )
        preferences = request.data.get("settings", ws.settings)
        if not isinstance(preferences, dict) or set(preferences) - {
            "default_period",
            "pseudonymize_default",
        }:
            raise ValidationError({"settings": "Configuração não reconhecida."})
        if preferences.get("default_period", "all") not in [
            "all",
            "year",
            "month",
            "week",
            "day",
        ] or not isinstance(preferences.get("pseudonymize_default", False), bool):
            raise ValidationError({"settings": "Valor de configuração inválido."})
        ws.settings = preferences
        ws.save()
        audit(request, "workspace.settings_updated", ws.id, ws)
    return {
        "id": str(ws.id),
        "name": ws.display_name,
        "purpose": ws.purpose,
        "timezone": ws.timezone,
        "settings": ws.settings,
    }


@endpoint(["GET", "POST", "DELETE"])
def members(request, wid):
    ws = workspace_access(request, wid, owner=request.method != "GET")
    if request.method == "POST":
        email = string(request.data, "email", maximum=254).lower()
        role = string(request.data, "role", choices=["member", "viewer"])
        user = User.objects.filter(email=email, email_verified=True, is_active=True).first()
        if not user:
            raise ValidationError(
                {"email": "Peça à pessoa para criar e verificar sua conta antes de adicioná-la."}
            )
        with transaction.atomic():
            membership, created = Membership.objects.get_or_create(
                workspace=ws, user=user, defaults={"role": role}
            )
            if not created and membership.role != "owner":
                membership.role = role
                membership.save()
        audit(request, "workspace.member_added", user.id, ws, role=role)
    if request.method == "DELETE":
        member = scoped(Membership, ws, request.data.get("id"))
        if member.role == "owner":
            raise ValidationError("O proprietário não pode ser removido.")
        member.delete()
        audit(request, "workspace.member_removed", member.user_id, ws)
    return {
        "items": [
            {"id": str(m.id), "name": m.user.first_name, "email": m.user.email, "role": m.role}
            for m in Membership.objects.filter(workspace=ws).select_related("user")
        ]
    }


@endpoint(["GET", "POST", "PATCH", "DELETE"])
def contacts(request, pk=None):
    ws = workspace_access(request, write=request.method != "GET")
    row = scoped(Contact, ws, pk) if pk else None
    if request.method in ["POST", "PATCH"]:
        values = {
            "name": string(request.data, "name", maximum=120),
            "kind": string(
                request.data,
                "kind",
                default="person",
                choices=list(CONTACT_KINDS),
            ),
            "notes": string(request.data, "notes", default="", maximum=5000, blank=True),
        }
        if row:
            for key, value in values.items():
                setattr(row, key, value)
            row.save()
        else:
            row = Contact.objects.create(workspace=ws, **values)
    if request.method == "DELETE":
        if not row:
            raise Http404
        row.delete()
        return Response(status=204)

    def serialize(c):
        linked = getattr(c, "active_conversations", None)
        if linked is None:
            linked = list(
                Conversation.objects.filter(workspace=ws, contact=c, deleted_at=None).order_by(
                    "-created_at"
                )
            )
        return {
            "id": str(c.id),
            "name": c.name,
            "kind": c.kind,
            "notes": c.notes,
            "conversation_count": len(linked),
            "conversations": [
                {
                    "id": str(conv.id),
                    "title": conv.title,
                    "purpose": conv.purpose,
                    "created_at": conv.created_at.isoformat(),
                }
                for conv in linked
            ],
        }

    if row:
        return serialize(row)
    query = Contact.objects.filter(workspace=ws).prefetch_related(
        Prefetch(
            "conversation_set",
            queryset=Conversation.objects.filter(workspace=ws, deleted_at=None).order_by(
                "-created_at"
            ),
            to_attr="active_conversations",
        )
    )
    if request.query_params.get("search"):
        term = request.query_params["search"][:120]
        query = query.filter(Q(name__icontains=term) | Q(notes__icontains=term))
    if request.query_params.get("kind") in CONTACT_KINDS:
        query = query.filter(kind=request.query_params["kind"])
    return page(query, request, serialize)


@endpoint(["GET", "POST", "PATCH", "DELETE"])
def conversations(request, pk=None):
    ws = workspace_access(request, write=request.method != "GET")
    row = scoped(Conversation, ws, pk, deleted_at=None) if pk else None
    if request.method in ["POST", "PATCH"]:
        title = string(request.data, "title", maximum=160)
        purpose = string(
            request.data, "purpose", default="personal", choices=["personal", "business"]
        )
        if row and "contact_id" not in request.data:
            contact = row.contact
        else:
            contact = (
                scoped(Contact, ws, request.data["contact_id"])
                if request.data.get("contact_id")
                else None
            )
        if row:
            row.title, row.purpose, row.contact = title, purpose, contact
            row.save()
        else:
            if request.headers.get("Idempotency-Key"):

                def create():
                    created = Conversation.objects.create(
                        workspace=ws, title=title, purpose=purpose, contact=contact
                    )
                    return {**conversation_data(created), "snapshots": []}, 200

                return idempotent(request, ws, "conversations", create)
            row = Conversation.objects.create(
                workspace=ws, title=title, purpose=purpose, contact=contact
            )
    if request.method == "DELETE":
        if not row:
            raise Http404
        from .privacy import delete_conversation

        delete_conversation(row)
        audit(request, "conversation.deleted", row.id, ws)
        return Response(status=204)
    if row:
        result = conversation_data(row)
        result["snapshots"] = [
            snapshot_data(s)
            for s in Snapshot.objects.filter(conversation=row).order_by("-created_at")
        ]
        return result
    query = Conversation.objects.filter(workspace=ws, deleted_at=None).select_related("contact")
    if request.query_params.get("search"):
        term = request.query_params["search"][:160]
        query = query.filter(Q(title__icontains=term) | Q(contact__name__icontains=term))
    if request.query_params.get("purpose") in ["personal", "business"]:
        query = query.filter(purpose=request.query_params["purpose"])
    contact_filter = request.query_params.get("contact_id")
    if contact_filter == "none":
        query = query.filter(contact__isnull=True)
    elif contact_filter:
        query = query.filter(contact_id=object_id(contact_filter))
    return page(query, request, conversation_data)


@endpoint(["POST"])
def uploads(request):
    ws = workspace_access(request, write=True)
    if not request.user.email_verified:
        raise PermissionDenied("Confirme seu e-mail antes de enviar conversas.")
    if "file" not in request.FILES:
        raise ValidationError({"file": "Selecione um ZIP."})
    file = request.FILES["file"]
    from django.db.models import Sum

    from .security import rate_limit

    rate_limit(request, "uploads", 60, 3600)
    key, digest, size, manifest = save_upload(file, ws)
    try:
        with transaction.atomic():
            Workspace.objects.select_for_update().get(pk=ws.pk)
            used = Upload.objects.filter(workspace=ws).aggregate(total=Sum("size"))["total"] or 0
            if used + size > settings.WORKSPACE_UPLOAD_LIMIT_BYTES:
                raise ValidationError(
                    "O workspace atingiu o limite de armazenamento de arquivos originais. Exclua importações antigas antes de continuar."
                )
            row = Upload.objects.create(
                workspace=ws,
                user=request.user,
                filename=Path(file.name).name[:255],
                storage_key=key,
                sha256=digest,
                size=size,
                candidates=manifest["candidates"],
                manifest={k: v for k, v in manifest.items() if k != "candidates"},
            )
    except Exception:
        path_for(key).unlink(missing_ok=True)
        raise
    return Response(
        {
            "id": str(row.id),
            "filename": row.filename,
            "size": size,
            "candidates": row.candidates,
            "duplicate": Upload.objects.filter(workspace=ws, sha256=digest)
            .exclude(pk=row.pk)
            .exists(),
        },
        status=201,
    )


@endpoint(["POST"])
def upload_complete(request, pk):
    ws = workspace_access(request, write=True)
    upload = scoped(Upload, ws, pk)
    upload.completed = True
    upload.save(update_fields=["completed"])
    return {"id": str(upload.id), "completed": True}


@endpoint(["GET", "POST"])
def imports(request, pk=None):
    ws = workspace_access(request, write=request.method == "POST")

    def data(row):
        job = Job.objects.filter(workspace=ws, payload__import_id=str(row.id)).first()
        return {
            "id": str(row.id),
            "conversation_id": str(row.conversation_id),
            "filename": row.upload.filename,
            "created_at": row.created_at.isoformat(),
            "duplicate_of": str(row.duplicate_of_id) if row.duplicate_of_id else None,
            "job": job_data(job) if job else None,
        }

    if request.method == "POST":
        upload = scoped(Upload, ws, request.data.get("upload_id"), completed=True)
        conversation = scoped(
            Conversation, ws, request.data.get("conversation_id"), deleted_at=None
        )
        selected = request.data.get("text_file")
        if not selected and len(upload.candidates) == 1:
            selected = upload.candidates[0]["path"]
        if selected not in [c["path"] for c in upload.candidates]:
            raise ValidationError({"text_file": "Escolha qual TXT contém a conversa."})
        tz = timezone_name(string(request.data, "timezone", default=ws.timezone, maximum=64))
        date_order = string(request.data, "date_order", default="dmy", choices=["dmy", "mdy"])

        def create():
            duplicate = Import.objects.filter(
                workspace=ws,
                conversation=conversation,
                upload__sha256=upload.sha256,
                text_file=selected,
                timezone=tz,
                date_order=date_order,
            ).first()
            row = Import.objects.create(
                workspace=ws,
                upload=upload,
                conversation=conversation,
                text_file=selected,
                timezone=tz,
                date_order=date_order,
                duplicate_of=duplicate,
            )
            job = enqueue(
                ws,
                request.user,
                "import",
                {"import_id": str(row.id), "conversation_id": str(conversation.id)},
            )
            audit(request, "import.queued", row.id, ws)
            return {"import_id": str(row.id), "job_id": str(job.id)}, 202

        return idempotent(request, ws, "imports", create)
    if pk:
        return data(scoped(Import, ws, pk, conversation__deleted_at=None))
    query = Import.objects.filter(workspace=ws, conversation__deleted_at=None).select_related(
        "upload"
    )
    if request.query_params.get("conversation_id"):
        query = query.filter(conversation_id=object_id(request.query_params["conversation_id"]))
    return page(query, request, data)


@endpoint(["GET"])
def messages(request, pk=None):
    ws = workspace_access(request)
    if pk:
        message = scoped(Message, ws, pk, snapshot__conversation__deleted_at=None)
        query = Message.objects.filter(
            snapshot=message.snapshot,
            ordinal__gte=max(1, message.ordinal - 5),
            ordinal__lte=message.ordinal + 5,
        ).prefetch_related("attachment_set")
        return {"items": [message_data(m) for m in query], "focus": str(message.id)}
    snapshot = scoped(
        Snapshot, ws, request.query_params.get("snapshot_id"), conversation__deleted_at=None
    )
    query = Message.objects.filter(snapshot=snapshot).prefetch_related("attachment_set")
    if request.query_params.get("search"):
        query = query.filter(
            Q(enriched__icontains=request.query_params["search"][:500])
            | Q(sender__icontains=request.query_params["search"][:500])
        )
    if request.query_params.get("ordinal"):
        try:
            ordinal = int(request.query_params["ordinal"])
        except ValueError:
            raise ValidationError("Número de mensagem inválido.") from None
        query = query.filter(ordinal__gte=max(1, ordinal - 5), ordinal__lte=ordinal + 5)
    return page(query, request, message_data, "ordinal")


@endpoint(["GET"])
def attachment_download(request, pk):
    ws = workspace_access(request)
    attachment = scoped(Attachment, ws, pk, snapshot__conversation__deleted_at=None)
    if not attachment.storage_key or not path_for(attachment.storage_key).is_file():
        raise Http404
    audit(request, "attachment.downloaded", attachment.id, ws)
    return FileResponse(
        path_for(attachment.storage_key).open("rb"),
        as_attachment=True,
        filename=Path(attachment.filename).name,
        content_type="application/octet-stream",
    )


@endpoint(["GET", "POST", "PATCH"])
def prompts(request, pk=None):
    ws = workspace_access(request, write=request.method != "GET")
    row = scoped(Prompt, ws, pk) if pk else None
    if request.method == "POST":
        name = string(request.data, "name", maximum=140)
        body = string(request.data, "body", maximum=20000)
        kind = string(request.data, "kind", default="analysis", choices=["analysis", "image"])
        with transaction.atomic():
            row = Prompt.objects.create(workspace=ws, name=name, kind=kind, category="custom")
            PromptVersion.objects.create(prompt=row, number=1, body=body)
    if request.method == "PATCH":
        if not row:
            raise Http404
        row.name = string(request.data, "name", default=row.name, maximum=140)
        if "archived" in request.data:
            if not isinstance(request.data["archived"], bool):
                raise ValidationError("Estado de arquivamento inválido.")
            row.archived = request.data["archived"]
        row.save()
    return (
        prompt_data(row)
        if row
        else page(Prompt.objects.filter(workspace=ws, archived=False), request, prompt_data)
    )


@endpoint(["POST"])
def prompt_versions(request, pk):
    ws = workspace_access(request, write=True)
    row = scoped(Prompt, ws, pk)
    body = string(request.data, "body", maximum=20000)
    with transaction.atomic():
        row = Prompt.objects.select_for_update().get(pk=row.pk)
        last = row.versions.order_by("-number").first()
        PromptVersion.objects.create(prompt=row, number=(last.number if last else 0) + 1, body=body)
    return prompt_data(row)


@endpoint(["POST"])
def quotes(request, kind):
    ws = workspace_access(request, write=True)
    from .security import rate_limit

    rate_limit(request, "quotes", 30, 60)
    if not request.user.email_verified:
        raise PermissionDenied("Confirme seu e-mail antes de processar conversas.")
    return Response(quote_data(make_quote(request, ws, kind)), status=201)


@endpoint(["POST"])
def runs(request, kind):
    ws = workspace_access(request, write=True)

    def create():
        quote = scoped(Quote, ws, request.data.get("quote_id"), kind=kind, user=request.user)
        if quote.job_id:
            return {"job_id": str(quote.job_id)}, 202
        if quote.expires_at < timezone.now():
            raise Conflict("A cotação expirou. Gere uma nova estimativa.")
        scoped(Snapshot, ws, quote.payload["snapshot_id"], conversation__deleted_at=None)
        job = enqueue(ws, request.user, kind, quote.payload)
        reserve(quote, job)
        quote.job = job
        quote.save(update_fields=["job"])
        audit(request, f"{kind}.queued", job.id, ws, reserved_credits=quote.max_credits)
        return {"job_id": str(job.id), "quote_id": str(quote.id)}, 202

    return idempotent(request, ws, f"{kind}-runs", create)


@endpoint(["GET"])
def jobs(request, pk=None):
    ws = workspace_access(request)
    if pk:
        return job_data(scoped(Job, ws, pk))
    return page(Job.objects.filter(workspace=ws), request, job_data)


@endpoint(["POST"])
def job_action(request, pk, action):
    ws = workspace_access(request, write=True)
    with transaction.atomic():
        scoped(Job, ws, pk)
        job = Job.objects.select_for_update().get(pk=pk, workspace=ws)
        if action == "cancel":
            if job.state in ["queued", "retry_wait"]:
                job.state = "cancelled"
                job.finished_at = timezone.now()
                settle(job, 0)
            elif job.state == "running":
                job.state = "cancel_requested"
        else:
            if job.state not in ["failed", "cancelled"] or job.kind != "import":
                raise Conflict(
                    "Somente importações interrompidas podem ser repetidas aqui. Para chamadas pagas, revise o resultado e crie uma nova cotação."
                )
            scoped(Conversation, ws, job.payload["conversation_id"], deleted_at=None)
            job.state, job.error, job.finished_at = "queued", {}, None
        job.save()
        audit(request, f"job.{action}", job.id, ws)
    return job_data(job)


@endpoint(["GET"])
def analyses(request, pk=None):
    ws = workspace_access(request)

    def data(row, full=False):
        contact_context = row.job.payload.get("contact_context")
        result = {
            "id": str(row.id),
            "snapshot_id": str(row.snapshot_id),
            "conversation_id": str(row.snapshot.conversation_id),
            "conversation_title": row.snapshot.conversation.title,
            "contact": contact_summary(row.snapshot.conversation.contact),
            "used_contact_context": bool(row.job.payload.get("include_contact_context")),
            "prompt_name": row.prompt_version.prompt.name,
            "prompt_version": row.prompt_version.number,
            "model": row.profile.name,
            "period": row.period,
            "created_at": row.created_at.isoformat(),
            "parts": len(row.results),
            "fixture": row.profile.service == "fixture",
            "partial": bool(row.job.result.get("partial")),
            "job_state": row.job.state,
        }
        if full:
            result["results"] = row.results
            result["prompt"] = row.prompt_version.body
            result["contact_context"] = contact_context
        return result

    if pk:
        return data(scoped(Analysis, ws, pk, snapshot__conversation__deleted_at=None), True)
    query = Analysis.objects.filter(
        workspace=ws, snapshot__conversation__deleted_at=None
    ).select_related("snapshot__conversation__contact", "prompt_version__prompt", "profile", "job")
    if request.query_params.get("snapshot_id"):
        query = query.filter(snapshot_id=object_id(request.query_params["snapshot_id"]))
    contact_filter = request.query_params.get("contact_id")
    if contact_filter == "none":
        query = query.filter(snapshot__conversation__contact__isnull=True)
    elif contact_filter:
        query = query.filter(snapshot__conversation__contact_id=object_id(contact_filter))
    return page(query, request, data)


@endpoint(["GET"])
def timeline(request):
    ws = workspace_access(request)
    snapshot = scoped(
        Snapshot, ws, request.query_params.get("snapshot_id"), conversation__deleted_at=None
    )
    days, participants = Counter(), Counter()
    for row in Message.objects.filter(snapshot=snapshot).values("timestamp", "sender").iterator():
        if row["timestamp"]:
            days[row["timestamp"].astimezone(ZoneInfo(ws.timezone)).strftime("%Y-%m-%d")] += 1
        participants[row["sender"]] += 1
    return {
        "days": [{"date": day, "messages": count} for day, count in sorted(days.items())],
        "participants": [
            {"name": name, "messages": count} for name, count in participants.most_common()
        ],
        "measurement": "deterministic",
        "timezone": ws.timezone,
    }


@endpoint(["GET"])
def export_snapshot(request, pk):
    ws = workspace_access(request)
    snapshot = scoped(Snapshot, ws, pk, conversation__deleted_at=None)
    from django.http import StreamingHttpResponse

    def lines():
        yield json.dumps({"snapshot": snapshot_data(snapshot)}, ensure_ascii=False) + "\n"
        for message in (
            Message.objects.filter(snapshot=snapshot)
            .prefetch_related("attachment_set")
            .iterator(chunk_size=500)
        ):
            yield json.dumps(message_data(message), ensure_ascii=False) + "\n"

    audit(request, "snapshot.exported", snapshot.id, ws)
    response = StreamingHttpResponse(lines(), content_type="application/x-ndjson")
    response["Content-Disposition"] = f'attachment; filename="chatlens-{snapshot.id}.ndjson"'
    return response
