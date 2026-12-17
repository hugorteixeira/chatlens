from pathlib import Path

from django.conf import settings
from django.db import connection, transaction
from django.utils import timezone
from rest_framework.exceptions import ValidationError

from . import genflow
from .billing import settle, stripe_client
from .catalog import profile_data, profiles
from .jobs import enqueue, job_data
from .models import AuditEvent, Job, ModelProfile, Plan, RuntimeRelease, User, Workspace
from .security import (
    Conflict,
    admin_access,
    audit,
    endpoint,
    object_id,
    page,
    rate_limit,
    string,
    workspace_access,
)


@endpoint(["GET"])
def overview(request):
    admin_access(request)
    return {
        "accounts": User.objects.count(),
        "workspaces": Workspace.objects.filter(deleted_at=None).count(),
        "active_jobs": Job.objects.filter(state="running").count(),
        "needs_review": Job.objects.filter(state="needs_review").count(),
        "runtime_ready": RuntimeRelease.objects.filter(active=True, status="ready").exists(),
    }


@endpoint(["GET", "PATCH"])
def accounts(request, pk=None):
    admin_access(request)
    if request.method == "PATCH":
        user = User.objects.filter(pk=object_id(pk)).first()
        if not user or user == request.user:
            raise ValidationError("Conta inválida para esta alteração.")
        active = request.data.get("is_active")
        if not isinstance(active, bool):
            raise ValidationError("Informe is_active como booleano.")
        user.is_active = active
        user.save(update_fields=["is_active"])
        audit(request, "admin.account_state", user.id, active=active)
    return page(
        User.objects.all(),
        request,
        lambda u: {
            "id": str(u.id),
            "email": u.email,
            "name": u.first_name,
            "is_active": u.is_active,
            "email_verified": u.email_verified,
            "joined_at": u.date_joined.isoformat(),
        },
        "-date_joined",
    )


def _selection(catalog, data, *, browse=False, refresh=False):
    service = string(data, "service", maximum=30)
    if (browse or refresh) and data.get("kind") == "catalog":
        if browse and service == "*":
            return {"id": "*"}, "catalog"
        return genflow.provider(catalog, service), "catalog"
    kind = string(data, "kind", choices=["analysis", "audio", "image"])
    return genflow.provider(catalog, service, kind), kind


@endpoint(["GET"])
def provider_models(request):
    admin_access(request)
    catalog = genflow.registry()
    entry, kind = _selection(catalog, request.query_params, browse=True)
    result = genflow.models(catalog, entry, kind)
    return {key: result[key] for key in ("items", "manual", "updated_at")}


@endpoint(["POST"])
def refresh_provider(request):
    admin_access(request)
    rate_limit(request, "refresh-provider", limit=60)
    catalog = genflow.registry()
    entry, kind = _selection(catalog, request.data, refresh=True)
    genflow.refresh(catalog, entry)
    audit(request, "admin.models_refreshed", entry["id"], kind=kind)
    return {"service": entry["id"], "updated": True}


@endpoint(["GET", "POST"])
def providers(request):
    admin_access(request)
    catalog = genflow.registry()
    services = genflow.services(catalog)
    if request.method == "POST":
        entry, kind = _selection(catalog, request.data)
        model = string(request.data, "model", maximum=160)
        name = string(request.data, "name", maximum=120)
        credits = request.data.get("credits_per_unit", 1)
        context = request.data.get("context_chars", 32000)
        if type(credits) is not int or type(context) is not int:
            raise ValidationError("Preço e contexto devem ser números inteiros.")
        if not 1 <= credits <= 10000 or not 8000 <= context <= 48000:
            raise ValidationError("Preço ou contexto fora dos limites permitidos.")
        genflow.validate_model(catalog, entry, kind, model)
        with transaction.atomic():
            # Serialize additions across admins without changing older profiles or quotes.
            with connection.cursor() as cursor:
                cursor.execute("SELECT pg_advisory_xact_lock(81923193)")
            if ModelProfile.objects.filter(service=entry["id"], model=model, kind=kind).exists():
                raise Conflict("Este modelo já está cadastrado para este uso.")
            profile = ModelProfile.objects.create(
                service=entry["id"],
                model=model,
                kind=kind,
                name=name,
                credits_per_unit=credits,
                context_chars=context,
            )
            audit(request, "admin.model_created", profile.id)
    return {
        "items": profiles(services),
        "providers": list(services.values()),
        "genflow_version": catalog["version"],
        "catalog_explorer": catalog.get("catalog_explorer", False),
        "provider_mode": settings.PROVIDER_MODE,
    }


@endpoint(["PATCH"])
def provider_state(request, pk):
    admin_access(request)
    profile = ModelProfile.objects.filter(pk=object_id(pk)).first()
    if not profile or not isinstance(request.data.get("enabled"), bool):
        raise ValidationError("Configuração inválida.")
    profile.enabled = request.data["enabled"]
    profile.save(update_fields=["enabled"])
    audit(request, "admin.model_state", profile.id, enabled=profile.enabled)
    return profile_data(profile)


@endpoint(["GET", "PATCH"])
def plans(request, pk=None):
    admin_access(request)
    if request.method == "PATCH":
        plan = Plan.objects.filter(pk=object_id(pk)).first()
        if not plan:
            raise ValidationError("Plano inválido.")
        # Published price/credit amounts stay stable; create a new plan for commercial changes.
        plan.stripe_price = string(request.data, "stripe_price", maximum=120)
        if not plan.stripe_price.startswith("price_"):
            raise ValidationError("Informe o ID de preço do Stripe.")
        price = stripe_client().v1.prices.retrieve(plan.stripe_price).to_dict_recursive()
        recurring = price.get("recurring") or {}
        if (
            not price.get("active")
            or price.get("unit_amount") != plan.price_minor
            or price.get("currency", "").upper() != plan.currency
            or recurring.get("interval") != "month"
            or recurring.get("interval_count") != 1
        ):
            raise ValidationError(
                "O preço Stripe deve estar ativo e corresponder ao valor, à moeda e à periodicidade mensal deste plano."
            )
        plan.save(update_fields=["stripe_price"])
        audit(request, "admin.plan_configured", plan.id)
    return {
        "items": [
            {
                "id": str(p.id),
                "name": p.name,
                "credits": p.credits,
                "price_minor": p.price_minor,
                "currency": p.currency,
                "stripe_price": p.stripe_price,
            }
            for p in Plan.objects.all()
        ]
    }


@endpoint(["GET"])
def jobs(request):
    admin_access(request)
    return page(
        Job.objects.all(), request, lambda j: {**job_data(j), "workspace_id": str(j.workspace_id)}
    )


@endpoint(["POST"])
def review_job(request, pk):
    admin_access(request)
    note = string(request.data, "note", maximum=2000)
    try:
        charged = int(request.data.get("charged_credits"))
    except (ValueError, TypeError):
        raise ValidationError("Informe os créditos confirmados após conferir o provedor.") from None
    with transaction.atomic():
        job = Job.objects.select_for_update().filter(pk=object_id(pk)).first()
        if not job or job.state != "needs_review":
            raise Conflict("Este trabalho não aguarda revisão.")
        if not int(job.progress.get("confirmed_credits", 0)) <= charged <= job.quote.max_credits:
            raise ValidationError(
                "A cobrança deve respeitar o trabalho confirmado e o máximo autorizado."
            )
        settle(job, charged, reviewed=True)
        job.state = "partially_succeeded" if job.result.get("analysis_id") else "failed"
        job.finished_at = timezone.now()
        job.error = {
            "code": "reviewed",
            "message": "Execução revisada. Você pode solicitar uma nova cotação.",
        }
        job.save()
        audit(
            request, "admin.job_reviewed", job.id, job.workspace, charged_credits=charged, note=note
        )
    return job_data(job)


@endpoint(["GET"])
def audit_events(request):
    admin_access(request)
    return page(
        AuditEvent.objects.all(),
        request,
        lambda e: {
            "id": str(e.id),
            "action": e.action,
            "target": e.target,
            "actor_id": str(e.actor_id) if e.actor_id else None,
            "workspace_id": str(e.workspace_id) if e.workspace_id else None,
            "details": e.details,
            "created_at": e.created_at.isoformat(),
        },
    )


@endpoint(["GET", "POST"])
def runtimes(request):
    admin_access(request)
    if request.method == "POST":
        ws = workspace_access(request, owner=True)
        if not settings.DEBUG:
            from .security import Unavailable

            raise Unavailable(
                "Neste ambiente, releases são construídas pelo pipeline e registradas pelo comando stage_runtime. A promoção continua disponível aqui."
            )
        if Job.objects.filter(
            kind="runtime", state__in=["queued", "running", "retry_wait"]
        ).exists():
            raise Conflict("Já existe uma preparação de release em andamento.")
        job = enqueue(ws, request.user, "runtime", {})
        audit(request, "admin.runtime_build_requested", job.id)
        return {"job_id": str(job.id)}
    return {
        "items": [
            {
                "id": str(r.id),
                "name": r.name,
                "versions": r.versions,
                "status": r.status,
                "active": r.active,
                "validation": r.validation,
                "created_at": r.created_at.isoformat(),
            }
            for r in RuntimeRelease.objects.order_by("-created_at")
        ],
        "build_available": settings.DEBUG,
        "build_source": "Checkout local do servidor, sem URL ou comando fornecido pelo navegador",
    }


@endpoint(["POST"])
def promote_runtime(request, pk):
    admin_access(request)
    with transaction.atomic():
        # Stable singleton lock serializes promote/rollback across administrators.
        with connection.cursor() as cursor:
            cursor.execute("SELECT pg_advisory_xact_lock(81923192)")
        release = RuntimeRelease.objects.filter(pk=object_id(pk), status="ready").first()
        if not release or not Path(release.library_path).is_dir():
            raise ValidationError("Release indisponível ou não validada.")
        RuntimeRelease.objects.filter(active=True).update(active=False)
        release.active = True
        release.save(update_fields=["active"])
        audit(request, "admin.runtime_promoted", release.id)
    return {
        "id": str(release.id),
        "active": True,
        "message": "Novos trabalhos usarão esta release. Trabalhos existentes mantêm a versão registrada.",
    }
