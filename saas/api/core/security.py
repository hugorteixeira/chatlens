import base64
import hashlib
import ipaddress
import json
import logging
import uuid
from datetime import timedelta
from functools import wraps

from django.conf import settings
from django.core.exceptions import ValidationError as DjangoValidationError
from django.db import transaction
from django.http import Http404, JsonResponse
from django.utils import timezone
from rest_framework.decorators import api_view, permission_classes
from rest_framework.exceptions import APIException, PermissionDenied, ValidationError
from rest_framework.permissions import AllowAny
from rest_framework.response import Response
from rest_framework.views import exception_handler as drf_exception_handler

from .models import AuditEvent, Idempotency, Membership, RateBucket, Workspace


class Conflict(APIException):
    status_code = 409
    default_code = "conflict"
    default_detail = "A operação conflita com o estado atual."


class Unavailable(APIException):
    status_code = 503
    default_code = "unavailable"
    default_detail = "Este recurso ainda não está configurado."


def exception_handler(exc, context):
    if isinstance(exc, DjangoValidationError):
        exc = ValidationError(exc.messages)
    response = drf_exception_handler(exc, context)
    if response is None:
        request_id = getattr(context["request"], "request_id", "")
        logging.getLogger("chatlens.api").error(
            "request_failed request_id=%s type=%s", request_id, type(exc).__name__
        )
        return Response(
            {
                "error": {
                    "code": "internal_error",
                    "message": "Não foi possível concluir a operação.",
                    "details": {},
                    "request_id": request_id,
                }
            },
            status=500,
        )
    if response is not None:
        response.data = {
            "error": {
                "code": getattr(
                    exc,
                    "default_code",
                    "not_found" if response.status_code == 404 else "invalid_request",
                ),
                "message": str(getattr(exc, "detail", "Recurso não encontrado."))
                if not isinstance(getattr(exc, "detail", None), (dict, list))
                else "Verifique os campos informados.",
                "details": response.data,
                "request_id": getattr(context["request"], "request_id", ""),
            }
        }
    return response


class RequestContextMiddleware:
    def __init__(self, get_response):
        self.get_response = get_response

    def __call__(self, request):
        request.request_id = str(uuid.uuid4())
        try:
            response = self.get_response(request)
        except Exception:
            # Django owns logging. Do not include raw exception/context in the API response.
            response = JsonResponse(
                {
                    "error": {
                        "code": "internal_error",
                        "message": "Não foi possível concluir a operação.",
                        "request_id": request.request_id,
                    }
                },
                status=500,
            )
        response["X-Request-ID"] = request.request_id
        if (
            request.path.startswith("/api/")
            and response.status_code >= 400
            and "json" not in response.get("Content-Type", "")
        ):
            response = JsonResponse(
                {
                    "error": {
                        "code": "not_found" if response.status_code == 404 else "invalid_request",
                        "message": "Recurso não encontrado."
                        if response.status_code == 404
                        else "Não foi possível concluir a operação.",
                        "details": {},
                        "request_id": request.request_id,
                    }
                },
                status=response.status_code,
            )
            response["X-Request-ID"] = request.request_id
        response["X-Frame-Options"] = "DENY"
        response["Cache-Control"] = "no-store" if request.path.startswith("/api/") else "no-cache"
        response["Content-Security-Policy"] = (
            "default-src 'self'; img-src 'self' blob: data:; media-src 'self' blob:; style-src 'self' 'unsafe-inline'; script-src 'self'; connect-src 'self'; frame-ancestors 'none'; base-uri 'self'; form-action 'self'"
        )
        return response


def endpoint(methods, public=False):
    def decorate(fn):
        @wraps(fn)
        def wrapped(request, *args, **kwargs):
            if request.method not in ("GET", "HEAD", "OPTIONS"):
                if not isinstance(request.data, dict):
                    raise ValidationError(
                        "O corpo da requisição deve ser um objeto JSON ou formulário."
                    )
                from rest_framework.authentication import CSRFCheck

                check = CSRFCheck(lambda _: None)
                check.process_request(request)
                reason = check.process_view(request, None, (), {})
                if reason:
                    raise PermissionDenied("Sessão de segurança expirada. Atualize a página.")
            allowed = route_methods(fn.__name__, methods, "pk" in kwargs)
            if request.method.lower() not in allowed and request.method not in ["HEAD", "OPTIONS"]:
                from rest_framework.exceptions import MethodNotAllowed

                raise MethodNotAllowed(request.method)
            result = fn(request, *args, **kwargs)
            return (
                result
                if isinstance(result, Response) or hasattr(result, "status_code")
                else Response(result)
            )

        if public:
            wrapped = permission_classes([AllowAny])(wrapped)
        view = api_view(methods)(wrapped)
        view.endpoint_name = fn.__name__
        view.is_public = public
        return view

    return decorate


def string(data, key, *, default=None, maximum=200, choices=None, blank=False):
    value = data.get(key, default)
    if not isinstance(value, str) or (not blank and not value.strip()) or len(value) > maximum:
        raise ValidationError({key: "Informe um texto válido."})
    value = value.strip()
    if choices and value not in choices:
        raise ValidationError({key: "Opção inválida."})
    return value


def object_id(value):
    try:
        return uuid.UUID(str(value))
    except (ValueError, TypeError, AttributeError):
        raise Http404 from None


def workspace_access(request, wid=None, write=False, owner=False):
    wid = wid or request.headers.get("X-Workspace-ID") or request.query_params.get("workspace_id")
    if not wid:
        raise ValidationError({"workspace_id": "Selecione um workspace."})
    try:
        member = Membership.objects.select_related("workspace").get(
            workspace_id=object_id(wid), user=request.user, workspace__deleted_at=None
        )
    except Membership.DoesNotExist:
        raise Http404 from None
    if (write and member.role == "viewer") or (owner and member.role != "owner"):
        raise PermissionDenied("Você não tem permissão para alterar este workspace.")
    return member.workspace


def scoped(model, workspace, pk, **filters):
    try:
        return model.objects.get(id=object_id(pk), workspace=workspace, **filters)
    except model.DoesNotExist:
        raise Http404 from None


def admin_access(request):
    if not request.user.platform_admin:
        raise PermissionDenied("Acesso restrito a administradores da plataforma.")


def audit(request, action, target="", workspace=None, **details):
    AuditEvent.objects.create(
        actor=request.user if request.user.is_authenticated else None,
        workspace=workspace,
        action=action,
        target=str(target),
        details=details,
    )


def rate_limit(request, scope, limit=10, seconds=300):
    # Keyed by direct peer; deployment proxy must not expose a forgeable forwarded header.
    peer = request.META.get("REMOTE_ADDR", "")
    if settings.TRUST_PROXY and peer in settings.TRUSTED_PROXY_IPS:
        forwarded = request.headers.get("X-Forwarded-For", "")
        try:
            peer = str(ipaddress.ip_address(forwarded))
        except ValueError:
            pass
    if (
        scope == "register"
        and settings.DEBUG
        and settings.PROVIDER_MODE == "fixture"
        and peer in ("127.0.0.1", "::1")
    ):
        # Browser fixtures share loopback with the operator. Keep their short window
        # separate from live registration limits, without disabling throttling.
        scope = "register-local-fixture"
        limit, seconds = 100, 60
    actor = str(request.user.id) if request.user.is_authenticated else peer
    identity = f"{scope}:{actor}"
    key = hashlib.sha256(identity.encode()).hexdigest()
    now = timezone.now()
    with transaction.atomic():
        bucket, _ = RateBucket.objects.get_or_create(
            key=key, defaults={"expires_at": now + timedelta(seconds=seconds)}
        )
        bucket = RateBucket.objects.select_for_update().get(pk=bucket.pk)
        if bucket.expires_at <= now:
            bucket.count = 0
            bucket.expires_at = now + timedelta(seconds=seconds)
        bucket.count += 1
        count = bucket.count
        remaining = max(0, (bucket.expires_at - now).total_seconds())
        bucket.save()
    if count > limit:
        from rest_framework.exceptions import Throttled

        raise Throttled(wait=remaining)


def idempotent(request, workspace, route, callback):
    key = request.headers.get("Idempotency-Key", "")
    if not key or len(key) > 100:
        raise ValidationError({"Idempotency-Key": "Informe uma chave única de até 100 caracteres."})
    digest = hashlib.sha256(
        json.dumps(request.data, sort_keys=True, default=str).encode()
    ).hexdigest()
    with transaction.atomic():
        # Serializes short mutations only; no provider/network operations in callback.
        Workspace.objects.select_for_update().get(pk=workspace.pk)
        previous = Idempotency.objects.filter(
            user=request.user, workspace=workspace, route=route, key=key
        ).first()
        if previous:
            if previous.digest != digest:
                raise Conflict("Esta chave já foi usada com outros parâmetros.")
            return Response(previous.response, status=previous.status)
        data, status = callback()
        Idempotency.objects.create(
            user=request.user,
            workspace=workspace,
            route=route,
            key=key,
            digest=digest,
            response=data,
            status=status,
        )
        return Response(data, status=status)


def page(queryset, request, serializer, ordering="-created_at"):
    try:
        limit = min(100, max(1, int(request.query_params.get("limit", 30))))
        offset = max(
            0, int(base64.urlsafe_b64decode(request.query_params.get("cursor") or "MA==").decode())
        )
    except (ValueError, UnicodeDecodeError):
        raise ValidationError({"cursor": "Cursor inválido."}) from None
    rows = list(queryset.order_by(ordering, "id")[offset : offset + limit + 1])
    return {
        "items": [serializer(row) for row in rows[:limit]],
        "next_cursor": base64.urlsafe_b64encode(str(offset + limit).encode()).decode()
        if len(rows) > limit
        else None,
    }


def route_methods(name, methods, detail):
    methods = [m.lower() for m in methods]
    contracts = {
        "contacts": (["get", "post"], ["get", "patch", "delete"]),
        "conversations": (["get", "post"], ["get", "patch", "delete"]),
        "prompts": (["get", "post"], ["get", "patch", "delete"]),
        "imports": (["get", "post"], ["get"]),
        "accounts": (["get"], ["patch"]),
        "plans": (["get"], ["patch"]),
    }
    return (
        [method for method in contracts[name][int(detail)] if method in methods]
        if name in contracts
        else methods
    )
