"""Versioned HTTP contract. Generated paths are checked against the actual router."""

import re

from django.http import JsonResponse

from .models import JOB_STATES
from .security import route_methods

S = {"type": "string"}
ID = {"type": "string", "format": "uuid"}
DT = {"type": "string", "format": "date-time"}
N = {"type": "integer", "minimum": 0}
B = {"type": "boolean"}
ANY = {"type": "object", "additionalProperties": True}


def ref(name):
    return {"$ref": f"#/components/schemas/{name}"}


def array(item):
    return {"type": "array", "items": item}


def obj(properties, required=None):
    return {
        "type": "object",
        "properties": properties,
        "required": list(properties) if required is None else required,
    }


SCHEMAS = {
    "Error": obj(
        {
            "error": obj(
                {"code": S, "message": S, "details": {}, "request_id": S}, ["code", "message"]
            )
        }
    ),
    "User": obj(
        {
            "id": ID,
            "name": S,
            "email": {"type": "string", "format": "email"},
            "email_verified": B,
            "platform_admin": B,
        }
    ),
    "Workspace": obj(
        {
            "id": ID,
            "name": S,
            "purpose": {"type": "string", "enum": ["personal", "business", "both"]},
            "timezone": S,
            "role": {"type": "string", "enum": ["owner", "member", "viewer"]},
        }
    ),
    "Me": obj({"user": ref("User"), "workspaces": array(ref("Workspace")), "admin_access": B}),
    "Snapshot": obj(
        {
            "id": ID,
            "conversation_id": ID,
            "import_id": ID,
            "parent_id": {"anyOf": [ID, {"type": "null"}]},
            "summary": obj({"message_count": N, "participants": array(S)}),
            "pseudonymized": B,
            "created_at": DT,
        }
    ),
    "Conversation": obj(
        {
            "id": ID,
            "title": S,
            "purpose": S,
            "contact_id": {"anyOf": [ID, {"type": "null"}]},
            "contact": {"anyOf": [ref("ContactSummary"), {"type": "null"}]},
            "created_at": DT,
            "import_count": N,
            "snapshot_count": N,
            "latest_snapshot": {"anyOf": [ref("Snapshot"), {"type": "null"}]},
            "snapshots": array(ref("Snapshot")),
        },
        [
            "id",
            "title",
            "purpose",
            "contact_id",
            "contact",
            "created_at",
            "import_count",
            "snapshot_count",
            "latest_snapshot",
        ],
    ),
    "Job": obj(
        {
            "id": ID,
            "kind": S,
            "state": {"type": "string", "enum": JOB_STATES},
            "progress": ANY,
            "result": ANY,
            "error": ANY,
            "attempt": N,
            "created_at": DT,
            "finished_at": {"anyOf": [DT, {"type": "null"}]},
            "runtime_id": {"anyOf": [ID, {"type": "null"}]},
        }
    ),
    "Message": obj(
        {
            "id": ID,
            "ordinal": N,
            "timestamp": {"anyOf": [DT, {"type": "null"}]},
            "sender": S,
            "text": S,
            "enriched": S,
            "media": array(ANY),
            "attachments": array(ANY),
        }
    ),
    "PromptVersion": obj({"id": ID, "number": N, "body": S, "created_at": DT}),
    "Prompt": obj(
        {
            "id": ID,
            "name": S,
            "category": S,
            "kind": S,
            "archived": B,
            "versions": array(ref("PromptVersion")),
        }
    ),
    "ContactSummary": obj({"id": ID, "name": S, "kind": S, "notes": S}),
    "ContactConversation": obj({"id": ID, "title": S, "purpose": S, "created_at": DT}),
    "Contact": obj(
        {
            "id": ID,
            "name": S,
            "kind": S,
            "notes": S,
            "conversation_count": N,
            "conversations": array(ref("ContactConversation")),
        }
    ),
    "Profile": obj(
        {
            "id": ID,
            "name": S,
            "kind": S,
            "service": S,
            "model": S,
            "enabled": B,
            "available": B,
            "reason": S,
            "credits_per_unit": N,
            "context_chars": N,
        }
    ),
    "ProviderCatalog": obj(
        {
            "items": array(ref("Profile")),
            "genflow_version": S,
            "catalog_explorer": B,
            "provider_mode": S,
            "providers": array(
                obj(
                    {
                        "id": S,
                        "label": S,
                        "local": B,
                        "kinds": array(S),
                        "refreshable": B,
                        "configured": B,
                        "can_refresh": B,
                        "keys": array(
                            obj({"names": array(S), "required": B, "source": S, "active": S})
                        ),
                    }
                )
            ),
        }
    ),
    "ModelChoices": obj(
        {
            "items": array(
                obj(
                    {
                        "id": S,
                        "type": S,
                        "confirmed": B,
                        "tags": array(S),
                        "canonical_id": S,
                        "service": S,
                        "pending_tags": array(S),
                        "operations": array(S),
                    },
                    ["id", "type", "confirmed"],
                )
            ),
            "manual": B,
            "updated_at": {"anyOf": [DT, {"type": "null"}]},
        }
    ),
    "Analysis": obj(
        {
            "id": ID,
            "snapshot_id": ID,
            "conversation_id": ID,
            "conversation_title": S,
            "contact": {"anyOf": [ref("ContactSummary"), {"type": "null"}]},
            "used_contact_context": B,
            "contact_context": {"anyOf": [ref("ContactSummary"), {"type": "null"}]},
            "prompt_name": S,
            "prompt_version": N,
            "model": S,
            "period": S,
            "created_at": DT,
            "parts": N,
            "fixture": B,
            "partial": B,
            "job_state": {"type": "string", "enum": JOB_STATES},
            "prompt": S,
            "results": array(
                obj(
                    {
                        "period_key": S,
                        "part": N,
                        "text": S,
                        "citations": array(N),
                        "invalid_citations": array(N),
                        "coverage": S,
                        "evidence_warning": B,
                    }
                )
            ),
        },
        [
            "id",
            "snapshot_id",
            "conversation_id",
            "contact",
            "used_contact_context",
            "prompt_name",
            "parts",
            "fixture",
        ],
    ),
    "Quote": obj(
        {
            "id": ID,
            "kind": S,
            "max_credits": N,
            "units": N,
            "expires_at": DT,
            "snapshot_id": ID,
            "contact_context": {"anyOf": [ref("ContactSummary"), {"type": "null"}]},
            "measurement": S,
            "provider_cost": S,
            "notice": S,
            "steps": array(ANY),
        }
    ),
    "Upload": obj(
        {
            "id": ID,
            "filename": S,
            "size": N,
            "candidates": array(obj({"path": S, "lines_detected": N, "bytes": N})),
            "duplicate": B,
        }
    ),
    "Import": obj(
        {
            "id": ID,
            "conversation_id": ID,
            "filename": S,
            "created_at": DT,
            "duplicate_of": {"anyOf": [ID, {"type": "null"}]},
            "job": {"anyOf": [ref("Job"), {"type": "null"}]},
        }
    ),
    "Queued": obj({"job_id": ID, "import_id": ID, "quote_id": ID}, ["job_id"]),
    "Ledger": obj(
        {
            "id": ID,
            "kind": S,
            "available_delta": {"type": "integer"},
            "reserved_delta": {"type": "integer"},
            "details": ANY,
            "created_at": DT,
            "job_id": {"anyOf": [ID, {"type": "null"}]},
        }
    ),
}
for name in ["Conversation", "Message", "Prompt", "Contact", "Analysis", "Job", "Import", "Ledger"]:
    SCHEMAS["Page" + name] = obj(
        {"items": array(ref(name)), "next_cursor": {"anyOf": [S, {"type": "null"}]}}, ["items"]
    )

REQUESTS = {
    "auth/register": obj(
        {"name": S, "email": S, "password": {"type": "string", "minLength": 10}, "purpose": S},
        ["name", "email", "password"],
    ),
    "auth/login": obj({"email": S, "password": S}),
    "auth/password-reset": obj({"email": S}),
    "auth/reset-password": obj({"token": S, "password": S}),
    "auth/verify-email": obj({"token": S}),
    "contacts": obj({"name": S, "kind": S, "notes": S}, ["name"]),
    "conversations": obj(
        {"title": S, "purpose": S, "contact_id": {"anyOf": [ID, {"type": "null"}]}}, ["title"]
    ),
    "imports": obj(
        {
            "conversation_id": ID,
            "upload_id": ID,
            "text_file": S,
            "timezone": S,
            "date_order": {"type": "string", "enum": ["dmy", "mdy"]},
        },
        ["conversation_id", "upload_id"],
    ),
    "prompts": obj(
        {"name": S, "body": S, "kind": {"type": "string", "enum": ["analysis", "image"]}},
        ["name", "body"],
    ),
    "analysis-quotes": obj(
        {
            "snapshot_id": ID,
            "profile_id": ID,
            "prompt_version_id": ID,
            "period": {"type": "string", "enum": ["all", "year", "month", "week", "day"]},
            "from_date": {"type": ["string", "null"]},
            "to_date": {"type": ["string", "null"]},
            "synthesize": B,
            "include_contact_context": B,
        },
        ["snapshot_id", "profile_id", "prompt_version_id"],
    ),
    "processing-quotes": obj(
        {
            "snapshot_id": ID,
            "actions": array({"type": "string", "enum": ["audio", "image", "pseudonymize"]}),
            "audio_profile_id": ID,
            "image_profile_id": ID,
            "image_prompt": S,
            "force": B,
        },
        ["snapshot_id", "actions"],
    ),
    "analysis-runs": obj({"quote_id": ID}),
    "processing-runs": obj({"quote_id": ID}),
    "me": obj({"name": S}),
    "me/delete": obj({"password": S}),
    "auth/revoke-sessions": obj({"password": S}),
    "auth/admin-verify-email": obj({"password": S}),
    "prompts/{pk}/versions": obj({"body": S}),
    "workspaces": obj({"name": S, "purpose": S}, ["name"]),
    "workspaces/{wid}/settings": obj({"name": S, "purpose": S, "timezone": S, "settings": ANY}, []),
    "workspaces/{wid}/members": obj({"email": S, "role": S, "id": ID}, []),
    "admin/providers": obj(
        {"name": S, "kind": S, "service": S, "model": S, "credits_per_unit": N, "context_chars": N}
    ),
    "admin/providers/{pk}": obj({"enabled": B}),
    "admin/providers/refresh": obj({"service": S, "kind": S}),
    "admin/accounts/{pk}": obj({"is_active": B}),
    "admin/plans/{pk}": obj({"stripe_price": S}),
    "billing/checkout": obj({"plan_id": ID}),
    "admin/jobs/{pk}/review": obj({"charged_credits": N, "note": S}),
}


def build_schema():
    from config.urls import urlpatterns

    paths = {}
    returns = {
        "me": "Me",
        "contacts": "Contact",
        "conversations": "Conversation",
        "messages": "Message",
        "prompts": "Prompt",
        "analyses": "Analysis",
        "jobs": "Job",
        "imports": "Import",
        "billing/usage": "Ledger",
    }
    for pattern in urlpatterns:
        route = str(pattern.pattern)
        if not route.startswith("api/v1/") or route.endswith("openapi.json"):
            continue
        route = re.sub(r"<uuid:(\w+)>", r"{\1}", route)
        short = route.removeprefix("api/v1/")
        callback = pattern.callback
        methods = getattr(getattr(callback, "cls", None), "http_method_names", ["post"])
        methods = route_methods(getattr(callback, "endpoint_name", ""), methods, "{pk}" in short)
        operations = {}
        for method in methods:
            if method in ["options", "head", "trace"]:
                continue
            operation = {
                "operationId": re.sub(r"[^\w]+", "_", method + "_" + short),
                "tags": [short.split("/")[0]],
                "parameters": [],
                "responses": {
                    str(code): {
                        "description": text,
                        "content": {"application/json": {"schema": ref("Error")}},
                    }
                    for code, text in [
                        (400, "Invalid input"),
                        (403, "Authentication or permission denied"),
                        (404, "Not found in the authorized workspace"),
                        (409, "State or idempotency conflict"),
                        (429, "Rate limit"),
                        (503, "Capability unavailable"),
                    ]
                },
            }
            for parameter in re.findall(r"\{(\w+)\}", short):
                operation["parameters"].append(
                    {"in": "path", "name": parameter, "required": True, "schema": ID}
                )
            public = getattr(callback, "is_public", False) or short == "webhooks/stripe"
            operation["security"] = [] if public else [{"session": []}]
            if not public and short != "capabilities" and not short.startswith(("me", "auth/")):
                operation["parameters"].append(
                    {
                        "in": "header",
                        "name": "X-Workspace-ID",
                        "required": not short.startswith("admin/")
                        and "{wid}" not in short
                        and not short.endswith(("/export", "/download")),
                        "schema": ID,
                    }
                )
            if method in ["post", "patch", "delete"] and short != "webhooks/stripe":
                operation["parameters"].append(
                    {"in": "header", "name": "X-CSRFToken", "required": True, "schema": S}
                )
                operation["requestBody"] = {
                    "required": True,
                    "content": {
                        "application/json": {
                            "schema": REQUESTS.get(short, REQUESTS.get(short.split("/{")[0], ANY))
                        }
                    },
                }
            if method == "post" and short in ["imports", "analysis-runs", "processing-runs"]:
                operation["parameters"].append(
                    {
                        "in": "header",
                        "name": "Idempotency-Key",
                        "required": True,
                        "schema": {"type": "string", "maxLength": 100},
                    }
                )
            if short == "uploads":
                operation["requestBody"] = {
                    "required": True,
                    "content": {
                        "multipart/form-data": {
                            "schema": obj({"file": {"type": "string", "format": "binary"}})
                        }
                    },
                }
            response_schema = ANY
            if short == "admin/providers":
                response_schema = ref("ProviderCatalog")
            if short == "admin/providers/{pk}":
                response_schema = ref("Profile")
            if short == "admin/providers/models":
                response_schema = ref("ModelChoices")
            if short == "admin/providers/refresh":
                response_schema = obj({"service": S, "updated": B})
            status = "200"
            family = short.split("/{")[0]
            if family in returns:
                name = returns[family]
                response_schema = ref(
                    ("Page" if method == "get" and "{" not in short and family != "me" else "")
                    + name
                )
            if short == "messages/{pk}/context":
                response_schema = obj({"items": array(ref("Message")), "focus": ID})
            if short == "prompts/{pk}/versions":
                response_schema = (
                    ref("Prompt")
                    if method == "post"
                    else obj({"items": array(ref("PromptVersion"))})
                )
            if short.endswith("-quotes"):
                response_schema, status = ref("Quote"), "201"
            if short == "uploads":
                response_schema, status = ref("Upload"), "201"
            if method == "post" and short in ["imports", "analysis-runs", "processing-runs"]:
                response_schema, status = ref("Queued"), "202"
            operation["responses"][status] = {
                "description": "Success",
                "content": {"application/json": {"schema": response_schema}},
            }
            if method == "delete":
                operation["responses"]["204"] = {"description": "Deleted"}
            if short == "admin/providers/models":
                for name in ["service", "kind"]:
                    operation["parameters"].append(
                        {"in": "query", "name": name, "schema": S, "required": True}
                    )
            elif method == "get" and "{" not in short and short != "admin/providers":
                for name in [
                    "cursor",
                    "limit",
                    "search",
                    "snapshot_id",
                    "conversation_id",
                    "contact_id",
                    "kind",
                    "purpose",
                ]:
                    operation["parameters"].append({"in": "query", "name": name, "schema": S})
            if short.endswith("/export") or short.endswith("/download"):
                if not short.startswith("me/"):
                    operation["parameters"].append(
                        {
                            "in": "query",
                            "name": "workspace_id",
                            "schema": ID,
                            "description": "Workspace scope, as an alternative to X-Workspace-ID",
                        }
                    )
                operation["responses"]["200"] = {
                    "description": "Authorized private download",
                    "content": {
                        "application/octet-stream": {
                            "schema": {"type": "string", "format": "binary"}
                        }
                    },
                }
            operations[method] = operation
        paths["/" + route] = operations
    return {
        "openapi": "3.1.0",
        "info": {
            "title": "Chatlens API",
            "version": "1.0.0",
            "description": "Same-origin sessions and CSRF; every private resource is scoped to an authorized workspace. Credits are integers. Quotes are immutable and expire after 15 minutes. Job acceptance returns HTTP 202.",
        },
        "servers": [{"url": "/"}],
        "paths": paths,
        "components": {
            "securitySchemes": {"session": {"type": "apiKey", "in": "cookie", "name": "sessionid"}},
            "schemas": SCHEMAS,
        },
    }


def openapi(request):
    return JsonResponse(build_schema())
