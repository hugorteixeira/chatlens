import hashlib
import json
import math
from collections import defaultdict
from datetime import timedelta
from zoneinfo import ZoneInfo, ZoneInfoNotFoundError

from django.conf import settings
from django.utils import timezone
from rest_framework.exceptions import ValidationError

from .catalog import profile_available
from .models import (
    CONTACT_KINDS,
    Attachment,
    Message,
    ModelProfile,
    PromptVersion,
    Quote,
    Snapshot,
)
from .security import Unavailable, object_id, scoped, string


def format_contact_context(contact):
    kind_label = CONTACT_KINDS.get(contact.kind, contact.kind)
    lines = [
        "Contexto cadastrado do contato relacionado a esta conversa (use como pano de fundo, sem substituir evidências das mensagens citadas):",
        f"- Nome: {contact.name}",
        f"- Tipo: {kind_label}",
    ]
    notes = (contact.notes or "").strip()
    if notes:
        lines.append(f"- Notas: {notes}")
    return "\n".join(lines)


def timezone_name(value):
    try:
        ZoneInfo(value)
    except (ZoneInfoNotFoundError, TypeError, ValueError):
        raise ValidationError({"timezone": "Fuso horário inválido."}) from None
    return value


def profile_spec(profile):
    return {
        "id": str(profile.id),
        "service": profile.service,
        "model": profile.model,
        "options": profile.options,
        "credits_per_unit": profile.credits_per_unit,
    }


def enabled_profile(pk, kind, library=None):
    try:
        profile = ModelProfile.objects.get(pk=object_id(pk), kind=kind)
    except ModelProfile.DoesNotExist:
        raise ValidationError({"profile_id": "Modelo não encontrado."}) from None
    available, reason = profile_available(profile, library=library)
    if not available:
        raise Unavailable(reason)
    return profile


def make_quote(request, workspace, kind):
    snapshot = scoped(
        Snapshot, workspace, request.data.get("snapshot_id"), conversation__deleted_at=None
    )
    steps = []
    payload = {
        "snapshot_id": str(snapshot.id),
        "conversation_id": str(snapshot.conversation_id),
        "provider_mode": settings.PROVIDER_MODE,
    }
    if kind == "analysis":
        profile = enabled_profile(request.data.get("profile_id"), "analysis")
        try:
            version = PromptVersion.objects.select_related("prompt").get(
                id=object_id(request.data.get("prompt_version_id")),
                prompt__workspace=workspace,
                prompt__kind="analysis",
                prompt__archived=False,
            )
        except PromptVersion.DoesNotExist:
            raise ValidationError({"prompt_version_id": "Escolha uma versão de prompt."}) from None
        period = string(
            request.data, "period", default="all", choices=["all", "year", "month", "week", "day"]
        )
        include_contact_context = request.data.get("include_contact_context", False)
        if not isinstance(include_contact_context, bool):
            raise ValidationError("include_contact_context deve ser booleano.")
        contact_snapshot = None
        base_prompt = version.body
        if include_contact_context:
            contact = snapshot.conversation.contact
            if not contact:
                raise ValidationError(
                    {
                        "include_contact_context": (
                            "Vincule um contato a esta conversa para incluir o contexto na análise."
                        )
                    }
                )
            contact_snapshot = {
                "id": str(contact.id),
                "name": contact.name,
                "kind": contact.kind,
                "notes": contact.notes,
            }
            base_prompt = f"{version.body}\n\n{format_contact_context(contact)}"
        budget = min(profile.context_chars, 48000) - len(base_prompt.encode()) - 4000
        if budget < 2000:
            raise ValidationError(
                "O prompt e o contexto do contato ocupam todo o contexto configurado para este modelo."
                if include_contact_context
                else "O prompt ocupa todo o contexto configurado para este modelo."
            )
        groups = defaultdict(list)
        formats = {"year": "%Y", "month": "%Y-%m", "week": "%G-W%V", "day": "%Y-%m-%d"}
        start, end = request.data.get("from_date"), request.data.get("to_date")
        for value in (start, end):
            if value:
                from datetime import date

                try:
                    date.fromisoformat(value)
                except (ValueError, TypeError):
                    raise ValidationError("Data inválida.") from None
        if start and end and start > end:
            raise ValidationError("A data inicial deve preceder a final.")
        messages = Message.objects.filter(snapshot=snapshot).order_by("ordinal")
        for message in messages.iterator():
            stamp = (
                message.timestamp.astimezone(ZoneInfo(workspace.timezone))
                if message.timestamp
                else None
            )
            day = stamp.strftime("%Y-%m-%d") if stamp else ""
            if (start and day < start) or (end and day > end):
                continue
            key = (
                "all"
                if period == "all"
                else (stamp.strftime(formats[period]) if stamp else "unknown-date")
            )
            line = f"[[MSG-{message.ordinal}]] {stamp.isoformat() if stamp else 'data desconhecida'} · {message.sender}: {message.enriched or message.text}\n"
            # Split exceptionally long messages without discarding any characters.
            chunk, chunk_bytes = "", 0
            for char in line:
                char_bytes = len(char.encode())
                if chunk_bytes + char_bytes > budget:
                    groups[key].append((message.ordinal, chunk))
                    chunk = f"[[MSG-{message.ordinal}]] (continuação) "
                    chunk_bytes = len(chunk.encode())
                chunk += char
                chunk_bytes += char_bytes
            if chunk:
                groups[key].append((message.ordinal, chunk))
        for key, items in groups.items():
            text, ordinals, part = "", [], 1
            for ordinal, line in items:
                if text and len((text + line).encode()) > budget:
                    steps.append(
                        {
                            "action": "analysis",
                            "period_key": key,
                            "part": part,
                            "prepared_text": text,
                            "ordinals": sorted(set(ordinals)),
                        }
                    )
                    text, ordinals, part = "", [], part + 1
                text += line
                ordinals.append(ordinal)
            if text:
                steps.append(
                    {
                        "action": "analysis",
                        "period_key": key,
                        "part": part,
                        "prepared_text": text,
                        "ordinals": sorted(set(ordinals)),
                    }
                )
        if not steps:
            raise ValidationError("Nenhuma mensagem corresponde ao período escolhido.")
        if len(steps) > 200:
            raise ValidationError("Esta análise excede 200 partes. Selecione um período menor.")
        for step in steps:
            step.update(
                profile=profile_spec(profile),
                prompt=base_prompt,
                credits=profile.credits_per_unit
                * max(1, math.ceil(len(step["prepared_text"].encode()) / 4000)),
            )
        synthesize = request.data.get("synthesize", period == "all")
        if not isinstance(synthesize, bool):
            raise ValidationError("synthesize deve ser booleano.")
        if synthesize and len(steps) > 1:
            # A fixed binary reduction tree is quoted before any provider call.
            # No output is truncated if a provider ignores the requested length.
            limit = max(256, (budget - 500) // 8)
            for step in steps:
                step["prompt"] += (
                    f"\nProduza uma análise concisa, com até {limit} caracteres, preservando referências às evidências."
                )
            level = list(range(len(steps)))
            while len(level) > 1:
                next_level = []
                for offset in range(0, len(level), 2):
                    sources = level[offset : offset + 2]
                    if len(sources) == 1:
                        next_level.append(sources[0])
                        continue
                    next_level.append(len(steps))
                    steps.append(
                        {
                            "action": "analysis",
                            "synthesis": True,
                            "sources": sources,
                            "input_budget": budget,
                            "period_key": "Síntese",
                            "part": len(steps) + 1,
                            "ordinals": sorted({n for i in sources for n in steps[i]["ordinals"]}),
                            "profile": profile_spec(profile),
                            "prompt": base_prompt
                            + f"\nSintetize as análises parciais fornecidas, considerando convergências, divergências, cobertura e limitações. Preserve apenas referências presentes nas fontes. Não afirme ter visto mensagens adicionais. Limite a resposta a {limit} caracteres.",
                            "credits": profile.credits_per_unit * max(1, math.ceil(budget / 4000)),
                        }
                    )
                level = next_level
            steps[-1]["final_synthesis"] = True
        payload.update(
            profile_id=str(profile.id),
            prompt_version_id=str(version.id),
            period=period,
            from_date=start,
            to_date=end,
            synthesize=synthesize,
            include_contact_context=include_contact_context,
            contact_context=contact_snapshot,
        )
    else:
        force = request.data.get("force", False)
        if not isinstance(force, bool):
            raise ValidationError("force deve ser booleano.")
        actions = request.data.get("actions", [])
        if (
            not isinstance(actions, list)
            or not actions
            or not all(isinstance(action, str) for action in actions)
            or set(actions) - {"audio", "image", "pseudonymize"}
        ):
            raise ValidationError({"actions": "Escolha áudio, imagens e/ou pseudônimos."})
        for action in ("audio", "image"):
            if action not in actions:
                continue
            profile = enabled_profile(request.data.get(f"{action}_profile_id"), action)
            prompt = (
                string(
                    request.data,
                    "image_prompt",
                    default="Descreva os elementos visíveis relevantes ao contexto da conversa. Não identifique pessoas nem infira atributos sensíveis.",
                    maximum=10000,
                )
                if action == "image"
                else ""
            )
            config = hashlib.sha256(
                json.dumps(
                    {
                        "service": profile.service,
                        "model": profile.model,
                        "options": profile.options,
                        "prompt": prompt,
                    },
                    sort_keys=True,
                ).encode()
            ).hexdigest()
            seen = set()
            for attachment in Attachment.objects.filter(
                snapshot=snapshot, kind=action, status="present"
            ).select_related("message"):
                if not force and any(
                    v.get("config") == config and v.get("status") == "processed"
                    for v in attachment.versions
                ):
                    continue
                # One task per message, including all that message's same-kind attachments.
                if attachment.message.ordinal in seen:
                    continue
                seen.add(attachment.message.ordinal)
                siblings = list(
                    Attachment.objects.filter(
                        message=attachment.message, kind=action, status="present"
                    )
                )
                if (
                    action == "audio"
                    and profile.service != "fixture"
                    and any(a.duration_seconds is None for a in siblings)
                ):
                    raise ValidationError(
                        "Não foi possível medir a duração de um áudio. Revise o arquivo antes de solicitar uma transcrição paga."
                    )
                units = sum(
                    max(1, math.ceil((a.duration_seconds or 60) / 60)) if action == "audio" else 1
                    for a in siblings
                )
                steps.append(
                    {
                        "action": action,
                        "ordinals": [attachment.message.ordinal],
                        "profile": profile_spec(profile),
                        "prompt": prompt,
                        "config": config,
                        "credits": units * profile.credits_per_unit,
                    }
                )
        if "pseudonymize" in actions:
            steps.append({"action": "pseudonymize", "credits": 0})
        if not steps:
            raise ValidationError(
                "As mídias selecionadas já foram processadas com esta configuração, ou não estão disponíveis."
            )
        payload["actions"] = actions
        payload["force"] = force
    payload["steps"] = steps
    payload["input_sha256"] = hashlib.sha256(
        json.dumps(payload, sort_keys=True).encode()
    ).hexdigest()
    return Quote.objects.create(
        workspace=workspace,
        user=request.user,
        kind=kind,
        payload=payload,
        units=len(steps),
        max_credits=sum(s["credits"] for s in steps),
        expires_at=timezone.now() + timedelta(minutes=15),
    )


def quote_data(quote):
    return {
        "id": str(quote.id),
        "kind": quote.kind,
        "max_credits": quote.max_credits,
        "units": quote.units,
        "expires_at": quote.expires_at.isoformat(),
        "measurement": "fixed_customer_price",
        "provider_cost": "unknown",
        "snapshot_id": quote.payload["snapshot_id"],
        "contact_context": quote.payload.get("contact_context"),
        "steps": [
            {
                k: step[k]
                for k in ("action", "period_key", "part", "credits", "synthesis")
                if k in step
            }
            for step in quote.payload["steps"]
        ],
        "notice": "Créditos reservados pelo valor máximo. Apenas etapas concluídas são cobradas; resultados incertos ficam para revisão. Análises grandes são divididas em partes, sem descarte de mensagens.",
    }
