from django.conf import settings

from . import genflow
from .models import ModelProfile, Plan, Prompt, PromptVersion
from .security import Unavailable

TEMPLATES = [
    (
        "Dinâmica da conversa",
        "personal",
        "Identifique padrões de escuta, reciprocidade e mudanças ao longo da conversa. Separe observações, hipóteses e perguntas para reflexão. Considere exemplos que contradigam a hipótese. Não faça diagnósticos ou inferências sobre intenção não observável.",
    ),
    (
        "Momentos e acordos",
        "personal",
        "Resuma acontecimentos importantes, combinados e assuntos que merecem uma nova conversa. Mostre a evolução do diálogo e cite exemplos. Não atribua traços de personalidade.",
    ),
    (
        "Oportunidades com clientes",
        "business",
        "Identifique necessidades declaradas, objeções, oportunidades e próximos passos. Diferencie promessas de decisões confirmadas. Cite mensagens que sustentem cada conclusão.",
    ),
    (
        "Qualidade do atendimento",
        "business",
        "Analise clareza, acompanhamento, perguntas sem resposta e resolução de problemas. Proponha melhorias concretas apoiadas em exemplos, considerando horário e contexto. Não invente métricas.",
    ),
]


def seed_prompts(workspace):
    for name, category, body in TEMPLATES:
        prompt = Prompt.objects.create(workspace=workspace, name=name, category=category)
        PromptVersion.objects.create(prompt=prompt, number=1, body=body)


def profile_available(profile, services=None, library=None):
    if profile.options:
        return False, "Este runtime aceita somente os parâmetros padrão do perfil"
    if not profile.enabled:
        return False, "Modelo desativado"
    if profile.service == "fixture":
        return (
            (True, "Respostas sintéticas de teste")
            if settings.PROVIDER_MODE == "fixture"
            else (False, "Disponível somente no modo de testes")
        )
    if settings.PROVIDER_MODE == "fixture":
        return False, "O ambiente está configurado para respostas sintéticas"
    if services is None:
        services = genflow.services(genflow.registry(library))
    service = services.get(profile.service)
    if not service or profile.kind not in service["kinds"]:
        return False, "Serviço indisponível neste runtime"
    if not service["configured"]:
        return False, "Credencial do serviço não configurada"
    return True, ""


def profile_data(profile, services=None):
    available, reason = profile_available(profile, services)
    return {
        "id": str(profile.id),
        "name": profile.name,
        "kind": profile.kind,
        "service": profile.service,
        "model": profile.model,
        "enabled": profile.enabled,
        "available": available,
        "reason": reason,
        "credits_per_unit": profile.credits_per_unit,
        "context_chars": profile.context_chars,
    }


def profiles(services=None):
    rows = ModelProfile.objects.order_by("kind", "name")
    if settings.PROVIDER_MODE == "live":
        rows = rows.exclude(service="fixture")
        if services is None and rows:
            try:
                services = genflow.services(genflow.registry())
            except Unavailable:
                # Keep the rest of /capabilities usable during a runtime outage.
                services = {}
    return [profile_data(p, services) for p in rows]


def seed_catalog():
    for kind, name in [
        ("analysis", "Análise de teste"),
        ("image", "Imagens de teste"),
        ("audio", "Áudio de teste"),
    ]:
        ModelProfile.objects.get_or_create(
            service="fixture",
            kind=kind,
            model="synthetic-v1",
            defaults={"name": name, "credits_per_unit": 1, "context_chars": 16000},
        )
    # Models are operator-managed rather than silently chosen for a paid request.
    Plan.objects.get_or_create(name="Essencial", defaults={"credits": 2000, "price_minor": 3900})
    Plan.objects.get_or_create(name="Ampliado", defaults={"credits": 8000, "price_minor": 11900})
