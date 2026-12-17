"""Small server-only adapter to the Genflow installed in a Chatlens release."""

import fcntl
import json
import os
import re
import subprocess
import tempfile
import time
from datetime import UTC, datetime
from functools import lru_cache
from pathlib import Path

from django.conf import settings
from rest_framework.exceptions import ValidationError

from .models import RuntimeRelease
from .security import Conflict, Unavailable

BASE_ENV = {
    "PATH",
    "LANG",
    "LC_ALL",
    "HOME",
    "XDG_DATA_HOME",
    "XDG_CONFIG_HOME",
    "XDG_CACHE_HOME",
    "R_HOME",
    "R_LIBS",
    "R_LIBS_USER",
    "LD_LIBRARY_PATH",
    "SSL_CERT_FILE",
    "SSL_CERT_DIR",
}
ASSIGNMENT = re.compile(r"(?:export\s+)?([A-Za-z_][A-Za-z0-9_]*)\s*=\s*(.*)")
CATALOG_ERRORS = {
    "version": "Atualize o Genflow do runtime ativo para uma versão com suporte ao catálogo (0.0.51 ou posterior).",
    "registry": "Não foi possível ler os serviços do Genflow no runtime ativo.",
    "choices": "Não foi possível ler os modelos deste serviço no Genflow.",
    "catalog": "O catálogo completo requer Genflow 0.0.55 ou posterior.",
    "validate": "Não foi possível conferir as capacidades do modelo no Genflow.",
    "refresh": "O Genflow não conseguiu atualizar a lista. Verifique a conexão e a configuração do serviço.",
    "credentials": "O serviço recusou a credencial. Confira a configuração no servidor.",
}


def r_environment(work_dir, profile=None, library=None):
    env = {key: os.environ[key] for key in BASE_ENV if key in os.environ}
    env.update(
        GENFLOW_OUTPUT_DIR=str(work_dir / "genflow"),
        TMPDIR=str(work_dir / "tmp"),
        OMP_NUM_THREADS="1",
        OPENBLAS_NUM_THREADS="1",
    )
    (work_dir / "tmp").mkdir(exist_ok=True)
    if settings.GENFLOW_MODELS_DIR:
        env["CHATLENS_GENFLOW_MODELS_DIR"] = str(
            Path(settings.GENFLOW_MODELS_DIR).expanduser().resolve()
        )
    if profile and profile["service"] != "fixture":
        service = provider(registry(library), profile["service"])
        values, _ = credentials([service])
        if not service_info(service, values, set())["configured"]:
            raise Unavailable("Credencial do serviço não configurada.")
        env.update(values)
    return env


def _call(library, action, *, environment=None, **params):
    # Credentials may only enter the selected subprocess environment. Discard
    # provider output, including errors that could echo authentication headers.
    with tempfile.TemporaryDirectory(dir=settings.DATA_DIR) as tmp:
        work = Path(tmp)
        spec, output = work / "request.json", work / "response.json"
        spec.write_text(
            json.dumps(dict(library=str(library), action=action, output=str(output), **params))
        )
        try:
            subprocess.run(
                ["Rscript", "--vanilla", str(settings.R_SCRIPT.with_name("catalog.R")), str(spec)],
                env={**r_environment(work), **(environment or {})},
                cwd=work,
                stdout=subprocess.DEVNULL,
                stderr=subprocess.DEVNULL,
                # Expanded OpenAPI catalogs are paginated across hundreds of requests.
                timeout=(900 if params.get("service") in {"fal", "replicate"} else 180)
                if action == "refresh"
                else 30,
                check=True,
            )
            result = json.loads(output.read_text())
        except subprocess.TimeoutExpired:
            raise Unavailable("O Genflow excedeu o tempo de espera. Tente novamente.") from None
        except (OSError, ValueError, subprocess.CalledProcessError):
            raise Unavailable(CATALOG_ERRORS[action]) from None
        if "error" in result:
            raise Unavailable(CATALOG_ERRORS.get(result["error"], CATALOG_ERRORS[action]))
        return result


@lru_cache(maxsize=8)
def _registry(library, models_dir, interval):
    return _call(library, "registry")


def registry(library=None):
    if not library:
        library = (
            RuntimeRelease.objects.filter(active=True, status="ready")
            .values_list("library_path", flat=True)
            .first()
        )
    if not library:
        raise Unavailable("Ative um runtime para acessar o catálogo do Genflow.")
    return {
        **_registry(str(library), settings.GENFLOW_MODELS_DIR, int(time.monotonic() // 60)),
        "library": str(library),
    }


def provider(catalog, service, kind=None):
    for entry in catalog["providers"]:
        if entry["id"] == service and (kind is None or kind in entry["kinds"]):
            return entry
    raise ValidationError("Serviço indisponível para este uso no Genflow.")


def credentials(services):
    """Parse literal assignments like gen_load_credentials, scoped to the registered fields."""
    names = {field["env"] for entry in services for field in entry["fields"]}
    if any(s["id"] == "local-openai" for s in services):
        names.update(["GENFLOW_STT_API_KEY", "GENFLOW_STT_BASE_URL", "GENFLOW_STT_MODEL"])
    values = {name: os.environ[name] for name in names if os.environ.get(name, "").strip()}
    from_file = set()
    try:
        lines = settings.RENVIRON.read_text(encoding="utf-8-sig").splitlines()
    except FileNotFoundError:
        lines = []
    except (OSError, UnicodeError):
        raise Unavailable("Não foi possível ler o .Renviron do servidor.") from None
    for line in lines:
        match = ASSIGNMENT.fullmatch(line.strip())
        if not match or match[1] not in names:
            continue
        name, value = match[1], match[2].strip()
        if len(value) >= 2 and value[0] in "\"'" and value[-1] == value[0]:
            if value[0] == '"':
                value = re.sub(r'\\(["\\])', r"\1", value[1:-1])
            else:
                value = value[1:-1]
        from_file.add(name)
        if value.strip() and "\0" not in value:
            values[name] = value
        else:
            values.pop(name, None)
    return values, from_file


def service_info(entry, values, from_file):
    groups = {}
    needed = set()
    for field in entry["fields"]:
        if field["kind"] not in ("api_key", "api_token", "account_id"):
            continue
        group = field["required_group"]
        groups.setdefault(group, []).append(field["env"])
        if field["required_for_models"]:
            needed.add(group)
    if entry["id"] == "local-openai":
        groups["optional"] = ["GENFLOW_STT_API_KEY"]
    keys = []
    for group, names in groups.items():
        match = next((name for name in names if name in values), None)
        keys.append(
            {
                "names": names,
                "required": group in needed or (not entry["local"] and not entry["custom"]),
                "source": ("file" if match in from_file else "environment") if match else "",
                "active": match or "",
            }
        )
    configured = all(not k["required"] or k["source"] for k in keys)
    can_refresh = (
        entry["refreshable"]
        and settings.PROVIDER_MODE == "live"
        and all(any(n in values for n in groups[g]) for g in needed)
    )
    return {
        **{k: entry[k] for k in ("id", "label", "local", "kinds", "refreshable")},
        "keys": keys,
        "configured": configured,
        "can_refresh": can_refresh,
    }


def services(catalog):
    entries = catalog["providers"]
    values, from_file = credentials(entries)
    return {p["id"]: service_info(p, values, from_file) for p in entries}


def _stamp(path):
    try:
        stat = path.stat()
        return stat.st_mtime_ns, stat.st_size
    except FileNotFoundError:
        return 0, 0


@lru_cache(maxsize=64)
def _choices(library, directory, service, kind, stamp, model):
    return _call(
        library,
        "choices",
        service=service,
        kind=kind,
        environment={"GENFLOW_STT_MODEL": model} if model else {},
    )


def models(catalog, entry, kind):
    service = entry["id"]
    directory = Path(catalog["directory"])
    stamp = _stamp(directory / f"{service}.csv")
    model = credentials([entry])[0].get("GENFLOW_STT_MODEL") if service == "local-openai" else None
    # Native models can be installed or removed independently of their CSV.
    version = (stamp, _stamp(directory / "schemas"), int(time.monotonic() // 60))
    if kind == "catalog":
        files = catalog["providers"] if service == "*" else [entry]
        stamps = tuple((p["id"], _stamp(directory / (p["id"] + ".csv"))) for p in files)
        stamp = max((s for _, s in stamps), default=(0, 0))
        version = (stamps, _stamp(directory / "schemas"))
    result = _choices(catalog["library"], directory, service, kind, version, model)
    return {
        **result,
        "updated_at": datetime.fromtimestamp(stamp[0] / 1e9, UTC).isoformat() if stamp[0] else None,
    }


def validate_model(catalog, entry, kind, model):
    choices = models(catalog, entry, kind)
    if any(row["id"] == model for row in choices["items"]):
        return
    if (
        not choices["manual"]
        or model in choices["excluded"]
        or not re.fullmatch(r"[\w.-]+(?:[:/@+\w.-]*[\w.-])?", model)
        or ".." in model
        or not _call(catalog["library"], "validate", service=entry["id"], kind=kind, model=model)[
            "allowed"
        ]
    ):
        raise ValidationError("Selecione um modelo compatível com o serviço e o uso.")


def refresh(catalog, entry):
    values, from_file = credentials([entry])
    info = service_info(entry, values, from_file)
    if not info["can_refresh"]:
        raise ValidationError(
            "A atualização exige modo real, suporte do serviço e suas credenciais obrigatórias."
        )
    service = entry["id"]
    with (settings.DATA_DIR / f"refresh-{service}.lock").open("a") as lock:
        try:
            fcntl.flock(lock, fcntl.LOCK_EX | fcntl.LOCK_NB)
        except BlockingIOError:
            raise Conflict("Já existe uma atualização em andamento para este serviço.") from None
        _call(catalog["library"], "refresh", service=service, environment=values)
        _choices.cache_clear()
