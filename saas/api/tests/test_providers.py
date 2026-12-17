import csv
import json
from http.server import BaseHTTPRequestHandler, HTTPServer
from pathlib import Path
from threading import Thread

import jsonschema
import pytest

from core import genflow
from core.jobs import run_r
from core.models import AuditEvent, ModelProfile
from core.planning import profile_spec
from core.schema import build_schema

URL = "/api/v1/admin/providers"


@pytest.fixture
def admin(tenant, settings, monkeypatch, tmp_path):
    client, user, _ = tenant
    user.platform_admin = True
    user.save(update_fields=["platform_admin"])
    settings.PROVIDER_MODE = "live"
    settings.GENFLOW_MODELS_DIR = str(tmp_path)
    settings.RENVIRON = tmp_path / ".Renviron"
    settings.RENVIRON.write_text('export GROQ_API_KEY="fake-key"\nOPENAI_API_KEY=other-fake\n')
    for name in ("GROQ_API_KEY", "GROQ_BASE_URL", "CLAUDE_API_KEY", "ANTHROPIC_API_KEY"):
        monkeypatch.delenv(name, raising=False)
    (tmp_path / "groq.csv").write_text(
        "service,model,type,pricing,description\n"
        "groq,llama-test,Chat,,\ngroq,whisper-test,Audio,,\ngroq,embedding-test,Embedding,,\n"
        "groq,family-tts,Vision,,\ngroq,family-realtime,Chat,,\n"
    )
    return client


def validate(response, schema_name):
    assert response.status_code == 200
    schemas = build_schema()["components"]
    jsonschema.Draft202012Validator(
        {**schemas["schemas"][schema_name], "components": schemas}
    ).validate(response.data)
    assert b"fake-key" not in response.content and b"other-fake" not in response.content


def test_catalog_requires_admin(tenant):
    client, _, _ = tenant
    assert client.get(URL).status_code == 403
    assert client.get(URL + "/models").status_code == 403
    assert client.post(URL + "/refresh", {}, format="json").status_code == 403


def test_openai_catalog_uses_model_tags_on_existing_csv(admin, tmp_path):
    path = tmp_path / "openai.csv"
    path.write_text(
        "service,model,type,pricing,description\n"
        "openai,gpt-6.2-sol,Chat,,\nopenai,gpt-4.1-mini-2025-04-14,Chat,,\n"
        "openai,gpt-4o-mini-tts,Vision,,\nopenai,gpt-4o-transcribe,Vision,,\n"
        "openai,gpt-4,Chat,,\nopenai,gpt-image-2,Image,,\n"
        "openai,gpt-live-transcribe,Chat,,\nopenai,gpt-future,Chat,,\n"
    )
    original = path.read_bytes()

    def choices(kind):
        response = admin.get(URL + "/models", {"service": "openai", "kind": kind})
        validate(response, "ModelChoices")
        assert response.data["manual"]
        return {row["id"]: row for row in response.data["items"]}

    images = choices("image")
    assert set(images) == {"gpt-6.2-sol", "gpt-4.1-mini-2025-04-14", "gpt-future"}
    sol = images["gpt-6.2-sol"]
    assert sol["type"] == "Chat" and sol["confirmed"]
    assert set(sol["tags"]) == {"text.generate", "vision", "reasoning"}
    assert images["gpt-4.1-mini-2025-04-14"]["confirmed"]
    assert not images["gpt-future"]["confirmed"] and images["gpt-future"]["tags"] == []
    assert set(choices("analysis")) == set(images) | {"gpt-4"}
    assert choices("audio") == {
        "gpt-4o-transcribe": {
            "id": "gpt-4o-transcribe",
            "type": "STT",
            "confirmed": True,
            "tags": ["audio.transcribe"],
        }
    }
    data = {"kind": "image", "service": "openai", "name": "Sol"}
    for invalid in ("gpt-4", "gpt-4o-mini-tts", "whisper-1"):
        assert admin.post(URL, {**data, "model": invalid}, format="json").status_code == 400
    validate(admin.post(URL, {**data, "model": sol["id"]}, format="json"), "ProviderCatalog")
    assert admin.post(URL, {**data, "model": "gpt-manual"}, format="json").status_code == 200
    assert path.read_bytes() == original


def test_genflow_catalog_and_worker_share_scoped_credentials(
    admin, settings, tmp_path, monkeypatch
):
    monkeypatch.setenv("GROQ_API_KEY", "from-process")
    monkeypatch.setenv("CLAUDE_API_KEY", "fake-alias")
    response = admin.get(URL)
    validate(response, "ProviderCatalog")
    assert response.data["items"] == []
    by_id = {row["id"]: row for row in response.data["providers"]}
    assert by_id["groq"]["keys"][0]["source"] == "file"
    assert by_id["anthropic"]["keys"][0]["active"] == "CLAUDE_API_KEY"
    assert by_id["anthropic"]["keys"][0]["source"] == "environment"
    assert by_id["ollama"]["local"] and by_id["ollama"]["configured"]
    assert "image" in by_id["openrouter"]["kinds"]
    assert "audio" in by_id["openrouter"]["kinds"]
    assert "audio" in by_id["gemini"]["kinds"]
    for kind, expected in [
        ("analysis", "llama-test"),
        ("audio", "whisper-test"),
        ("image", "llama-test"),
    ]:
        result = admin.get(URL + "/models", {"service": "groq", "kind": kind})
        validate(result, "ModelChoices")
        assert [item["id"] for item in result.data["items"]] == [expected]
        assert result.data["items"][0]["confirmed"] == (kind != "image")
    data = {
        "service": "groq",
        "kind": "analysis",
        "model": "llama-test",
        "name": "Teste",
        "credits_per_unit": 3,
    }
    for invalid in [
        {"model": "whisper-test"},
        {"model": "embedding-test"},
        {"service": "../other"},
        {"service": "assemblyai"},
        {"model": "/etc/passwd"},
        {"context_chars": 0},
    ]:
        assert admin.post(URL, {**data, **invalid}, format="json").status_code == 400
    created = admin.post(URL, data, format="json")
    validate(created, "ProviderCatalog")
    assert admin.post(URL, data, format="json").status_code == 409
    profile = ModelProfile.objects.get(service="groq")
    spec = profile_spec(profile)
    assert "credential_env" not in spec
    env = genflow.r_environment(tmp_path, {**spec, "credential_env": "OPENAI_API_KEY"})
    assert env["GROQ_API_KEY"] == "fake-key"
    assert "OPENAI_API_KEY" not in env and "CLAUDE_API_KEY" not in env
    public = admin.get("/api/v1/capabilities")
    assert public.data["models"][0]["available"] and b"GROQ_API_KEY" not in public.content
    settings.RENVIRON.write_text("GROQ_API_KEY=rotated\nGROQ_API_KEY=''\n")
    assert not admin.get("/api/v1/capabilities").data["models"][0]["available"]
    assert admin.post(URL + "/refresh", data, format="json").status_code == 400
    settings.RENVIRON.write_text("GROQ_API_KEY=rotated\n")
    assert genflow.r_environment(tmp_path, spec)["GROQ_API_KEY"] == "rotated"
    result = admin.patch(f"{URL}/{profile.id}", {"enabled": False}, format="json")
    validate(result, "Profile")
    assert not result.data["enabled"] and not result.data["available"]


@pytest.mark.parametrize(
    "service,model,unsupported,key",
    [
        ("gemini", "gemini-transcribe-1", "gemini-transcribe-live-1", "GEMINI_API_KEY"),
        ("openrouter", "google/gemini-3.5-transcribe", "vendor/batch", "OPENROUTER_API_KEY"),
    ],
)
def test_file_transcription_profiles(
    admin, settings, tmp_path, monkeypatch, chat_zip, service, model, unsupported, key
):
    for variable in ("GOOGLE_API_KEY", "GEMINI_API_KEY", "OPENROUTER_API_KEY"):
        monkeypatch.delenv(variable, raising=False)
    settings.RENVIRON.write_text("GEMINI_API_KEY=fake-key\nOPENROUTER_API_KEY=other-fake\n")
    route = {
        "operation": "audio.transcribe",
        "inputs": ["audio"],
        "required": ["audio"],
        "output": "text",
        "transport": service,
    }
    with (tmp_path / f"{service}.csv").open("w", newline="") as file:
        writer = csv.writer(file)
        writer.writerow(["service", "model", "type", "pricing", "description", "routes"])
        writer.writerow([service, model, "STT", "", "", json.dumps([route])])
        writer.writerow(
            [service, unsupported, "STT", "", "", json.dumps([{**route, "transport": None}])]
        )
        writer.writerow([service, "other", "Chat", "", "", "[]"])

    selection = {"service": service, "kind": "audio"}
    result = admin.get(URL + "/models", selection)
    validate(result, "ModelChoices")
    assert not result.data["manual"]
    assert result.data["items"] == [
        {"id": model, "type": "STT", "confirmed": True, "tags": ["audio.transcribe"]}
    ]
    data = {**selection, "name": "Transcrição", "credits_per_unit": 1}
    for invalid in (unsupported, "other"):
        assert admin.post(URL, {**data, "model": invalid}, format="json").status_code == 400
    created = admin.post(URL, {**data, "model": model}, format="json")
    validate(created, "ProviderCatalog")
    spec = profile_spec(ModelProfile.objects.get(service=service, kind="audio"))
    assert spec["model"] == model
    env = genflow.r_environment(tmp_path, spec)
    assert set(env) & {"GOOGLE_API_KEY", "GEMINI_API_KEY", "OPENROUTER_API_KEY"} == {key}
    public = admin.get("/api/v1/capabilities")
    assert public.data["models"][0]["available"] and key.encode() not in public.content

    # Exercise the pinned namespace, conversion and transcript merge. Intercept
    # HTTP only in the test subprocess so the synthetic audio stays local.
    archive = tmp_path / "synthetic.zip"
    archive.write_bytes(chat_zip)
    common = {"library": settings.R_LIBRARY, "chat_key": "synthetic"}
    run_r(
        {
            **common,
            "action": "import",
            "zip_path": str(archive),
            "timezone": "UTC",
            "date_order": "dmy",
        },
        tmp_path / "import",
    )
    common["worker_path"] = str(settings.R_SCRIPT)
    # The worker locates catalog.R next to the configured entrypoint even
    # when a credential lookup happens after the registry cache expires.
    (tmp_path / "catalog.R").symlink_to(settings.R_SCRIPT.with_name("catalog.R"))
    settings.R_SCRIPT = tmp_path / "mock_audio.R"
    settings.R_SCRIPT.symlink_to(Path(__file__).with_name("mock_audio.R").resolve())
    genflow._registry.cache_clear()
    output = run_r(
        {
            **common,
            "action": "audio",
            "ordinals": [5],
            "input_rds": str(tmp_path / "import" / "chat.rds"),
            "profile": spec,
        },
        tmp_path / "audio",
    )
    assert "Transcrição sintética" in output["messages"][4]["enriched"]
    assert "fake" not in (tmp_path / "audio" / "spec.json").read_text()


def test_refresh_uses_genflow_and_preserves_catalog_on_failure(admin, settings, tmp_path, chat_zip):
    seen = []
    calls = []

    class LocalProvider(BaseHTTPRequestHandler):
        def do_GET(self):
            seen.append((self.path, self.headers.get("Authorization")))
            self.send_response(200)
            self.send_header("Content-Type", "application/json")
            self.end_headers()
            self.wfile.write(json.dumps({"data": [{"id": "llama-3.3-test"}]}).encode())

        def do_POST(self):
            body = json.loads(self.rfile.read(int(self.headers["Content-Length"])))
            calls.append((self.path, self.headers.get("Authorization"), body["model"]))
            self.send_response(200)
            self.send_header("Content-Type", "application/json")
            self.end_headers()
            self.wfile.write(
                json.dumps(
                    {
                        "id": "response-test",
                        "object": "chat.completion",
                        "model": body["model"],
                        "choices": [
                            {
                                "index": 0,
                                "finish_reason": "stop",
                                "message": {"role": "assistant", "content": "Local [[MSG-1]]"},
                            }
                        ],
                        "usage": {"prompt_tokens": 5, "completion_tokens": 3, "total_tokens": 8},
                    }
                ).encode()
            )

        def log_message(self, *args):
            pass

    data = {"kind": "analysis", "service": "groq"}
    assert admin.get(URL + "/models", data).data["items"][0]["id"] == "llama-test"
    with HTTPServer(("127.0.0.1", 0), LocalProvider) as server:
        settings.RENVIRON.write_text(
            f"GROQ_API_KEY=fake-key\nGROQ_BASE_URL=http://127.0.0.1:{server.server_port}\n"
        )
        thread = Thread(target=server.serve_forever, daemon=True)
        thread.start()
        try:
            result = admin.post(URL + "/refresh", data, format="json")
            assert result.status_code == 200
            assert not calls
            row = admin.get(URL + "/models", data).data["items"][0]
            assert row["id"] == "llama-3.3-test"
            saved = admin.post(URL, {**data, "name": "Local", "model": row["id"]}, format="json")
            validate(saved, "ProviderCatalog")
            profile = profile_spec(ModelProfile.objects.get(service="groq"))
            archive = tmp_path / "synthetic.zip"
            archive.write_bytes(chat_zip)
            common = {"library": settings.R_LIBRARY, "chat_key": "synthetic"}
            run_r(
                {
                    **common,
                    "action": "import",
                    "zip_path": str(archive),
                    "timezone": "UTC",
                    "date_order": "dmy",
                },
                tmp_path / "import",
            )
            output = run_r(
                {
                    **common,
                    "action": "analysis",
                    "ordinals": [1, 2],
                    "input_rds": str(tmp_path / "import" / "chat.rds"),
                    "profile": profile,
                    "prompt": "Teste local",
                },
                tmp_path / "analysis",
            )
            assert output["text"] == "Local [[MSG-1]]"
            assert len(calls) == 1 and calls[0][0].endswith("/chat/completions")
            assert calls[0][1:] == ("Bearer fake-key", row["id"])
            assert "fake-key" not in (tmp_path / "analysis" / "spec.json").read_text()
        finally:
            server.shutdown()
            thread.join()
    assert seen and all(
        path.endswith("/models") and auth == "Bearer fake-key" for path, auth in seen
    )
    assert AuditEvent.objects.filter(action="admin.models_refreshed", target="groq").count() == 1
    assert admin.get(URL + "/models", data).data["items"][0]["id"] == "llama-3.3-test"
    catalog = tmp_path / "groq.csv"
    content = catalog.read_bytes()
    failed = admin.post(URL + "/refresh", data, format="json")
    assert failed.status_code == 503 and b"fake-key" not in failed.content
    assert catalog.read_bytes() == content
    settings.PROVIDER_MODE = "fixture"
    assert admin.post(URL + "/refresh", data, format="json").status_code == 400


def test_capabilities_follow_local_and_multimodal_models_across_uses(admin, tmp_path):
    (tmp_path / "llamacpp.csv").write_text(
        "service,model,type,pricing,description,features\n"
        "llamacpp,local-one,Chat,,,text.generate|vision|tools\n"
        "llamacpp,local-two,Chat,,,text.generate|text.only\n"
        "llamacpp,legacy,Vision,,,\n"
    )
    route = {
        "operation": "text.generate",
        "inputs": ["add_img", "context_audio", "context_video", "pdf"],
        "required": [],
        "output": "text",
        "transport": "openrouter",
    }
    with (tmp_path / "openrouter.csv").open("w", newline="") as file:
        writer = csv.writer(file)
        writer.writerow(["service", "model", "type", "pricing", "description", "routes"])
        writer.writerow(["openrouter", "local-one", "Chat", "", "", json.dumps([route])])

    def choices(service, kind):
        result = admin.get(URL + "/models", {"service": service, "kind": kind})
        validate(result, "ModelChoices")
        return {item["id"]: item for item in result.data["items"]}

    image = choices("llamacpp", "image")
    assert set(image) == {"local-one", "legacy"}
    assert image["local-one"]["tags"] == ["text.generate", "vision", "tools"]
    assert image["local-one"] == choices("llamacpp", "analysis")["local-one"]
    assert not image["legacy"]["confirmed"] and "vision" not in image["legacy"]["tags"]
    data = {"service": "llamacpp", "kind": "image", "name": "Local", "model": "local-two"}
    assert admin.post(URL, data, format="json").status_code == 400
    assert choices("openrouter", "image")["local-one"]["tags"] == [
        "text.generate",
        "vision",
        "audio.input",
        "video.input",
        "pdf",
    ]
    assert choices("assemblyai", "audio")["default"]["tags"] == ["audio.transcribe"]


def test_full_catalog_distinguishes_declared_capabilities_from_profile_kinds(admin, tmp_path):
    (tmp_path / "fal.csv").write_text(
        "service,model,type,pricing,description,features\n"
        "fal,studio/motion,Video,,private-raw-description,video.generate|video.extend\n"
    )
    (tmp_path / "gemini.csv").write_text(
        "service,model,type,pricing,description,features\ngemini,opaque,Decision,,,decision\n"
    )
    response = admin.get(URL + "/models", {"kind": "catalog", "service": "*"})
    validate(response, "ModelChoices")
    assert not response.data["manual"]
    assert b"private-raw-description" not in response.content
    rows = {(item["service"], item["id"]): item for item in response.data["items"]}
    assert set(rows[("fal", "studio/motion")]["tags"]) == {"video.generate", "video.extend"}
    assert rows[("gemini", "opaque")]["tags"] == ["decision"]
    assert rows[("gemini", "opaque")]["operations"] == []
    only = admin.get(URL + "/models", {"kind": "catalog", "service": "fal"})
    assert only.data["items"] == [rows[("fal", "studio/motion")]]
    for kind in ["analysis", "image", "audio", "catalog"]:
        data = {"kind": kind, "service": "gemini", "model": "opaque", "name": "Decisão"}
        assert admin.post(URL, data, format="json").status_code == 400
    assert not ModelProfile.objects.filter(model="opaque").exists()
    assert (
        admin.post(URL + "/refresh", {"kind": "catalog", "service": "*"}, format="json").status_code
        == 400
    )
