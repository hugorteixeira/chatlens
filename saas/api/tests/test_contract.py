import uuid

import jsonschema
import pytest
from test_pipeline import upload_import

from core.models import ModelProfile, PromptVersion
from core.schema import build_schema


def test_account_contract_uses_password_only():
    schema = build_schema()
    paths = schema["paths"]
    assert not any(path.startswith("/api/v1/auth/mfa/") for path in paths)
    assert "mfa_enabled" not in schema["components"]["schemas"]["User"]["properties"]
    for route, method, fields in [
        ("auth/login", "post", {"email", "password"}),
        ("auth/revoke-sessions", "post", {"password"}),
        ("auth/admin-verify-email", "post", {"password"}),
        ("me/delete", "delete", {"password"}),
    ]:
        body = paths[f"/api/v1/{route}"][method]["requestBody"]
        payload = body["content"]["application/json"]["schema"]
        assert set(payload["properties"]) == set(payload["required"]) == fields


@pytest.mark.django_db(transaction=True)
def test_schema_matches_core_responses_and_restricts_methods(tenant, chat_zip):
    client, _, ws = tenant
    snapshot, conversation_id = upload_import(tenant, chat_zip)
    schema = build_schema()
    for path in [
        "/me",
        "/conversations",
        f"/conversations/{conversation_id}",
        "/messages?snapshot_id=" + str(snapshot.id),
        "/prompts",
        "/contacts",
        "/jobs",
    ]:
        response = client.get("/api/v1" + path)
        assert response.status_code == 200
        route = "/api/v1" + path.split("?")[0].replace(conversation_id, "{pk}")
        data_schema = schema["paths"][route]["get"]["responses"]["200"]["content"][
            "application/json"
        ]["schema"]
        jsonschema.Draft202012Validator(
            {**data_schema, "components": schema["components"]}
        ).validate(response.data)
    assert (
        client.patch("/api/v1/conversations", {"title": "Unexpected"}, format="json").status_code
        == 405
    )
    assert "patch" not in schema["paths"]["/api/v1/conversations"]
    assert (
        client.get("/api/v1/jobs/not-a-uuid").headers["Content-Type"].startswith("application/json")
    )
    assert schema["paths"]["/api/v1/auth/logout"]["post"]["security"]
    assert not schema["paths"]["/api/v1/auth/register"]["post"]["security"]


@pytest.mark.django_db(transaction=True)
def test_hierarchical_synthesis_and_partial_publication(tenant, chat_zip, monkeypatch):
    from core.jobs import claim_job, execute_job
    from core.models import Analysis, Wallet

    client, _, ws = tenant
    snapshot, _ = upload_import(tenant, chat_zip)
    payload = {
        "snapshot_id": str(snapshot.id),
        "profile_id": str(ModelProfile.objects.get(kind="analysis").id),
        "prompt_version_id": str(PromptVersion.objects.filter(prompt__workspace=ws).first().id),
        "period": "day",
        "synthesize": True,
    }
    quote = client.post("/api/v1/analysis-quotes", payload, format="json")
    assert quote.status_code == 201, quote.data
    assert quote.data["units"] == 5
    assert sum(s.get("synthesis", False) for s in quote.data["steps"]) == 2
    assert (
        client.post(
            "/api/v1/analysis-runs",
            {"quote_id": quote.data["id"]},
            format="json",
            HTTP_IDEMPOTENCY_KEY=str(uuid.uuid4()),
        ).status_code
        == 202
    )
    job = claim_job()
    execute_job(job)
    job.refresh_from_db()
    assert job.state == "succeeded", job.error
    analysis = Analysis.objects.get(job=job)
    assert analysis.results[-1]["final_synthesis"]
    assert analysis.results[-1]["citations"]
    assert Wallet.objects.get(workspace=ws).reserved == 0
    # A second run fails on the second call, preserving the first completed result for the user.
    payload["synthesize"] = False
    quote = client.post("/api/v1/analysis-quotes", payload, format="json")
    client.post(
        "/api/v1/analysis-runs",
        {"quote_id": quote.data["id"]},
        format="json",
        HTTP_IDEMPOTENCY_KEY=str(uuid.uuid4()),
    )
    import core.jobs as engine

    real_run = engine.run_r
    calls = 0

    def flaky(*args, **kwargs):
        nonlocal calls
        calls += 1
        if calls == 2:
            raise TimeoutError("Unknown provider outcome")
        return real_run(*args, **kwargs)

    monkeypatch.setattr(engine, "run_r", flaky)
    job = claim_job()
    execute_job(job)
    job.refresh_from_db()
    assert job.state == "needs_review" and job.result["partial"]
    partial = client.get("/api/v1/analyses/" + job.result["analysis_id"])
    assert partial.data["partial"] and len(partial.data["results"]) == 1
    assert Wallet.objects.get(workspace=ws).reserved == 3
