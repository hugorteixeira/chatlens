import uuid

import jsonschema
import pytest
from test_pipeline import upload_import

from core.jobs import claim_job, execute_job
from core.models import Analysis, Contact, ModelProfile, PromptVersion, Quote, Workspace
from core.schema import build_schema


@pytest.mark.django_db(transaction=True)
def test_contacts_conversations_linkage_and_filters(tenant):
    client, _, ws = tenant
    aurora = client.post(
        "/api/v1/contacts",
        {
            "name": "Cliente Aurora",
            "kind": "client",
            "notes": "Conta corporativa em renovação anual.",
        },
        format="json",
    )
    assert aurora.status_code == 200, aurora.data
    assert aurora.data["conversation_count"] == 0
    assert aurora.data["conversations"] == []

    bruno = client.post(
        "/api/v1/contacts",
        {"name": "Bruno Primo", "kind": "family", "notes": "Grupo da viagem."},
        format="json",
    )
    assert bruno.status_code == 200, bruno.data

    linked = client.post(
        "/api/v1/conversations",
        {
            "title": "Projeto Aurora",
            "purpose": "business",
            "contact_id": aurora.data["id"],
        },
        format="json",
    )
    assert linked.status_code == 200, linked.data
    assert linked.data["contact_id"] == aurora.data["id"]
    assert linked.data["contact"]["name"] == "Cliente Aurora"
    assert linked.data["contact"]["kind"] == "client"

    unlinked = client.post(
        "/api/v1/conversations",
        {"title": "Conversa solta", "purpose": "personal"},
        format="json",
    )
    assert unlinked.status_code == 200, unlinked.data
    assert unlinked.data["contact"] is None

    # Soft-deleted conversations must not count on the contact.
    deleted = client.post(
        "/api/v1/conversations",
        {
            "title": "Temporária",
            "purpose": "business",
            "contact_id": aurora.data["id"],
        },
        format="json",
    )
    assert client.delete(f"/api/v1/conversations/{deleted.data['id']}").status_code == 204

    contacts_list = client.get("/api/v1/contacts")
    assert contacts_list.status_code == 200
    by_id = {c["id"]: c for c in contacts_list.data["items"]}
    assert by_id[aurora.data["id"]]["conversation_count"] == 1
    assert [c["title"] for c in by_id[aurora.data["id"]]["conversations"]] == ["Projeto Aurora"]
    assert by_id[bruno.data["id"]]["conversation_count"] == 0

    # Contact search (by name and by notes) and kind filter.
    assert len(client.get("/api/v1/contacts?kind=client").data["items"]) == 1
    assert len(client.get("/api/v1/contacts?search=renovação").data["items"]) == 1
    assert len(client.get("/api/v1/contacts?search=Bruno").data["items"]) == 1

    # Conversation filters: contact_id, contact_id=none, and search matching contact name.
    only_aurora = client.get(f"/api/v1/conversations?contact_id={aurora.data['id']}")
    assert [c["id"] for c in only_aurora.data["items"]] == [linked.data["id"]]
    only_none = client.get("/api/v1/conversations?contact_id=none")
    assert [c["id"] for c in only_none.data["items"]] == [unlinked.data["id"]]
    by_contact_name = client.get("/api/v1/conversations?search=Cliente%20Aurora")
    assert [c["id"] for c in by_contact_name.data["items"]] == [linked.data["id"]]

    # PATCH omitting contact_id preserves existing link; PATCH with empty string clears it.
    renamed = client.patch(
        f"/api/v1/conversations/{linked.data['id']}",
        {"title": "Projeto Aurora 2026", "purpose": "business"},
        format="json",
    )
    assert renamed.status_code == 200
    assert renamed.data["contact_id"] == aurora.data["id"]

    cleared = client.patch(
        f"/api/v1/conversations/{linked.data['id']}",
        {"title": "Projeto Aurora 2026", "purpose": "business", "contact_id": ""},
        format="json",
    )
    assert cleared.status_code == 200
    assert cleared.data["contact_id"] is None
    assert cleared.data["contact"] is None

    # Workspace isolation: cannot link or filter by a foreign workspace's contact.
    foreign_ws = Workspace.objects.create(name="Outro workspace")
    foreign_contact = Contact.objects.create(workspace=foreign_ws, name="Sigiloso")
    assert (
        client.post(
            "/api/v1/conversations",
            {"title": "Tentativa", "contact_id": str(foreign_contact.id)},
            format="json",
        ).status_code
        == 404
    )
    assert client.get(f"/api/v1/conversations?contact_id={foreign_contact.id}").data["items"] == []

    # Validate OpenAPI contract on contacts and conversations responses.
    schema = build_schema()
    for path, route in [
        ("/api/v1/contacts", "/api/v1/contacts"),
        (f"/api/v1/contacts/{aurora.data['id']}", "/api/v1/contacts/{pk}"),
        ("/api/v1/conversations", "/api/v1/conversations"),
        (f"/api/v1/conversations/{linked.data['id']}", "/api/v1/conversations/{pk}"),
    ]:
        res = client.get(path)
        assert res.status_code == 200
        data_schema = schema["paths"][route]["get"]["responses"]["200"]["content"][
            "application/json"
        ]["schema"]
        jsonschema.Draft202012Validator(
            {**data_schema, "components": schema["components"]}
        ).validate(res.data)


@pytest.mark.django_db(transaction=True)
def test_analysis_with_contact_context_injection_and_snapshot_immutability(
    tenant, chat_zip, monkeypatch
):
    client, _, ws = tenant
    snapshot, conversation_id = upload_import(tenant, chat_zip)
    contact = client.post(
        "/api/v1/contacts",
        {
            "name": "Cliente Aurora",
            "kind": "client",
            "notes": "Negociação de contrato enterprise com prazo em outubro.",
        },
        format="json",
    ).data
    assert (
        client.patch(
            f"/api/v1/conversations/{conversation_id}",
            {"title": "Projeto Aurora", "purpose": "business", "contact_id": contact["id"]},
            format="json",
        ).status_code
        == 200
    )

    profile = ModelProfile.objects.get(kind="analysis", service="fixture")
    version = PromptVersion.objects.filter(prompt__workspace=ws).first()
    quote_res = client.post(
        "/api/v1/analysis-quotes",
        {
            "snapshot_id": str(snapshot.id),
            "profile_id": str(profile.id),
            "prompt_version_id": str(version.id),
            "period": "day",
            "synthesize": True,
            "include_contact_context": True,
        },
        format="json",
    )
    assert quote_res.status_code == 201, quote_res.data
    assert quote_res.data["contact_context"]["name"] == "Cliente Aurora"
    assert quote_res.data["contact_context"]["kind"] == "client"
    assert "contrato enterprise" in quote_res.data["contact_context"]["notes"]

    quote = Quote.objects.get(pk=quote_res.data["id"])
    assert quote.payload["include_contact_context"] is True
    for step in quote.payload["steps"]:
        assert "Cliente Aurora" in step["prompt"]
        assert "Tipo: Cliente" in step["prompt"]
        assert "Negociação de contrato enterprise com prazo em outubro." in step["prompt"]

    # Spy on run_r to confirm the worker receives the prompt with contact context.
    import core.jobs as engine

    real_run_r = engine.run_r
    seen_prompts = []

    def spy_run_r(spec, directory, job=None):
        seen_prompts.append(spec["prompt"])
        return real_run_r(spec, directory, job)

    monkeypatch.setattr(engine, "run_r", spy_run_r)
    run_res = client.post(
        "/api/v1/analysis-runs",
        {"quote_id": quote_res.data["id"]},
        format="json",
        HTTP_IDEMPOTENCY_KEY=str(uuid.uuid4()),
    )
    assert run_res.status_code == 202, run_res.data
    job = claim_job()
    execute_job(job)
    job.refresh_from_db()
    assert job.state == "succeeded", job.error
    assert len(seen_prompts) == len(quote.payload["steps"])
    assert all("Cliente Aurora" in prompt for prompt in seen_prompts)

    analysis = Analysis.objects.get(job=job)
    list_res = client.get(f"/api/v1/analyses?contact_id={contact['id']}")
    assert list_res.status_code == 200
    assert len(list_res.data["items"]) == 1
    assert list_res.data["items"][0]["used_contact_context"] is True
    assert list_res.data["items"][0]["contact"]["name"] == "Cliente Aurora"
    assert client.get("/api/v1/analyses?contact_id=none").data["items"] == []

    # Validate Analysis schema on both list and detail endpoints.
    schema = build_schema()
    detail_res = client.get(f"/api/v1/analyses/{analysis.id}")
    assert detail_res.status_code == 200
    for data, route in [
        (list_res.data, "/api/v1/analyses"),
        (detail_res.data, "/api/v1/analyses/{pk}"),
    ]:
        data_schema = schema["paths"][route]["get"]["responses"]["200"]["content"][
            "application/json"
        ]["schema"]
        jsonschema.Draft202012Validator(
            {**data_schema, "components": schema["components"]}
        ).validate(data)

    # Editing or deleting the contact must preserve the immutable context snapshot on the analysis.
    assert (
        client.patch(
            f"/api/v1/contacts/{contact['id']}",
            {"name": "Aurora Renomeada", "kind": "company", "notes": "Notas novas"},
            format="json",
        ).status_code
        == 200
    )
    assert client.delete(f"/api/v1/contacts/{contact['id']}").status_code == 204

    after_delete = client.get(f"/api/v1/analyses/{analysis.id}")
    assert after_delete.status_code == 200
    assert after_delete.data["contact"] is None
    assert after_delete.data["used_contact_context"] is True
    assert after_delete.data["contact_context"]["name"] == "Cliente Aurora"
    assert (
        after_delete.data["contact_context"]["notes"]
        == "Negociação de contrato enterprise com prazo em outubro."
    )


@pytest.mark.django_db(transaction=True)
def test_analysis_contact_context_validation_and_opt_out(tenant, chat_zip):
    client, _, ws = tenant
    snapshot, conversation_id = upload_import(tenant, chat_zip)
    profile = ModelProfile.objects.get(kind="analysis", service="fixture")
    version = PromptVersion.objects.filter(prompt__workspace=ws).first()
    base = {
        "snapshot_id": str(snapshot.id),
        "profile_id": str(profile.id),
        "prompt_version_id": str(version.id),
        "period": "all",
    }

    # Rejects include_contact_context=True when no contact is linked.
    missing = client.post(
        "/api/v1/analysis-quotes",
        {**base, "include_contact_context": True},
        format="json",
    )
    assert missing.status_code == 400

    # Rejects non-boolean values.
    invalid = client.post(
        "/api/v1/analysis-quotes",
        {**base, "include_contact_context": "sim"},
        format="json",
    )
    assert invalid.status_code == 400

    # When linked, opt-out (False) keeps contact out of the prompt.
    contact = client.post(
        "/api/v1/contacts",
        {"name": "Contato Opcional", "kind": "partner", "notes": "Nota privada."},
        format="json",
    ).data
    client.patch(
        f"/api/v1/conversations/{conversation_id}",
        {"title": "Conversa", "purpose": "personal", "contact_id": contact["id"]},
        format="json",
    )
    opt_out = client.post(
        "/api/v1/analysis-quotes",
        {**base, "include_contact_context": False},
        format="json",
    )
    assert opt_out.status_code == 201, opt_out.data
    assert opt_out.data["contact_context"] is None
    quote = Quote.objects.get(pk=opt_out.data["id"])
    assert quote.payload["include_contact_context"] is False
    assert all("Contato Opcional" not in step["prompt"] for step in quote.payload["steps"])

    # Context window budget includes contact notes length.
    tight_profile = ModelProfile.objects.create(
        name="Tiny",
        kind="analysis",
        service="fixture",
        model="tiny",
        credits_per_unit=1,
        context_chars=6500,
        enabled=True,
    )
    client.patch(
        f"/api/v1/contacts/{contact['id']}",
        {"name": "Contato Grande", "kind": "client", "notes": "x" * 2000},
        format="json",
    )
    overflow = client.post(
        "/api/v1/analysis-quotes",
        {**base, "profile_id": str(tight_profile.id), "include_contact_context": True},
        format="json",
    )
    assert overflow.status_code == 400
