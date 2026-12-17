import uuid

import pytest
from django.core.files.uploadedfile import SimpleUploadedFile

from core.jobs import claim_job, execute_job
from core.models import (
    Analysis,
    Attachment,
    Ledger,
    Message,
    ModelProfile,
    PromptVersion,
    Snapshot,
    Wallet,
)


def upload_import(tenant, chat_zip):
    client, _, ws = tenant
    conversation = client.post(
        "/api/v1/conversations",
        {"title": "Conversa de teste", "purpose": "business"},
        format="json",
    )
    assert conversation.status_code == 200, conversation.data
    upload = client.post(
        "/api/v1/uploads",
        {"file": SimpleUploadedFile("chat.zip", chat_zip, "application/zip")},
        format="multipart",
    )
    assert upload.status_code == 201, upload.data
    client.post(f"/api/v1/uploads/{upload.data['id']}/complete", {}, format="json")
    imported = client.post(
        "/api/v1/imports",
        {"upload_id": upload.data["id"], "conversation_id": conversation.data["id"]},
        format="json",
        HTTP_IDEMPOTENCY_KEY=str(uuid.uuid4()),
    )
    assert imported.status_code == 202, imported.data
    job = claim_job()
    assert job is not None
    execute_job(job)
    job.refresh_from_db()
    assert job.state == "succeeded", job.error
    return Snapshot.objects.get(job=job), conversation.data["id"]


@pytest.mark.django_db(transaction=True)
def test_real_r_import_media_analysis_and_billing(tenant, chat_zip):
    client, _, ws = tenant
    snapshot, conversation_id = upload_import(tenant, chat_zip)
    assert Message.objects.filter(snapshot=snapshot).count() == 6
    assert Attachment.objects.filter(snapshot=snapshot).count() == 2
    assert snapshot.summary["participants"] == ["Alice", "Bruno"]
    profiles = {p.kind: str(p.id) for p in ModelProfile.objects.filter(service="fixture")}
    quote = client.post(
        "/api/v1/processing-quotes",
        {
            "snapshot_id": str(snapshot.id),
            "actions": ["audio", "image"],
            "audio_profile_id": profiles["audio"],
            "image_profile_id": profiles["image"],
        },
        format="json",
    )
    assert quote.status_code == 201, quote.data
    assert quote.data["max_credits"] == 2
    key = str(uuid.uuid4())
    payload = {"quote_id": quote.data["id"]}
    run = client.post("/api/v1/processing-runs", payload, format="json", HTTP_IDEMPOTENCY_KEY=key)
    assert run.status_code == 202, run.data
    repeated = client.post(
        "/api/v1/processing-runs", payload, format="json", HTTP_IDEMPOTENCY_KEY=key
    )
    assert repeated.data == run.data
    assert Ledger.objects.filter(kind="reservation").count() == 1
    job = claim_job()
    execute_job(job)
    job.refresh_from_db()
    assert job.state == "succeeded", job.error
    enriched = Snapshot.objects.get(job=job)
    assert (
        Message.objects.get(snapshot=enriched, ordinal=5).enriched
        != Message.objects.get(snapshot=snapshot, ordinal=5).enriched
    )
    assert Snapshot.objects.count() == 2
    version = PromptVersion.objects.filter(prompt__workspace=ws).first()
    quote = client.post(
        "/api/v1/analysis-quotes",
        {
            "snapshot_id": str(enriched.id),
            "profile_id": profiles["analysis"],
            "prompt_version_id": str(version.id),
            "period": "day",
        },
        format="json",
    )
    assert quote.status_code == 201, quote.data
    assert quote.data["units"] == 3
    response = client.post(
        "/api/v1/analysis-runs",
        {"quote_id": quote.data["id"]},
        format="json",
        HTTP_IDEMPOTENCY_KEY=str(uuid.uuid4()),
    )
    assert response.status_code == 202, response.data
    job = claim_job()
    execute_job(job)
    job.refresh_from_db()
    assert job.state == "succeeded", job.error
    analysis = Analysis.objects.get(job=job)
    assert len(analysis.results) == 3
    assert all(result["citations"] for result in analysis.results)
    assert Wallet.objects.get(workspace=ws).reserved == 0
    assert Ledger.objects.filter(kind="settlement").count() == 2
    assert client.get(f"/api/v1/analyses/{analysis.id}").data["fixture"] is True
    timeline = client.get("/api/v1/timeline", {"snapshot_id": str(enriched.id)})
    assert sum(day["messages"] for day in timeline.data["days"]) == 6
    export = client.get(f"/api/v1/snapshots/{snapshot.id}/export")
    assert len(b"".join(export.streaming_content).splitlines()) == 7
    assert client.get(f"/api/v1/conversations/{conversation_id}").status_code == 200


@pytest.mark.django_db(transaction=True)
def test_idempotency_rejects_parameter_change(tenant):
    client, user, ws = tenant
    from rest_framework.parsers import JSONParser
    from rest_framework.request import Request
    from rest_framework.test import APIRequestFactory

    from core.security import idempotent

    def call(value):
        request = Request(
            APIRequestFactory().post(
                "/", {"value": value}, format="json", HTTP_IDEMPOTENCY_KEY="same"
            ),
            parsers=[JSONParser()],
        )
        request.user = user
        return idempotent(request, ws, "test", lambda: ({"value": value}, 202))

    assert call(1).status_code == 202
    from core.security import Conflict

    with pytest.raises(Conflict):
        call(2)


@pytest.mark.django_db(transaction=True)
def test_pseudonyms_survive_later_media_and_cache_does_not_recharge(tenant, chat_zip):
    client, _, _ = tenant
    snapshot, _ = upload_import(tenant, chat_zip)

    def process(payload):
        quote = client.post("/api/v1/processing-quotes", payload, format="json")
        assert quote.status_code == 201, quote.data
        response = client.post(
            "/api/v1/processing-runs",
            {"quote_id": quote.data["id"]},
            format="json",
            HTTP_IDEMPOTENCY_KEY=str(uuid.uuid4()),
        )
        assert response.status_code == 202
        job = claim_job()
        execute_job(job)
        job.refresh_from_db()
        assert job.state == "succeeded", job.error
        return Snapshot.objects.get(job=job)

    pseudo = process({"snapshot_id": str(snapshot.id), "actions": ["pseudonymize"]})
    assert pseudo.pseudonymized
    profiles = {p.kind: str(p.id) for p in ModelProfile.objects.all()}
    media = process(
        {
            "snapshot_id": str(pseudo.id),
            "actions": ["audio", "image"],
            "audio_profile_id": profiles["audio"],
            "image_profile_id": profiles["image"],
        }
    )
    assert media.pseudonymized
    assert set(media.summary["participants"]).isdisjoint({"Alice", "Bruno"})
    existing = client.post(
        "/api/v1/processing-quotes",
        {
            "snapshot_id": str(media.id),
            "actions": ["audio", "image"],
            "audio_profile_id": profiles["audio"],
            "image_profile_id": profiles["image"],
        },
        format="json",
    )
    assert existing.status_code == 400
    assert Snapshot.objects.filter(conversation=snapshot.conversation).count() == 3
    assert all(a.versions for a in Attachment.objects.filter(snapshot=media))
