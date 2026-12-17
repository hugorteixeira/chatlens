import json

import pytest
from test_pipeline import upload_import

from core.models import Conversation, Membership, Message, Quote, Snapshot, User, Workspace
from core.privacy import reapply_journal
from core.retention import purge_deleted
from core.storage import path_for


@pytest.mark.django_db(transaction=True)
def test_account_export_delete_and_old_backup_replay(tenant, chat_zip, settings):
    client, user, ws = tenant
    snapshot, conversation_id = upload_import(tenant, chat_zip)
    export = client.get("/api/v1/me/export")
    records = [json.loads(row) for row in b"".join(export.streaming_content).splitlines()]
    assert len([r for r in records if r["type"] == "message"]) == 6
    original = client.get(f"/api/v1/imports/{snapshot.source_import_id}/download")
    assert b"".join(original.streaming_content) == chat_zip
    assert (
        client.delete("/api/v1/me/delete", {"password": "wrong"}, format="json").status_code == 403
    )
    result = client.delete(
        "/api/v1/me/delete", {"password": "correct horse battery"}, format="json"
    )
    assert result.status_code == 204, result.data
    user.refresh_from_db()
    assert not user.is_active and not user.first_name and user.email.endswith("@invalid.local")
    assert not Membership.objects.filter(user=user).exists()
    purge_deleted()
    assert not Snapshot.objects.filter(id=snapshot.id).exists()
    assert not path_for(str(ws.id)).exists()
    assert all(not q.payload for q in Quote.objects.filter(workspace=ws))
    # Simulate stale rows coming back from a backup; the external journal remains current.
    Workspace.objects.filter(id=ws.id).update(deleted_at=None)
    Conversation.objects.create(id=conversation_id, workspace=ws, title="Must never reappear")
    User.objects.filter(id=user.id).update(is_active=True, first_name="Old restored name")
    Membership.objects.create(user=user, workspace=ws, role="owner")
    reapply_journal()
    purge_deleted()
    assert not Conversation.objects.filter(id=conversation_id).exists()
    assert not User.objects.get(id=user.id).is_active
    assert not Message.objects.filter(workspace=ws).exists()


@pytest.mark.django_db(transaction=True)
def test_account_export_excludes_deleted_conversations_and_other_tenants(tenant, chat_zip):
    client, user, ws = tenant
    _, cid = upload_import(tenant, chat_zip)
    other = Workspace.objects.create(name="foreign")
    Conversation.objects.create(workspace=other, title="foreign secret")
    assert client.delete(f"/api/v1/conversations/{cid}").status_code == 204
    records = b"".join(client.get("/api/v1/me/export").streaming_content)
    assert b'"type": "message"' not in records
    assert b"foreign secret" not in records
