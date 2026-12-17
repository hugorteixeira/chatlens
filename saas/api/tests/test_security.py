import zipfile

import pytest
from django.core import mail
from rest_framework.exceptions import ValidationError
from rest_framework.test import APIClient

from core.models import Contact, Membership, User, Workspace
from core.storage import validate_archive


@pytest.mark.django_db
def test_signup_csrf_email_verification_login_and_logout():
    client = APIClient(enforce_csrf_checks=True)
    payload = {
        "name": "Visitante",
        "email": "visitor@example.test",
        "password": "My passphrase 298743",
        "purpose": "both",
    }
    assert client.post("/api/v1/auth/register", payload, format="json").status_code == 403
    token = client.get("/api/v1/auth/csrf").data["csrf_token"]
    response = client.post("/api/v1/auth/register", payload, format="json", HTTP_X_CSRFTOKEN=token)
    assert response.status_code == 200, response.data
    assert client.get("/api/v1/me").data["workspaces"][0]["name"] == "Meu workspace"
    assert len(mail.outbox) == 1
    user = User.objects.get(email=payload["email"])
    assert not user.email_verified
    import re

    verification = re.search(r"token=([\w-]+)", mail.outbox[0].body).group(1)
    csrf = client.get("/api/v1/auth/csrf").data["csrf_token"]
    assert (
        client.post(
            "/api/v1/auth/verify-email",
            {"token": verification},
            format="json",
            HTTP_X_CSRFTOKEN=csrf,
        ).status_code
        == 200
    )
    assert (
        client.post(
            "/api/v1/auth/verify-email",
            {"token": verification},
            format="json",
            HTTP_X_CSRFTOKEN=csrf,
        ).status_code
        == 400
    )
    assert client.get("/api/v1/me").data["user"]["email_verified"]
    assert (
        client.post("/api/v1/auth/logout", {}, format="json", HTTP_X_CSRFTOKEN=csrf).status_code
        == 200
    )
    assert client.get("/api/v1/me").status_code == 403


@pytest.mark.django_db
def test_legacy_workspace_label_preserves_custom_names(tenant):
    from core.billing import credit

    client, _, workspace = tenant
    workspace.name = "Meu espaço"
    workspace.save(update_fields=["name"])
    settings = f"/api/v1/workspaces/{workspace.id}/settings"
    assert client.get(settings).data["name"] == "Meu espaço"
    credit(workspace, 100, f"welcome:{workspace.id}", "welcome")
    assert client.get("/api/v1/me").data["workspaces"][0]["name"] == "Meu workspace"
    assert client.get(settings).data["name"] == "Meu workspace"
    workspace.refresh_from_db()
    assert workspace.name == "Meu espaço"
    for name in ("Projeto de Alice", "Meu espaço"):
        assert client.patch(settings, {"name": name}, format="json").data["name"] == name
        assert client.get("/api/v1/me").data["workspaces"][0]["name"] == name


@pytest.mark.django_db
def test_workspace_isolation_and_viewer_permissions(tenant):
    client, _, own = tenant
    foreign = Workspace.objects.create(name="Foreign")
    contact = Contact.objects.create(workspace=foreign, name="Private")
    assert client.get(f"/api/v1/contacts/{contact.id}").status_code == 404
    assert (
        client.patch(
            f"/api/v1/contacts/{contact.id}", {"name": "stolen"}, format="json"
        ).status_code
        == 404
    )
    client.credentials(HTTP_X_WORKSPACE_ID=str(foreign.id))
    assert client.get("/api/v1/contacts").status_code == 404
    viewer = User.objects.create_user(username="viewer", email="viewer@example.test")
    Membership.objects.create(user=viewer, workspace=own, role="viewer")
    client.force_authenticate(viewer)
    client.credentials(HTTP_X_WORKSPACE_ID=str(own.id))
    assert client.get("/api/v1/contacts").status_code == 200
    assert client.post("/api/v1/contacts", {"name": "new"}, format="json").status_code == 403
    assert client.post("/api/v1/analysis-quotes", {}, format="json").status_code == 403
    assert client.get("/api/v1/admin/accounts").status_code == 403


@pytest.mark.django_db
def test_password_login_grants_admin_access_only_while_authorized(tenant):
    _, user, _ = tenant
    client = APIClient(enforce_csrf_checks=True)
    csrf = client.get("/api/v1/auth/csrf").data["csrf_token"]
    client.credentials(HTTP_X_CSRFTOKEN=csrf)
    payload = {"email": user.email, "password": "correct horse battery"}
    assert client.get("/api/v1/admin/accounts").status_code == 403
    user.platform_admin = True
    user.save(update_fields=["platform_admin"])
    login = "/api/v1/auth/login"
    assert client.post(login, {**payload, "password": "wrong"}, format="json").status_code == 403
    response = client.post(login, payload, format="json")
    assert response.status_code == 200, response.data
    assert "mfa_enabled" not in response.data["user"]
    assert client.get("/api/v1/me").data["admin_access"] is True
    assert client.get("/api/v1/admin/accounts").status_code == 200
    user.platform_admin = False
    user.save(update_fields=["platform_admin"])
    assert client.get("/api/v1/me").data["admin_access"] is False
    assert client.get("/api/v1/admin/accounts").status_code == 403


@pytest.mark.django_db
def test_admin_panel_does_not_bypass_workspace_membership(tenant):
    client, user, _ = tenant
    user.platform_admin = True
    user.save(update_fields=["platform_admin"])
    foreign = Workspace.objects.create(name="Foreign")
    client.credentials(HTTP_X_WORKSPACE_ID=str(foreign.id))
    assert client.get("/api/v1/conversations").status_code == 404


@pytest.mark.django_db
def test_password_confirmation_revokes_only_other_sessions(tenant):
    _, user, _ = tenant
    current, other = APIClient(), APIClient()
    for client in (current, other):
        client.force_login(user)
    path = "/api/v1/auth/revoke-sessions"
    assert current.post(path, {"password": "wrong"}, format="json").status_code == 403
    assert other.get("/api/v1/me").status_code == 200
    response = current.post(path, {"password": "correct horse battery"}, format="json")
    assert response.status_code == 200, response.data
    assert current.get("/api/v1/me").status_code == 200
    assert other.get("/api/v1/me").status_code == 403


@pytest.mark.parametrize("name", ["../escape.txt", "/absolute.txt", "C:/windows.txt", "a\\b.txt"])
def test_archive_rejects_unsafe_paths(tmp_path, name):
    path = tmp_path / "bad.zip"
    with zipfile.ZipFile(path, "w") as archive:
        archive.writestr(name, "01/01/2026, 09:00 - User: hello")
    with pytest.raises(ValidationError):
        validate_archive(path)


def test_archive_rejects_symlink_duplicate_and_bomb(tmp_path):
    path = tmp_path / "bad.zip"
    with zipfile.ZipFile(path, "w") as archive:
        info = zipfile.ZipInfo("link")
        info.create_system = 3
        info.external_attr = 0o120777 << 16
        archive.writestr(info, "../elsewhere")
    with pytest.raises(ValidationError):
        validate_archive(path)
    with zipfile.ZipFile(path, "w", zipfile.ZIP_DEFLATED) as archive:
        archive.writestr("huge.txt", b"A" * (2 * 1024 * 1024))
    with pytest.raises(ValidationError):
        validate_archive(path)


@pytest.mark.django_db
def test_invalid_ids_and_payloads_never_return_tracebacks(tenant):
    client, _, _ = tenant
    response = client.post(
        "/api/v1/analysis-quotes", {"snapshot_id": "../../etc/passwd"}, format="json"
    )
    assert response.status_code == 404
    assert "error" in response.data
    assert "Traceback" not in str(response.data)


def test_ambient_database_url_is_not_the_chatlens_connection():
    import os
    from urllib.parse import urlparse

    from django.conf import settings

    expected = urlparse(
        os.environ.get("CHATLENS_DATABASE_URL", "postgresql://localhost:55439/chatlens")
    )
    assert int(settings.DATABASES["default"]["PORT"]) == (expected.port or 5432)


@pytest.mark.django_db
def test_registration_throttle_returns_remaining_wait_and_expires(settings, monkeypatch):
    from datetime import timedelta

    from django.utils import timezone

    settings.DEBUG = False
    settings.PROVIDER_MODE = "live"
    settings.TRUST_PROXY = False
    start = timezone.now()
    current = [start]
    monkeypatch.setattr("core.security.timezone.now", lambda: current[0])
    client = APIClient(enforce_csrf_checks=True)
    csrf = client.get("/api/v1/auth/csrf").data["csrf_token"]
    client.credentials(HTTP_X_CSRFTOKEN=csrf)
    # Invalid attempts also consume the allowance; no test accounts need to be created.
    for _ in range(8):
        assert client.post("/api/v1/auth/register", {}, format="json").status_code == 400
    current[0] = start + timedelta(seconds=117)
    blocked = client.post("/api/v1/auth/register", {}, format="json")
    assert blocked.status_code == 429
    assert blocked["Retry-After"] == "3483"
    assert "3483" in blocked.data["error"]["message"]
    current[0] += timedelta(seconds=10)
    blocked = client.post("/api/v1/auth/register", {}, format="json")
    assert blocked["Retry-After"] == "3473"  # Retrying must not extend the window.
    current[0] = start + timedelta(seconds=3600)
    assert client.post("/api/v1/auth/register", {}, format="json").status_code == 400


@pytest.mark.django_db
@pytest.mark.parametrize(
    ("debug", "mode", "peer", "forwarded", "relaxed"),
    [
        (True, "fixture", "127.0.0.1", "", True),
        (True, "fixture", "::1", "", True),
        (False, "fixture", "127.0.0.1", "", False),
        (True, "live", "127.0.0.1", "", False),
        (True, "fixture", "198.51.100.20", "", False),
        (True, "fixture", "127.0.0.1", "198.51.100.20", False),
    ],
)
def test_fixture_registration_is_isolated_bounded_and_loopback_only(
    settings, debug, mode, peer, forwarded, relaxed
):
    import hashlib
    from datetime import timedelta

    from django.utils import timezone

    from core.models import RateBucket

    settings.DEBUG = debug
    settings.PROVIDER_MODE = mode
    settings.TRUST_PROXY = bool(forwarded)
    settings.TRUSTED_PROXY_IPS = ["127.0.0.1", "::1"]
    actor = forwarded or peer
    live_key = hashlib.sha256(f"register:{actor}".encode()).hexdigest()
    live = RateBucket.objects.create(
        key=live_key, count=8, expires_at=timezone.now() + timedelta(hours=1)
    )
    client = APIClient(enforce_csrf_checks=True)
    csrf = client.get("/api/v1/auth/csrf").data["csrf_token"]
    client.credentials(HTTP_X_CSRFTOKEN=csrf, REMOTE_ADDR=peer, HTTP_X_FORWARDED_FOR=forwarded)
    response = client.post("/api/v1/auth/register", {}, format="json")
    assert response.status_code == (400 if relaxed else 429)
    if relaxed:
        live.refresh_from_db()
        assert live.count == 8
        local = RateBucket.objects.exclude(pk=live.pk).get()
        assert local.count == 1
        assert 0 < (local.expires_at - timezone.now()).total_seconds() <= 60
        local.count = 100
        local.save(update_fields=["count"])
        blocked = client.post("/api/v1/auth/register", {}, format="json")
        assert blocked.status_code == 429
        assert 0 < int(blocked["Retry-After"]) <= 60
        settings.PROVIDER_MODE = "live"
        assert client.post("/api/v1/auth/register", {}, format="json").status_code == 429
    else:
        assert RateBucket.objects.count() == 1


@pytest.mark.django_db
def test_platform_admin_can_self_verify_email_but_regular_user_cannot(tenant):
    client, user, _ = tenant
    user.email_verified = False
    user.save(update_fields=["email_verified"])
    wrong = client.post("/api/v1/auth/admin-verify-email", {"password": "x"}, format="json")
    assert wrong.status_code == 403
    ok_payload = {"password": "correct horse battery"}
    denied = client.post("/api/v1/auth/admin-verify-email", ok_payload, format="json")
    assert denied.status_code == 403
    user.refresh_from_db()
    assert not user.email_verified
    user.platform_admin = True
    user.save(update_fields=["platform_admin"])
    assert (
        client.post("/api/v1/auth/admin-verify-email", {"password": "x"}, format="json").status_code
        == 403
    )
    allowed = client.post("/api/v1/auth/admin-verify-email", ok_payload, format="json")
    assert allowed.status_code == 200, allowed.data
    user.refresh_from_db()
    assert user.email_verified
