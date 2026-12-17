import base64
import io
import wave
import zipfile

import pytest
from django.conf import settings
from rest_framework.test import APIClient

from core.catalog import seed_catalog, seed_prompts
from core.models import Membership, RuntimeRelease, User, Wallet, Workspace


@pytest.fixture(autouse=True)
def private_settings(settings, tmp_path):
    settings.STORAGE_ROOT = tmp_path / "private"
    settings.STORAGE_ROOT.mkdir()
    settings.DELETION_JOURNAL = tmp_path / "deletion-journal"
    settings.PROVIDER_MODE = "fixture"
    settings.EMAIL_BACKEND = "django.core.mail.backends.locmem.EmailBackend"
    settings.PASSWORD_HASHERS = ["django.contrib.auth.hashers.MD5PasswordHasher"]


@pytest.fixture
def tenant(db):
    user = User.objects.create_user(
        username="alice@example.test",
        email="alice@example.test",
        password="correct horse battery",
        first_name="Alice",
        email_verified=True,
    )
    ws = Workspace.objects.create(name="Workspace de Alice")
    Membership.objects.create(workspace=ws, user=user, role="owner")
    Wallet.objects.create(workspace=ws, available=1000)
    seed_prompts(ws)
    seed_catalog()
    RuntimeRelease.objects.create(
        name="test-runtime", library_path=settings.R_LIBRARY, status="ready", active=True
    )
    client = APIClient()
    client.force_authenticate(user)
    client.credentials(HTTP_X_WORKSPACE_ID=str(ws.id))
    return client, user, ws


@pytest.fixture
def chat_zip():
    text = "\n".join(
        [
            "01/09/2026, 09:00 - Alice: Oi, podemos conversar sobre a proposta?",
            "01/09/2026, 09:05 - Bruno: Sim, quero entender os próximos passos.",
            "01/09/2026, 09:06 - Alice: Podemos revisar juntos amanhã.",
            "02/09/2026, 10:00 - Bruno: IMG-001.png (file attached)",
            "02/09/2026, 10:02 - Alice: PTT-001.wav (file attached)",
            "03/09/2026, 11:00 - Bruno: Combinado. Obrigado pela ajuda!",
        ]
    )
    sound = io.BytesIO()
    with wave.open(sound, "wb") as wav:
        wav.setnchannels(1)
        wav.setsampwidth(2)
        wav.setframerate(8000)
        wav.writeframes(b"\x00\x00" * 8000)
    archive = io.BytesIO()
    with zipfile.ZipFile(archive, "w") as zip_file:
        zip_file.writestr("WhatsApp Chat.txt", text)
        zip_file.writestr(
            "IMG-001.png",
            base64.b64decode(
                "iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAQAAAC1HAwCAAAAC0lEQVR42mP8/x8AAwMCAO+/l1sAAAAASUVORK5CYII="
            ),
        )
        zip_file.writestr("PTT-001.wav", sound.getvalue())
    return archive.getvalue()
