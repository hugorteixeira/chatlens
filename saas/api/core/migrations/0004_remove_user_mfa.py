from django.contrib.sessions.backends.db import SessionStore
from django.db import migrations


def clear_enrollment_data(apps, schema_editor):
    sessions = apps.get_model("sessions", "Session").objects.using(schema_editor.connection.alias)
    store = SessionStore()
    for session in sessions.iterator():
        data = store.decode(session.session_data)
        if "mfa_pending" in data or "mfa_verified" in data:
            data.pop("mfa_pending", None)
            data.pop("mfa_verified", None)
            sessions.filter(pk=session.pk, session_data=session.session_data).update(
                session_data=store.encode(data)
            )


class Migration(migrations.Migration):
    dependencies = [
        ("core", "0003_wallet_checkout_key_wallet_checkout_payload"),
        ("sessions", "0001_initial"),
    ]

    operations = [
        migrations.RunPython(clear_enrollment_data, migrations.RunPython.noop),
        migrations.RemoveField(model_name="user", name="mfa_enabled"),
        migrations.RemoveField(model_name="user", name="mfa_secret"),
    ]
