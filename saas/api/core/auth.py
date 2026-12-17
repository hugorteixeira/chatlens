import hashlib
import secrets
from datetime import timedelta

from django.conf import settings
from django.contrib.auth import authenticate, login, logout, password_validation
from django.core.mail import send_mail
from django.core.validators import validate_email
from django.db import transaction
from django.middleware.csrf import get_token
from django.utils import timezone
from django.views.decorators.csrf import csrf_protect
from rest_framework.exceptions import PermissionDenied, ValidationError

from .models import AccessToken, Membership, User, Wallet, Workspace
from .security import audit, endpoint, rate_limit, string


def user_data(user):
    return {
        "id": str(user.id),
        "name": user.first_name,
        "email": user.email,
        "email_verified": user.email_verified,
        "platform_admin": user.platform_admin,
    }


def send_token(user, purpose):
    raw = secrets.token_urlsafe(40)
    AccessToken.objects.create(
        user=user,
        digest=hashlib.sha256(raw.encode()).hexdigest(),
        purpose=purpose,
        expires_at=timezone.now() + timedelta(hours=1 if purpose == "reset" else 24),
    )
    path = "reset-password" if purpose == "reset" else "verify-email"
    send_mail(
        "Chatlens · " + ("Redefinir senha" if purpose == "reset" else "Confirmar e-mail"),
        f"Abra este link para continuar: {settings.PUBLIC_URL}/{path}?token={raw}\nSe você não solicitou, ignore esta mensagem.",
        settings.DEFAULT_FROM_EMAIL,
        [user.email],
    )


@endpoint(["GET"], public=True)
def csrf(request):
    return {"csrf_token": get_token(request)}


@csrf_protect
@endpoint(["POST"], public=True)
def register(request):
    rate_limit(request, "register", 8, 3600)
    email = string(request.data, "email", maximum=254).lower()
    validate_email(email)
    name = string(request.data, "name", maximum=100)
    password = string(request.data, "password", maximum=256)
    purpose = string(
        request.data, "purpose", default="both", choices=["personal", "business", "both"]
    )
    user = User(username=email, email=email, first_name=name)
    password_validation.validate_password(password, user)
    if User.objects.filter(email=email).exists():
        raise ValidationError(
            {"email": "Não foi possível cadastrar este e-mail. Tente entrar ou recuperar a senha."}
        )
    with transaction.atomic():
        user.set_password(password)
        user.save()
        workspace = Workspace.objects.create(name=Workspace.DEFAULT_NAME, purpose=purpose)
        Membership.objects.create(workspace=workspace, user=user, role="owner")
        Wallet.objects.create(workspace=workspace)
        from .billing import credit
        from .catalog import seed_prompts

        credit(workspace, 100, f"welcome:{workspace.id}", "welcome")
        seed_prompts(workspace)
        audit(request, "account.registered", user.id)
    send_token(user, "verify")
    login(request, user)
    return {"user": user_data(user), "workspace_id": str(workspace.id)}


@csrf_protect
@endpoint(["POST"], public=True)
def sign_in(request):
    rate_limit(request, "login", 20, 300)
    email = string(request.data, "email", maximum=254).lower()
    user = authenticate(
        request, username=email, password=string(request.data, "password", maximum=256)
    )
    if not user:
        raise PermissionDenied("E-mail ou senha inválidos.")
    login(request, user)
    audit(request, "account.login", user.id)
    return {"user": user_data(user)}


@endpoint(["POST"])
def sign_out(request):
    logout(request)
    return {"ok": True}


@csrf_protect
@endpoint(["POST"], public=True)
def password_reset(request):
    rate_limit(request, "password-reset", 5, 900)
    email = string(request.data, "email", maximum=254).lower()
    user = User.objects.filter(email=email, is_active=True).first()
    if user:
        send_token(user, "reset")
    return {"message": "Se a conta existir, você receberá um link por e-mail."}


@csrf_protect
@endpoint(["POST"], public=True)
def consume_token(request, purpose):
    rate_limit(request, "token", 20, 300)
    raw = string(request.data, "token", maximum=200)
    with transaction.atomic():
        token = (
            AccessToken.objects.select_for_update()
            .select_related("user")
            .filter(
                digest=hashlib.sha256(raw.encode()).hexdigest(),
                purpose=purpose,
                used_at=None,
                expires_at__gt=timezone.now(),
            )
            .first()
        )
        if not token:
            raise ValidationError({"token": "Link inválido ou expirado."})
        if purpose == "verify":
            token.user.email_verified = True
            token.user.save(update_fields=["email_verified"])
        else:
            password = string(request.data, "password", maximum=256)
            password_validation.validate_password(password, token.user)
            token.user.set_password(password)
            token.user.save(update_fields=["password"])
        AccessToken.objects.filter(user=token.user, purpose=purpose, used_at=None).update(
            used_at=timezone.now()
        )
    return {"ok": True}


@endpoint(["POST"])
def resend(request):
    rate_limit(request, "resend", 3, 900)
    if not request.user.email_verified:
        send_token(request.user, "verify")
    return {"ok": True}


@endpoint(["GET", "PATCH"])
def me(request):
    if request.method == "PATCH":
        request.user.first_name = string(request.data, "name", maximum=100)
        request.user.save(update_fields=["first_name"])
    memberships = Membership.objects.filter(
        user=request.user, workspace__deleted_at=None
    ).select_related("workspace")
    return {
        "user": user_data(request.user),
        "workspaces": [
            {
                "id": str(m.workspace_id),
                "name": m.workspace.display_name,
                "purpose": m.workspace.purpose,
                "role": m.role,
                "timezone": m.workspace.timezone,
            }
            for m in memberships
        ],
        "admin_access": request.user.platform_admin,
    }
