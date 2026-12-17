from django.conf import settings
from django.db import transaction
from rest_framework.exceptions import ValidationError

from .models import Ledger, Wallet


def movement(workspace, key, kind, available_delta, reserved_delta=0, job=None, details=None):
    with transaction.atomic():
        wallet = Wallet.objects.select_for_update().get(workspace=workspace)
        if Ledger.objects.filter(key=key).exists():
            return wallet
        if wallet.available + available_delta < 0 or wallet.reserved + reserved_delta < 0:
            raise ValidationError({"credits": "Saldo insuficiente para esta operação."})
        wallet.available += available_delta
        wallet.reserved += reserved_delta
        wallet.save(update_fields=["available", "reserved"])
        Ledger.objects.create(
            workspace=workspace,
            key=key,
            kind=kind,
            available_delta=available_delta,
            reserved_delta=reserved_delta,
            job=job,
            details=details or {},
        )
        return wallet


def credit(workspace, amount, key, kind="purchase"):
    return movement(workspace, key, kind, amount)


def reserve(quote, job):
    return movement(
        quote.workspace,
        f"reserve:{job.id}",
        "reservation",
        -quote.max_credits,
        quote.max_credits,
        job,
    )


def settle(job, actual_credits, *, reviewed=False):
    quote = getattr(job, "quote", None)
    if not quote:
        return
    if actual_credits < 0 or actual_credits > quote.max_credits:
        raise ValueError("Charge exceeds authorized quote")
    movement(
        job.workspace,
        f"settle:{job.id}",
        "settlement",
        quote.max_credits - actual_credits,
        -quote.max_credits,
        job,
        {"charged_credits": actual_credits, "reviewed": reviewed},
    )


def stripe_client():
    import stripe

    if not settings.STRIPE_SECRET_KEY:
        from .security import Unavailable

        raise Unavailable("O pagamento ainda não foi configurado pelo administrador.")
    return stripe.StripeClient(settings.STRIPE_SECRET_KEY)
