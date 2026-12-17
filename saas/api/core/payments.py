import json
import time
import uuid

import stripe
from django.conf import settings
from django.db import transaction
from django.http import JsonResponse
from django.views.decorators.csrf import csrf_exempt
from rest_framework.exceptions import ValidationError

from .billing import credit, stripe_client
from .models import Ledger, Plan, StripeEvent, Wallet
from .security import audit, endpoint, object_id, page, rate_limit, workspace_access


@endpoint(["GET"])
def summary(request):
    ws = workspace_access(request)
    wallet = Wallet.objects.select_related("plan").get(workspace=ws)
    return {
        "available_credits": wallet.available,
        "reserved_credits": wallet.reserved,
        "subscription_status": wallet.subscription_status,
        "plan": wallet.plan.name if wallet.plan else "Experimentação",
        "billing_enabled": bool(settings.STRIPE_SECRET_KEY and settings.STRIPE_WEBHOOK_SECRET),
        "test_mode": settings.STRIPE_SECRET_KEY.startswith("sk_test_")
        if settings.STRIPE_SECRET_KEY
        else None,
        "plans": [
            {
                "id": str(p.id),
                "name": p.name,
                "credits": p.credits,
                "price_minor": p.price_minor,
                "currency": p.currency,
                "available": bool(p.stripe_price and settings.STRIPE_SECRET_KEY),
            }
            for p in Plan.objects.filter(enabled=True)
        ],
    }


@endpoint(["GET"])
def usage(request):
    ws = workspace_access(request)
    return page(
        Ledger.objects.filter(workspace=ws),
        request,
        lambda e: {
            "id": str(e.id),
            "kind": e.kind,
            "available_delta": e.available_delta,
            "reserved_delta": e.reserved_delta,
            "details": e.details,
            "created_at": e.created_at.isoformat(),
            "job_id": str(e.job_id) if e.job_id else None,
        },
    )


@endpoint(["POST"])
def checkout(request):
    ws = workspace_access(request, owner=True)
    rate_limit(request, "checkout", 10, 300)
    try:
        plan = Plan.objects.get(id=object_id(request.data.get("plan_id")), enabled=True)
    except Plan.DoesNotExist:
        raise ValidationError("Plano inválido.") from None
    if not plan.stripe_price:
        raise ValidationError("Este plano ainda não está disponível para contratação.")
    wallet = Wallet.objects.get(workspace=ws)
    if wallet.subscription_status in ["active", "trialing", "past_due"]:
        raise ValidationError("Gerencie a assinatura existente pelo portal de cobrança.")
    if not settings.STRIPE_WEBHOOK_SECRET:
        from .security import Unavailable

        raise Unavailable("Configure o webhook de pagamento antes de abrir o checkout.")
    client = stripe_client()
    if not wallet.stripe_customer:
        customer = client.v1.customers.create(
            {"email": request.user.email, "metadata": {"workspace_id": str(ws.id)}},
            options={"idempotency_key": f"workspace-customer-{ws.id}"},
        )
        wallet.stripe_customer = customer.id
        wallet.save(update_fields=["stripe_customer"])
    current = client.v1.subscriptions.list(
        {"customer": wallet.stripe_customer, "status": "all", "limit": 100}
    ).to_dict_recursive()
    if any(
        row["status"] in ["active", "trialing", "past_due", "unpaid", "incomplete", "paused"]
        for row in current.get("data", [])
    ):
        raise ValidationError(
            "Já existe uma assinatura para este workspace. Use o portal de cobrança."
        )
    with transaction.atomic():
        locked = Wallet.objects.select_for_update().get(pk=wallet.pk)
        if locked.checkout_payload.get("expires_at", 0) <= time.time():
            locked.checkout_key = f"checkout-{uuid.uuid4()}"
            locked.checkout_payload = {
                "mode": "subscription",
                "customer": wallet.stripe_customer,
                "line_items": [{"price": plan.stripe_price, "quantity": 1}],
                "success_url": settings.PUBLIC_URL + "/billing?checkout=pending",
                "cancel_url": settings.PUBLIC_URL + "/billing",
                "expires_at": int(time.time()) + 1860,
                "subscription_data": {
                    "metadata": {"workspace_id": str(ws.id), "plan_id": str(plan.id)}
                },
            }
            locked.save(update_fields=["checkout_key", "checkout_payload"])
        elif locked.checkout_payload["line_items"][0]["price"] != plan.stripe_price:
            raise ValidationError(
                "Há um checkout aberto para outro plano. Conclua-o ou aguarde sua expiração em até 31 minutos."
            )
        payload, checkout_key = locked.checkout_payload, locked.checkout_key
    # Provider idempotency is durable across request timeouts and concurrent browser tabs.
    session = client.v1.checkout.sessions.create(payload, options={"idempotency_key": checkout_key})
    audit(request, "billing.checkout_created", ws.id, ws)
    return {"url": session.url}


@endpoint(["POST"])
def portal(request):
    ws = workspace_access(request, owner=True)
    wallet = Wallet.objects.get(workspace=ws)
    if not wallet.stripe_customer:
        raise ValidationError("Este workspace ainda não possui uma conta de cobrança.")
    session = stripe_client().v1.billing_portal.sessions.create(
        {"customer": wallet.stripe_customer, "return_url": settings.PUBLIC_URL + "/billing"}
    )
    return {"url": session.url}


@csrf_exempt
def webhook(request):
    if request.method != "POST" or not settings.STRIPE_WEBHOOK_SECRET:
        return JsonResponse({"error": "unavailable"}, status=503)
    if len(request.body) > 1024 * 1024:
        return JsonResponse({"error": "payload_too_large"}, status=413)
    try:
        event = stripe.Webhook.construct_event(
            request.body,
            request.headers.get("Stripe-Signature", ""),
            settings.STRIPE_WEBHOOK_SECRET,
        )
    except (ValueError, stripe.SignatureVerificationError):
        return JsonResponse({"error": "invalid_signature"}, status=400)
    StripeEvent.objects.get_or_create(
        event_id=event.id, defaults={"kind": event.type, "payload": json.loads(request.body)}
    )
    return JsonResponse({"received": True})


def process_event(event, client=None):
    client = client or stripe_client()
    data = event.payload["data"]["object"]
    customer = data.get("customer")
    wallet = Wallet.objects.filter(stripe_customer=customer).first() if customer else None
    if not wallet:
        event.state = "ignored"
        event.save(update_fields=["state"])
        return
    subscription_id = data.get("subscription") or data.get("parent", {}).get(
        "subscription_details", {}
    ).get("subscription")
    if event.kind.startswith("customer.subscription."):
        subscription_id = data.get("id")
    latest = None
    if subscription_id:
        # Fetch current authoritative state; event delivery order is not an ordering contract.
        latest = client.v1.subscriptions.retrieve(subscription_id).to_dict_recursive()
    invoice = None
    if event.kind == "invoice.paid":
        invoice = client.v1.invoices.retrieve(data["id"]).to_dict_recursive()
        if invoice.get("status") != "paid" or invoice.get("customer") != wallet.stripe_customer:
            raise ValueError("Invoice reconciliation failed")
    with transaction.atomic():
        locked_event = StripeEvent.objects.select_for_update().get(pk=event.pk)
        if locked_event.state == "processed":
            return
        wallet = Wallet.objects.select_for_update().get(pk=wallet.pk)
        if latest:
            wallet.subscription_id = latest["id"]
            wallet.subscription_status = latest["status"]
            prices = [i["price"]["id"] for i in latest.get("items", {}).get("data", [])]
            wallet.plan = Plan.objects.filter(stripe_price__in=prices, enabled=True).first()
            wallet.checkout_key, wallet.checkout_payload = "", {}
            wallet.save(
                update_fields=[
                    "subscription_id",
                    "subscription_status",
                    "plan",
                    "checkout_key",
                    "checkout_payload",
                ]
            )
        if invoice:
            # The invoice's price, not a later plan change, determines the credit grant.
            price_ids = []
            for line in invoice.get("lines", {}).get("data", []):
                price_ids.append(
                    (line.get("price") or {}).get("id")
                    or line.get("pricing", {}).get("price_details", {}).get("price")
                )
            plan = Plan.objects.filter(stripe_price__in=price_ids, enabled=True).first()
            if not plan:
                raise ValueError("Invoice does not match a configured plan")
            if invoice.get("billing_reason") in ["subscription_create", "subscription_cycle"]:
                credit(wallet.workspace, plan.credits, f"stripe-invoice:{invoice['id']}")
        locked_event.state, locked_event.error = "processed", ""
        locked_event.save(update_fields=["state", "error"])


def process_pending_events():
    if not settings.STRIPE_SECRET_KEY:
        return
    for event in StripeEvent.objects.filter(state="pending").order_by("created_at")[:10]:
        try:
            process_event(event)
        except Exception as exc:
            event.error = type(exc).__name__
            event.save(update_fields=["error"])
