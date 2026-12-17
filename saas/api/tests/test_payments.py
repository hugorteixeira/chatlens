import hashlib
import hmac
import json
import time
from types import SimpleNamespace

import pytest
from django.test import Client

from core.models import Ledger, Plan, StripeEvent, Wallet
from core.payments import process_event


@pytest.mark.django_db
def test_webhook_signature_durable_receipt_and_deduplication(settings):
    settings.STRIPE_WEBHOOK_SECRET = "whsec_synthetic_test_only"
    client = Client(enforce_csrf_checks=True)
    body = json.dumps(
        {"id": "evt_test_one", "type": "invoice.paid", "data": {"object": {"id": "in_1"}}}
    ).encode()
    stamp = str(int(time.time()))
    digest = hmac.new(
        settings.STRIPE_WEBHOOK_SECRET.encode(), stamp.encode() + b"." + body, hashlib.sha256
    ).hexdigest()
    path = "/api/v1/webhooks/stripe"
    assert (
        client.post(
            path, body, content_type="application/json", HTTP_STRIPE_SIGNATURE="invalid"
        ).status_code
        == 400
    )
    for _ in range(2):
        assert (
            client.post(
                path,
                body,
                content_type="application/json",
                HTTP_STRIPE_SIGNATURE=f"t={stamp},v1={digest}",
            ).status_code
            == 200
        )
    assert StripeEvent.objects.count() == 1
    assert StripeEvent.objects.get().state == "pending"


@pytest.mark.django_db
def test_paid_invoice_grants_once_and_old_events_use_current_state(tenant):
    _, _, ws = tenant
    wallet = Wallet.objects.get(workspace=ws)
    wallet.stripe_customer = "cus_test"
    wallet.save()
    plan = Plan.objects.first()
    plan.stripe_price = "price_test"
    plan.save()

    def wrapped(data):
        return SimpleNamespace(to_dict_recursive=lambda: data)

    client = SimpleNamespace(
        v1=SimpleNamespace(
            subscriptions=SimpleNamespace(
                retrieve=lambda _: wrapped(
                    {
                        "id": "sub_test",
                        "status": "active",
                        "items": {"data": [{"price": {"id": "price_test"}}]},
                    }
                )
            ),
            invoices=SimpleNamespace(
                retrieve=lambda _: wrapped(
                    {
                        "id": "in_test",
                        "status": "paid",
                        "customer": "cus_test",
                        "billing_reason": "subscription_cycle",
                        "lines": {"data": [{"price": {"id": "price_test"}}]},
                    }
                )
            ),
        )
    )
    payload = {
        "data": {"object": {"id": "in_test", "customer": "cus_test", "subscription": "sub_test"}}
    }
    first = StripeEvent.objects.create(event_id="evt_a", kind="invoice.paid", payload=payload)
    second = StripeEvent.objects.create(event_id="evt_b", kind="invoice.paid", payload=payload)
    process_event(first, client)
    process_event(first, client)
    process_event(second, client)
    wallet.refresh_from_db()
    assert wallet.available == 1000 + plan.credits
    assert Ledger.objects.filter(kind="purchase").count() == 1
    old = StripeEvent.objects.create(
        event_id="evt_old",
        kind="customer.subscription.updated",
        payload={
            "data": {"object": {"id": "sub_test", "customer": "cus_test", "status": "past_due"}}
        },
    )
    process_event(old, client)
    wallet.refresh_from_db()
    assert wallet.subscription_status == "active"


@pytest.mark.django_db(transaction=True)
def test_checkout_reuses_durable_provider_key_after_timeout(tenant, monkeypatch, settings):
    client, _, ws = tenant
    settings.STRIPE_WEBHOOK_SECRET = "whsec_test"
    wallet = Wallet.objects.get(workspace=ws)
    wallet.stripe_customer = "cus_existing"
    wallet.save()
    plan = Plan.objects.first()
    plan.stripe_price = "price_test"
    plan.save()
    calls = []

    def create(payload, options):
        calls.append((payload, options))
        if len(calls) == 1:
            raise TimeoutError("Response lost after provider accepted checkout")
        return SimpleNamespace(url="https://checkout.stripe.com/c/pay/test-session")

    provider = SimpleNamespace(
        v1=SimpleNamespace(
            subscriptions=SimpleNamespace(
                list=lambda params: SimpleNamespace(to_dict_recursive=lambda: {"data": []})
            ),
            checkout=SimpleNamespace(sessions=SimpleNamespace(create=create)),
        )
    )
    monkeypatch.setattr("core.payments.stripe_client", lambda: provider)
    first = client.post("/api/v1/billing/checkout", {"plan_id": str(plan.id)}, format="json")
    assert first.status_code == 500
    second = client.post("/api/v1/billing/checkout", {"plan_id": str(plan.id)}, format="json")
    assert second.status_code == 200
    assert calls[0] == calls[1]
    assert calls[0][1]["idempotency_key"].startswith("checkout-")
    assert not Ledger.objects.filter(kind="purchase").exists()
