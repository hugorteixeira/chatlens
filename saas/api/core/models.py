import uuid

from django.contrib.auth.models import AbstractUser
from django.db import models
from django.db.models import Q


class Record(models.Model):
    id = models.UUIDField(primary_key=True, default=uuid.uuid4, editable=False)
    created_at = models.DateTimeField(auto_now_add=True)

    class Meta:
        abstract = True


class User(AbstractUser):
    id = models.UUIDField(primary_key=True, default=uuid.uuid4, editable=False)
    email = models.EmailField(unique=True)
    email_verified = models.BooleanField(default=False)
    platform_admin = models.BooleanField(default=False)


class Workspace(Record):
    DEFAULT_NAME = "Meu workspace"

    name = models.CharField(max_length=120)
    purpose = models.CharField(max_length=20, default="both")
    timezone = models.CharField(max_length=64, default="America/Sao_Paulo")
    settings = models.JSONField(default=dict)
    deleted_at = models.DateTimeField(null=True)

    @property
    def display_name(self):
        # Only translate the untouched signup default. A custom name may match it.
        if (
            self.name == "Meu espaço"
            and Ledger.objects.filter(key=f"welcome:{self.pk}", workspace=self).exists()
            and not AuditEvent.objects.filter(
                workspace=self, action="workspace.settings_updated"
            ).exists()
        ):
            return self.DEFAULT_NAME
        return self.name


class Membership(Record):
    workspace = models.ForeignKey(Workspace, on_delete=models.CASCADE)
    user = models.ForeignKey(User, on_delete=models.CASCADE)
    role = models.CharField(max_length=10, choices=[(x, x) for x in ["owner", "member", "viewer"]])

    class Meta:
        constraints = [
            models.UniqueConstraint(fields=["workspace", "user"], name="membership_unique")
        ]


class Scoped(Record):
    workspace = models.ForeignKey(Workspace, on_delete=models.CASCADE)

    class Meta:
        abstract = True


CONTACT_KINDS = {
    "person": "Pessoa",
    "client": "Cliente",
    "company": "Empresa",
    "family": "Família",
    "partner": "Parceiro(a)",
}


class Contact(Scoped):
    name = models.CharField(max_length=120)
    kind = models.CharField(max_length=20, default="person")
    notes = models.TextField(blank=True)


class Conversation(Scoped):
    title = models.CharField(max_length=160)
    purpose = models.CharField(max_length=20, default="personal")
    contact = models.ForeignKey(Contact, null=True, on_delete=models.SET_NULL)
    deleted_at = models.DateTimeField(null=True)


class Upload(Scoped):
    user = models.ForeignKey(User, on_delete=models.PROTECT)
    filename = models.CharField(max_length=255)
    storage_key = models.TextField()
    sha256 = models.CharField(max_length=64)
    size = models.PositiveBigIntegerField()
    candidates = models.JSONField(default=list)
    manifest = models.JSONField(default=dict)
    completed = models.BooleanField(default=False)


class Import(Scoped):
    conversation = models.ForeignKey(Conversation, on_delete=models.CASCADE)
    upload = models.ForeignKey(Upload, on_delete=models.PROTECT)
    text_file = models.TextField()
    timezone = models.CharField(max_length=64)
    date_order = models.CharField(max_length=3, default="dmy")
    duplicate_of = models.ForeignKey("self", null=True, on_delete=models.SET_NULL)


class RuntimeRelease(Record):
    name = models.CharField(max_length=120, unique=True)
    library_path = models.TextField()
    versions = models.JSONField(default=dict)
    source_sha256 = models.CharField(max_length=64, blank=True)
    status = models.CharField(max_length=20, default="staged")
    active = models.BooleanField(default=False)
    validation = models.JSONField(default=dict)

    class Meta:
        constraints = [
            models.UniqueConstraint(
                fields=["active"], condition=Q(active=True), name="one_active_runtime"
            )
        ]


JOB_STATES = [
    "queued",
    "running",
    "retry_wait",
    "cancel_requested",
    "cancelled",
    "succeeded",
    "partially_succeeded",
    "failed",
    "needs_review",
]
TERMINAL_STATES = ["cancelled", "succeeded", "partially_succeeded", "failed", "needs_review"]


class Job(Scoped):
    user = models.ForeignKey(User, on_delete=models.PROTECT)
    kind = models.CharField(max_length=20)
    state = models.CharField(max_length=24, default="queued", choices=[(x, x) for x in JOB_STATES])
    payload = models.JSONField(default=dict)
    result = models.JSONField(default=dict)
    progress = models.JSONField(default=dict)
    error = models.JSONField(default=dict)
    runtime = models.ForeignKey(RuntimeRelease, null=True, on_delete=models.PROTECT)
    attempt = models.PositiveIntegerField(default=0)
    fence = models.UUIDField(null=True)
    lease_until = models.DateTimeField(null=True)
    available_at = models.DateTimeField(null=True)
    finished_at = models.DateTimeField(null=True)

    class Meta:
        indexes = [
            models.Index(fields=["state", "created_at"]),
            models.Index(fields=["workspace", "state"]),
        ]


class JobAttempt(Record):
    job = models.ForeignKey(Job, on_delete=models.CASCADE)
    number = models.PositiveIntegerField()
    fence = models.UUIDField(default=uuid.uuid4)
    storage_key = models.TextField()
    state = models.CharField(max_length=24, default="running")
    finished_at = models.DateTimeField(null=True)

    class Meta:
        constraints = [
            models.UniqueConstraint(fields=["job", "number"], name="attempt_number_unique")
        ]


class Snapshot(Scoped):
    conversation = models.ForeignKey(Conversation, on_delete=models.CASCADE)
    source_import = models.ForeignKey(Import, on_delete=models.CASCADE)
    parent = models.ForeignKey("self", null=True, on_delete=models.SET_NULL)
    job = models.OneToOneField(Job, on_delete=models.PROTECT)
    storage_key = models.TextField()
    summary = models.JSONField(default=dict)
    pseudonymized = models.BooleanField(default=False)


class Message(Scoped):
    snapshot = models.ForeignKey(Snapshot, on_delete=models.CASCADE)
    ordinal = models.PositiveIntegerField()
    timestamp = models.DateTimeField(null=True)
    sender = models.TextField(blank=True)
    text = models.TextField(blank=True)
    enriched = models.TextField(blank=True)
    media = models.JSONField(default=list)

    class Meta:
        ordering = ["ordinal"]
        constraints = [
            models.UniqueConstraint(fields=["snapshot", "ordinal"], name="snapshot_ordinal_unique")
        ]
        indexes = [models.Index(fields=["snapshot", "timestamp"])]


class Attachment(Scoped):
    snapshot = models.ForeignKey(Snapshot, on_delete=models.CASCADE)
    message = models.ForeignKey(Message, on_delete=models.CASCADE)
    filename = models.TextField()
    kind = models.CharField(max_length=20)
    status = models.CharField(max_length=24)
    storage_key = models.TextField(blank=True)
    sha256 = models.CharField(max_length=64, blank=True)
    duration_seconds = models.FloatField(null=True)
    versions = models.JSONField(default=list)


class Prompt(Scoped):
    name = models.CharField(max_length=140)
    category = models.CharField(max_length=30, default="custom")
    kind = models.CharField(max_length=20, default="analysis")
    archived = models.BooleanField(default=False)


class PromptVersion(Record):
    prompt = models.ForeignKey(Prompt, on_delete=models.CASCADE, related_name="versions")
    number = models.PositiveIntegerField()
    body = models.TextField()

    class Meta:
        constraints = [
            models.UniqueConstraint(fields=["prompt", "number"], name="prompt_version_unique")
        ]


class ModelProfile(Record):
    name = models.CharField(max_length=120)
    kind = models.CharField(max_length=20)
    service = models.CharField(max_length=30)
    model = models.CharField(max_length=160)
    credential_env = models.CharField(max_length=80, blank=True)
    options = models.JSONField(default=dict)
    credits_per_unit = models.PositiveIntegerField(default=1)
    context_chars = models.PositiveIntegerField(default=32000)
    enabled = models.BooleanField(default=True)


class Quote(Scoped):
    user = models.ForeignKey(User, on_delete=models.PROTECT)
    kind = models.CharField(max_length=20)
    payload = models.JSONField(default=dict)
    units = models.PositiveIntegerField()
    max_credits = models.PositiveIntegerField()
    expires_at = models.DateTimeField()
    job = models.OneToOneField(Job, null=True, on_delete=models.PROTECT)


class Analysis(Scoped):
    snapshot = models.ForeignKey(Snapshot, on_delete=models.CASCADE)
    job = models.OneToOneField(Job, on_delete=models.PROTECT)
    prompt_version = models.ForeignKey(PromptVersion, on_delete=models.PROTECT)
    profile = models.ForeignKey(ModelProfile, on_delete=models.PROTECT)
    period = models.CharField(max_length=10, default="all")
    results = models.JSONField(default=list)
    storage_key = models.TextField()


class Plan(Record):
    name = models.CharField(max_length=100)
    credits = models.PositiveIntegerField()
    price_minor = models.PositiveIntegerField()
    currency = models.CharField(max_length=3, default="BRL")
    stripe_price = models.CharField(max_length=120, blank=True)
    enabled = models.BooleanField(default=True)


class Wallet(Record):
    workspace = models.OneToOneField(Workspace, on_delete=models.CASCADE)
    available = models.PositiveBigIntegerField(default=0)
    reserved = models.PositiveBigIntegerField(default=0)
    stripe_customer = models.CharField(max_length=120, blank=True)
    subscription_id = models.CharField(max_length=120, blank=True)
    subscription_status = models.CharField(max_length=30, default="none")
    checkout_key = models.CharField(max_length=80, blank=True)
    checkout_payload = models.JSONField(default=dict)
    plan = models.ForeignKey(Plan, null=True, on_delete=models.SET_NULL)


class Ledger(Record):
    workspace = models.ForeignKey(Workspace, null=True, on_delete=models.SET_NULL)
    job = models.ForeignKey(Job, null=True, on_delete=models.SET_NULL)
    key = models.CharField(max_length=200, unique=True)
    kind = models.CharField(max_length=30)
    available_delta = models.BigIntegerField()
    reserved_delta = models.BigIntegerField(default=0)
    details = models.JSONField(default=dict)


class ProviderUsage(Record):
    job = models.ForeignKey(Job, on_delete=models.CASCADE)
    key = models.CharField(max_length=200, unique=True)
    measurement = models.CharField(max_length=20, default="unknown")
    data = models.JSONField(default=dict)


class StripeEvent(Record):
    event_id = models.CharField(max_length=120, unique=True)
    kind = models.CharField(max_length=80)
    payload = models.JSONField(default=dict)
    state = models.CharField(max_length=20, default="pending")
    error = models.CharField(max_length=200, blank=True)


class AuditEvent(Record):
    actor = models.ForeignKey(User, null=True, on_delete=models.SET_NULL)
    workspace = models.ForeignKey(Workspace, null=True, on_delete=models.SET_NULL)
    action = models.CharField(max_length=80)
    target = models.CharField(max_length=160, blank=True)
    details = models.JSONField(default=dict)


class Idempotency(Record):
    user = models.ForeignKey(User, on_delete=models.CASCADE)
    workspace = models.ForeignKey(Workspace, on_delete=models.CASCADE)
    route = models.CharField(max_length=100)
    key = models.CharField(max_length=100)
    digest = models.CharField(max_length=64)
    response = models.JSONField(default=dict)
    status = models.PositiveIntegerField(default=202)

    class Meta:
        constraints = [
            models.UniqueConstraint(
                fields=["user", "workspace", "route", "key"], name="idempotency_unique"
            )
        ]


class AccessToken(Record):
    user = models.ForeignKey(User, on_delete=models.CASCADE)
    digest = models.CharField(max_length=64, unique=True)
    purpose = models.CharField(max_length=20)
    expires_at = models.DateTimeField()
    used_at = models.DateTimeField(null=True)


class RateBucket(models.Model):
    key = models.CharField(max_length=100, primary_key=True)
    count = models.PositiveIntegerField(default=0)
    expires_at = models.DateTimeField()


class DeletionTombstone(Record):
    workspace_id_deleted = models.UUIDField()
    object_id_deleted = models.UUIDField()
    kind = models.CharField(max_length=20)
    purged_at = models.DateTimeField(null=True)
