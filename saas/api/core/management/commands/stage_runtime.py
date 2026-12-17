from django.core.management.base import BaseCommand, CommandError

from core.jobs import enqueue
from core.models import Job, Membership


class Command(BaseCommand):
    help = "Queue a release build from operator-configured trusted sources; it never promotes automatically."

    def add_arguments(self, parser):
        parser.add_argument("--admin-email", required=True)
        parser.add_argument("--workspace-id", required=True)

    def handle(self, *args, **options):
        membership = (
            Membership.objects.select_related("user", "workspace")
            .filter(
                user__email=options["admin_email"].lower(),
                user__platform_admin=True,
                user__is_active=True,
                role="owner",
                workspace_id=options["workspace_id"],
                workspace__deleted_at=None,
            )
            .first()
        )
        if not membership:
            raise CommandError("An active administrator owning this workspace is required")
        if Job.objects.filter(
            kind="runtime", state__in=["queued", "running", "retry_wait"]
        ).exists():
            raise CommandError("A runtime build is already pending")
        job = enqueue(membership.workspace, membership.user, "runtime", {})
        self.stdout.write(
            f"Release validation queued: {job.id}; promote in the admin panel after validation."
        )
