from django.core.management.base import BaseCommand, CommandError

from core.backup import restore_backup


class Command(BaseCommand):
    help = "Restore a verified offline backup into an EMPTY database and reapply the latest deletion journal."

    def add_arguments(self, parser):
        parser.add_argument("--source", required=True)
        parser.add_argument("--confirm-database", required=True)
        parser.add_argument("--services-stopped", action="store_true")
        parser.add_argument("--database-only", action="store_true")

    def handle(self, *args, **options):
        if not options["services_stopped"]:
            raise CommandError(
                "Stop API/workers and preserve the latest deletion journal before restoring"
            )
        restore_backup(options["source"], options["confirm_database"], options["database_only"])
        self.stdout.write(
            "Backup restored and deletions reapplied. Restart application processes before accepting requests."
        )
