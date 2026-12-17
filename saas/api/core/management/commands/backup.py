from django.core.management.base import BaseCommand, CommandError

from core.backup import create_backup


class Command(BaseCommand):
    help = "Create an offline database/private-volume backup. Stop API and workers first."

    def add_arguments(self, parser):
        parser.add_argument("--destination", required=True)
        parser.add_argument("--services-stopped", action="store_true")

    def handle(self, *args, **options):
        if not options["services_stopped"]:
            raise CommandError(
                "Stop API and workers, then pass --services-stopped to confirm offline operation"
            )
        result = create_backup(options["destination"])
        self.stdout.write(
            f"Backup verified: {len(result['files'])} files; keep this directory and the latest deletion journal encrypted and private."
        )
