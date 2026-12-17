from django.core.management.base import BaseCommand

from core.retention import purge_deleted


class Command(BaseCommand):
    help = "Purge tombstoned conversations after workers have stopped; reapply after restoring a backup."

    def handle(self, *args, **options):
        from core.privacy import reapply_journal

        reapply_journal()
        purge_deleted()
        self.stdout.write("Deletion tombstones reconciled.")
