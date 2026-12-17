import hashlib
import shutil
import subprocess
from pathlib import Path

from django.conf import settings
from django.core.management.base import BaseCommand, CommandError
from django.db import transaction

from core.catalog import seed_catalog
from core.jobs import run_r
from core.models import RuntimeRelease, User


class Command(BaseCommand):
    help = "Validate a private R runtime, seed the catalogue and optionally grant an existing user admin rights."

    def add_arguments(self, parser):
        parser.add_argument("--admin-email")

    def handle(self, *args, **options):
        seed_catalog()
        library = Path(settings.R_LIBRARY).resolve()
        if not (library / "chatlens").exists():
            raise CommandError("Install chatlens into CHATLENS_R_LIBRARY first; see saas/README.md")
        # Pin genflow beside chatlens; updates use new library directories.
        if not (library / "genflow").exists():
            found = subprocess.run(
                ["Rscript", "--vanilla", "-e", 'cat(find.package("genflow"))'],
                capture_output=True,
                text=True,
                check=True,
            ).stdout.strip()
            shutil.copytree(found, library / "genflow")
        work = settings.DATA_DIR / "runtime-probe"
        versions = run_r({"action": "probe", "library": str(library)}, work)
        digest = hashlib.sha256()
        for package in ["chatlens", "genflow"]:
            for path in sorted((library / package).rglob("*")):
                if path.is_file():
                    digest.update(str(path.relative_to(library)).encode())
                    digest.update(path.read_bytes())
        with transaction.atomic():
            release, _ = RuntimeRelease.objects.get_or_create(
                name=f"local-{digest.hexdigest()[:12]}",
                defaults={
                    "library_path": str(library),
                    "versions": versions,
                    "source_sha256": digest.hexdigest(),
                    "status": "ready",
                    "validation": {"namespace_contract": True},
                },
            )
            if not RuntimeRelease.objects.filter(active=True).exists():
                release.active = True
                release.save()
        if options["admin_email"]:
            updated = User.objects.filter(email=options["admin_email"].lower()).update(
                platform_admin=True
            )
            if not updated:
                raise CommandError("Register that account first.")
        self.stdout.write(
            self.style.SUCCESS(f"Runtime ready: {release.name}; providers={settings.PROVIDER_MODE}")
        )
