import json
from pathlib import Path

from django.core.management.base import BaseCommand

from core.schema import build_schema


class Command(BaseCommand):
    help = "Export the public API contract."

    def add_arguments(self, parser):
        parser.add_argument("--output", required=True)

    def handle(self, *args, **options):
        Path(options["output"]).write_text(
            json.dumps(build_schema(), indent=2, ensure_ascii=False) + "\n"
        )
