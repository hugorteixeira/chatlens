import signal
import time

from django.core.management.base import BaseCommand
from django.db import close_old_connections

from core.jobs import claim_job, execute_job, recover_expired


class Command(BaseCommand):
    help = "Run the durable PostgreSQL job supervisor."

    def add_arguments(self, parser):
        parser.add_argument("--once", action="store_true")

    def handle(self, *args, **options):
        from core.privacy import reapply_journal

        reapply_journal()
        stopping = False

        def stop(*_):
            nonlocal stopping
            stopping = True

        signal.signal(signal.SIGTERM, stop)
        signal.signal(signal.SIGINT, stop)
        while not stopping:
            close_old_connections()
            recover_expired()
            from core.operations import maintenance, worker_heartbeat

            worker_heartbeat()
            maintenance()
            job = claim_job()
            if job:
                self.stdout.write(f"{job.id} {job.kind} attempt={job.attempt}")
                if job.kind == "runtime":
                    from core.runtime import build_release

                    build_release(job)
                else:
                    execute_job(job)
            elif options["once"]:
                break
            else:
                time.sleep(1)
            if options["once"]:
                break
