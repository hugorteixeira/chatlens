from django.conf import settings
from django.http import FileResponse, Http404
from django.views.decorators.http import require_safe


@require_safe
def frontend(request, route=""):
    if route.startswith("api/"):
        raise Http404
    index = settings.SAAS_DIR / "web" / "dist" / "index.html"
    if not index.is_file():
        raise Http404("Build the frontend or use the Vite development server")
    return FileResponse(index.open("rb"), content_type="text/html")
