import os
from pathlib import Path
from urllib.parse import unquote, urlparse

BASE_DIR = Path(__file__).resolve().parent.parent
SAAS_DIR = BASE_DIR.parent
DATA_DIR = Path(os.environ.get("CHATLENS_DATA_DIR", SAAS_DIR / ".data")).resolve()
DATA_DIR.mkdir(parents=True, exist_ok=True)
DATA_DIR.chmod(0o700)
DEBUG = os.environ.get("CHATLENS_ENV", "development") != "production"
secret_file = DATA_DIR / "development-secret"
if DEBUG and not os.environ.get("DJANGO_SECRET_KEY") and not secret_file.exists():
    from django.core.management.utils import get_random_secret_key

    fd = os.open(secret_file, os.O_WRONLY | os.O_CREAT | os.O_EXCL, 0o600)
    with os.fdopen(fd, "w") as out:
        out.write(get_random_secret_key())
SECRET_KEY = os.environ.get("DJANGO_SECRET_KEY") or (secret_file.read_text() if DEBUG else "")
if not SECRET_KEY:
    raise RuntimeError("DJANGO_SECRET_KEY is required in production")
ALLOWED_HOSTS = os.environ.get("ALLOWED_HOSTS", "localhost,127.0.0.1,testserver").split(",")
PUBLIC_URL = os.environ.get("PUBLIC_URL", "http://localhost:5187").rstrip("/")
CSRF_TRUSTED_ORIGINS = os.environ.get(
    "CSRF_TRUSTED_ORIGINS",
    PUBLIC_URL + (",http://127.0.0.1:5187,http://localhost:5187" if DEBUG else ""),
).split(",")
INSTALLED_APPS = [
    "django.contrib.auth",
    "django.contrib.contenttypes",
    "django.contrib.sessions",
    "django.contrib.staticfiles",
    "rest_framework",
    "core",
]
MIDDLEWARE = [
    "django.middleware.security.SecurityMiddleware",
    "whitenoise.middleware.WhiteNoiseMiddleware",
    "core.security.RequestContextMiddleware",
    "django.contrib.sessions.middleware.SessionMiddleware",
    "django.middleware.common.CommonMiddleware",
    "django.middleware.csrf.CsrfViewMiddleware",
    "django.contrib.auth.middleware.AuthenticationMiddleware",
]
ROOT_URLCONF = "config.urls"
WSGI_APPLICATION = "config.wsgi.application"
AUTH_USER_MODEL = "core.User"
db = urlparse(os.environ.get("CHATLENS_DATABASE_URL", "postgresql://localhost:55439/chatlens"))
if db.scheme not in ("postgres", "postgresql"):
    raise RuntimeError("Chatlens requires PostgreSQL")
DATABASES = {
    "default": {
        "ENGINE": "django.db.backends.postgresql",
        "NAME": db.path.lstrip("/"),
        "USER": unquote(db.username or ""),
        "PASSWORD": unquote(db.password or ""),
        "HOST": db.hostname or "localhost",
        "PORT": db.port or 5432,
        "CONN_MAX_AGE": 0,
        "OPTIONS": {"connect_timeout": 5},
    }
}
DEFAULT_AUTO_FIELD = "django.db.models.BigAutoField"
USE_TZ = True
TIME_ZONE = "UTC"
LANGUAGE_CODE = "pt-br"
PASSWORD_HASHERS = [
    "django.contrib.auth.hashers.Argon2PasswordHasher",
    "django.contrib.auth.hashers.PBKDF2PasswordHasher",
]
AUTH_PASSWORD_VALIDATORS = [
    {
        "NAME": "django.contrib.auth.password_validation.MinimumLengthValidator",
        "OPTIONS": {"min_length": 10},
    },
    {"NAME": "django.contrib.auth.password_validation.CommonPasswordValidator"},
    {"NAME": "django.contrib.auth.password_validation.UserAttributeSimilarityValidator"},
    {"NAME": "django.contrib.auth.password_validation.NumericPasswordValidator"},
]
SESSION_COOKIE_HTTPONLY = True
SESSION_COOKIE_SECURE = not DEBUG
CSRF_COOKIE_SECURE = not DEBUG
SESSION_COOKIE_SAMESITE = "Lax"
SESSION_COOKIE_AGE = 60 * 60 * 24 * 7
SECURE_CONTENT_TYPE_NOSNIFF = True
SECURE_SSL_REDIRECT = not DEBUG
TRUST_PROXY = os.environ.get("CHATLENS_TRUST_PROXY", "false") == "true"
TRUSTED_PROXY_IPS = os.environ.get("CHATLENS_TRUSTED_PROXY_IPS", "127.0.0.1,::1").split(",")
if TRUST_PROXY:
    # Enable only behind a proxy that overwrites this header and blocks direct access.
    SECURE_PROXY_SSL_HEADER = ("HTTP_X_FORWARDED_PROTO", "https")
SECURE_HSTS_SECONDS = 31536000 if not DEBUG else 0
SECURE_HSTS_INCLUDE_SUBDOMAINS = not DEBUG
SECURE_REFERRER_POLICY = "same-origin"
EMAIL_BACKEND = os.environ.get(
    "EMAIL_BACKEND",
    "django.core.mail.backends.filebased.EmailBackend"
    if DEBUG
    else "django.core.mail.backends.smtp.EmailBackend",
)
EMAIL_FILE_PATH = DATA_DIR / "mail"
EMAIL_FILE_PATH.mkdir(parents=True, exist_ok=True, mode=0o700)
EMAIL_FILE_PATH.chmod(0o700)
EMAIL_HOST = os.environ.get("EMAIL_HOST", "localhost")
EMAIL_PORT = int(os.environ.get("EMAIL_PORT", "587"))
EMAIL_USE_TLS = os.environ.get("EMAIL_USE_TLS", "true") == "true"
EMAIL_HOST_USER = os.environ.get("EMAIL_HOST_USER", "")
EMAIL_HOST_PASSWORD = os.environ.get("EMAIL_HOST_PASSWORD", "")
DEFAULT_FROM_EMAIL = os.environ.get("DEFAULT_FROM_EMAIL", "Chatlens <noreply@localhost>")
STATIC_URL = "/static/"
STATIC_ROOT = DATA_DIR / "static"
STATIC_ROOT.mkdir(parents=True, exist_ok=True)
WHITENOISE_ROOT = SAAS_DIR / "web" / "dist"
FILE_UPLOAD_MAX_MEMORY_SIZE = 2 * 1024 * 1024
DATA_UPLOAD_MAX_MEMORY_SIZE = 2 * 1024 * 1024
MAX_UPLOAD_BYTES = int(os.environ.get("MAX_UPLOAD_BYTES", str(200 * 1024 * 1024)))
MAX_EXPANDED_BYTES = int(os.environ.get("MAX_EXPANDED_BYTES", str(1024 * 1024 * 1024)))
MAX_ZIP_ENTRIES = 10000
WORKSPACE_UPLOAD_LIMIT_BYTES = int(os.environ.get("WORKSPACE_UPLOAD_LIMIT_BYTES", str(2 * 1024**3)))
DELETION_JOURNAL = Path(
    os.environ.get("CHATLENS_DELETION_JOURNAL", DATA_DIR / "deletion-journal")
).resolve()
DELETION_JOURNAL.mkdir(parents=True, exist_ok=True, mode=0o700)
STORAGE_ROOT = DATA_DIR / "private"
STORAGE_ROOT.mkdir(parents=True, exist_ok=True, mode=0o700)
PROVIDER_MODE = os.environ.get("PROVIDER_MODE", "live")
if PROVIDER_MODE not in ("live", "fixture") or (not DEBUG and PROVIDER_MODE == "fixture"):
    raise RuntimeError("Fixture providers are allowed only in development/tests")
R_LIBRARY = os.environ.get("CHATLENS_R_LIBRARY", str(DATA_DIR / "r-library"))
R_SCRIPT = SAAS_DIR / "runtime" / "worker.R"
RENVIRON = (
    Path(
        os.environ.get("CHATLENS_RENVIRON")
        or os.environ.get("R_ENVIRON_USER")
        or (
            "~/.renviron"
            if not (Path.home() / ".Renviron").exists() and (Path.home() / ".renviron").exists()
            else "~/.Renviron"
        )
    )
    .expanduser()
    .resolve()
)
GENFLOW_MODELS_DIR = os.environ.get("CHATLENS_GENFLOW_MODELS_DIR", "")
CHATLENS_BUILD_SOURCE = Path(os.environ.get("CHATLENS_BUILD_SOURCE", SAAS_DIR.parent)).resolve()
GENFLOW_BUILD_SOURCE = os.environ.get("GENFLOW_BUILD_SOURCE", "")
JOB_LEASE_SECONDS = 45
JOB_TIMEOUT_SECONDS = int(os.environ.get("JOB_TIMEOUT_SECONDS", "3600"))
NATIVE_STT_ADDRESS_SPACE_GIB = int(os.environ.get("CHATLENS_NATIVE_STT_ADDRESS_SPACE_GIB", "16"))
if NATIVE_STT_ADDRESS_SPACE_GIB < 1:
    raise RuntimeError("CHATLENS_NATIVE_STT_ADDRESS_SPACE_GIB must be a positive integer")
MAX_CONCURRENT_JOBS = int(os.environ.get("MAX_CONCURRENT_JOBS", "2"))
STRIPE_SECRET_KEY = os.environ.get("STRIPE_SECRET_KEY", "")
STRIPE_WEBHOOK_SECRET = os.environ.get("STRIPE_WEBHOOK_SECRET", "")
REST_FRAMEWORK = {
    "DEFAULT_AUTHENTICATION_CLASSES": ["rest_framework.authentication.SessionAuthentication"],
    "DEFAULT_PERMISSION_CLASSES": ["rest_framework.permissions.IsAuthenticated"],
    "EXCEPTION_HANDLER": "core.security.exception_handler",
    "DEFAULT_RENDERER_CLASSES": ["rest_framework.renderers.JSONRenderer"],
    "UNAUTHENTICATED_USER": "django.contrib.auth.models.AnonymousUser",
}
