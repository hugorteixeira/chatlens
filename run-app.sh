#!/usr/bin/env bash
set -euo pipefail

ROOT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
SAAS_DIR="$ROOT_DIR/saas"
DATA_DIR="$SAAS_DIR/.data"
STATE_FILE="$DATA_DIR/app-processes.tsv"
MODE_FILE="$DATA_DIR/app-mode"
PYTHON="$SAAS_DIR/api/.venv/bin/python"
MANAGE="$SAAS_DIR/api/manage.py"
VITE_BIN="$SAAS_DIR/web/node_modules/vite/bin/vite.js"
APP_URL="http://127.0.0.1:5187"
EXPECTED_SERVICES=(api worker worker-2 web)

usage() {
  cat <<'EOF'
Uso: ./run-app.sh [comando | opções]

Inicia PostgreSQL (55439), API (8094), workers e frontend (5187) e abre o app no Chromium.

Opções:
  --fixture       Inicia com provedores sintéticos (PROVIDER_MODE=fixture)
  --live          Inicia em modo real (PROVIDER_MODE=live)
  --restart       Reinicia os processos antes de abrir o navegador
  --app           Abre o Chromium em janela dedicada (--app)
  --no-browser    Inicia os serviços sem abrir o navegador
  --fg            Mantém os logs no terminal e encerra os serviços ao pressionar Ctrl+C
  -h, --help      Mostra esta ajuda

Comandos úteis:
  stop            Para API, workers e frontend (mantém PostgreSQL e dados)
  restart         Reinicia todos os processos e abre no Chromium
  status          Mostra o status dos processos
  logs            Acompanha os logs da API, frontend e workers
  mail            Mostra o último e-mail local de verificação/recuperação
  admin --email E Concede acesso administrativo a uma conta já cadastrada
  setup           Executa a configuração inicial das dependências
  test            Executa as suítes de testes Python, R e build do frontend
EOF
}

trim() {
  local s="$1"
  s="${s#"${s%%[![:space:]]*}"}"
  s="${s%"${s##*[![:space:]]}"}"
  printf '%s' "$s"
}

load_env() {
  mkdir -p "$DATA_DIR"
  chmod 700 "$DATA_DIR"

  # Não herda PGDATABASE/PGHOST/PGPORT de outros projetos no ambiente.
  local pg_var
  while IFS= read -r pg_var; do
    [[ -n "$pg_var" ]] && unset "$pg_var"
  done < <(compgen -e PG || true)

  # Lê saas/.env sem executar comandos shell.
  if [[ -f "$SAAS_DIR/.env" ]]; then
    local line key val
    while IFS= read -r line || [[ -n "$line" ]]; do
      line="$(trim "$line")"
      [[ -z "$line" || "$line" == \#* ]] && continue
      if [[ "$line" != *=* ]]; then
        echo "Linha inválida em saas/.env; use KEY=value, sem comandos shell." >&2
        exit 1
      fi
      key="$(trim "${line%%=*}")"
      val="$(trim "${line#*=}")"
      if [[ ! "$key" =~ ^[A-Za-z_][A-Za-z0-9_]*$ ]]; then
        echo "Chave inválida em saas/.env: $key" >&2
        exit 1
      fi
      if [[ "$val" == \"*\" && "$val" == *\" && ${#val} -ge 2 ]]; then
        val="${val:1:${#val}-2}"
      elif [[ "$val" == \'*\' && "$val" == *\' && ${#val} -ge 2 ]]; then
        val="${val:1:${#val}-2}"
      else
        val="${val%%[[:space:]]#*}"
        val="$(trim "$val")"
      fi
      export "$key=$val"
    done < "$SAAS_DIR/.env"
  fi

  export CHATLENS_DATABASE_URL="${CHATLENS_DATABASE_URL:-postgresql://127.0.0.1:55439/chatlens}"
  if [[ "$CHATLENS_DATABASE_URL" != "postgresql://127.0.0.1:55439/chatlens" && "$CHATLENS_DATABASE_URL" != "postgresql://localhost:55439/chatlens" ]]; then
    echo "Este launcher gerencia apenas o banco local isolado do Chatlens na porta 55439." >&2
    echo "Use os comandos manuais de implantação para outro banco." >&2
    exit 1
  fi

  export CHATLENS_DATA_DIR="$DATA_DIR"
  export CHATLENS_ENV="development"
  export PUBLIC_URL="${PUBLIC_URL:-$APP_URL}"
  export EMAIL_BACKEND="${EMAIL_BACKEND:-django.core.mail.backends.filebased.EmailBackend}"
  export UV_CACHE_DIR="${UV_CACHE_DIR:-/tmp/chatlens-uv-cache}"
}

ensure_postgres() {
  local pg_dir="$DATA_DIR/pg"
  if [[ ! -f "$pg_dir/PG_VERSION" ]]; then
    initdb -D "$pg_dir" --auth=trust --encoding=UTF8 --no-locale
  fi
  if ! pg_ctl -D "$pg_dir" status >/dev/null 2>&1; then
    pg_ctl -D "$pg_dir" -l "$DATA_DIR/postgres.log" -o "-p 55439 -h 127.0.0.1 -k /tmp" start
  fi
  local exists
  exists="$(psql -h 127.0.0.1 -p 55439 -d postgres -Atc "SELECT 1 FROM pg_database WHERE datname='chatlens'")"
  if [[ "$exists" != "1" ]]; then
    createdb -h 127.0.0.1 -p 55439 chatlens
  fi
}

pid_owned() {
  local pid="$1"
  local marker="$2"
  [[ -r "/proc/$pid/cmdline" ]] || return 1
  local cmd
  cmd="$(tr '\0' ' ' < "/proc/$pid/cmdline" 2>/dev/null || true)"
  [[ "$cmd" == *"$marker"* ]]
}

is_healthy() {
  local body
  body="$(curl -fsS --max-time 1 "$APP_URL/api/v1/health" 2>/dev/null)" || return 1
  [[ "$body" == *'"status":"ok"'* || "$body" == *'"status": "ok"'* ]]
}

any_service_running() {
  [[ -f "$STATE_FILE" ]] || return 1
  local name pid marker
  while IFS=$'\t' read -r name pid marker; do
    [[ -n "$pid" ]] || continue
    if pid_owned "$pid" "$marker"; then
      return 0
    fi
  done < "$STATE_FILE"
  return 1
}

all_services_running() {
  [[ -f "$STATE_FILE" ]] || return 1
  local expected name pid marker found
  for expected in "${EXPECTED_SERVICES[@]}"; do
    found=0
    while IFS=$'\t' read -r name pid marker; do
      if [[ "$name" == "$expected" ]] && pid_owned "$pid" "$marker"; then
        found=1
        break
      fi
    done < "$STATE_FILE"
    [[ "$found" == "1" ]] || return 1
  done
  return 0
}

stop_services() {
  local quiet="${1:-0}"
  if [[ -f "$STATE_FILE" ]]; then
    local name pid marker
    while IFS=$'\t' read -r name pid marker; do
      [[ -n "$pid" ]] || continue
      if pid_owned "$pid" "$marker"; then
        kill -TERM -- "-$pid" 2>/dev/null || true
      fi
    done < "$STATE_FILE"

    local i
    for ((i = 0; i < 60; i++)); do
      if ! any_service_running; then
        break
      fi
      sleep 0.2
    done

    while IFS=$'\t' read -r name pid marker; do
      [[ -n "$pid" ]] || continue
      if pid_owned "$pid" "$marker"; then
        kill -KILL -- "-$pid" 2>/dev/null || true
      fi
    done < "$STATE_FILE"
  fi

  rm -f "$STATE_FILE" "$MODE_FILE" "$DATA_DIR/processes.json" "$DATA_DIR/runtime_state.json"
  if [[ "$quiet" != "1" ]]; then
    echo "Processos da aplicação encerrados; PostgreSQL e dados persistidos foram mantidos."
  fi
}

run_setup() {
  local needed=(uv npm node Rscript R ffmpeg ffprobe initdb pg_ctl psql createdb curl setsid)
  local missing=()
  local tool
  for tool in "${needed[@]}"; do
    if ! command -v "$tool" >/dev/null 2>&1; then
      missing+=("$tool")
    fi
  done
  if [[ ${#missing[@]} -gt 0 ]]; then
    echo "Instale estes pré-requisitos primeiro: ${missing[*]}" >&2
    exit 1
  fi

  (
    cd "$ROOT_DIR"
    uv sync --project "$SAAS_DIR/api" --frozen
    npm ci --prefix "$SAAS_DIR/web"
    Rscript --vanilla "$SAAS_DIR/runtime/install.R" "$ROOT_DIR" "${CHATLENS_R_LIBRARY:-$DATA_DIR/r-library}" "${GENFLOW_BUILD_SOURCE:-}"
    ensure_postgres
    "$PYTHON" "$MANAGE" migrate --noinput
    "$PYTHON" "$MANAGE" bootstrap
    npm run --prefix "$SAAS_DIR/web" build
  )
  echo "Setup concluído. Inicie com: ./run-app.sh"
}

spawn_service() {
  local name="$1"
  local workdir="$2"
  local marker="$3"
  shift 3

  local log_file="$DATA_DIR/$name.log"
  local pid
  (
    cd "$workdir"
    setsid "$@" >>"$log_file" 2>&1 </dev/null &
    printf '%s\n' "$!"
  ) > "$DATA_DIR/.last.pid"
  pid="$(<"$DATA_DIR/.last.pid")"
  rm -f "$DATA_DIR/.last.pid"

  printf '%s\t%s\t%s\n' "$name" "$pid" "$marker" >> "$STATE_FILE"
  sleep 0.3
  if ! kill -0 "$pid" 2>/dev/null; then
    echo "Erro: $name não conseguiu iniciar; verifique saas/.data/$name.log" >&2
    return 1
  fi
}

start_services() {
  local fixture="$1"
  local live="$2"
  local restart="$3"

  if [[ ! -x "$PYTHON" || ! -f "$VITE_BIN" ]]; then
    echo "Dependências ainda não configuradas. Executando setup inicial..."
    run_setup
  fi

  local explicit_mode=""
  if [[ "$fixture" == "1" ]]; then
    explicit_mode="fixture"
  elif [[ "$live" == "1" ]]; then
    explicit_mode="live"
  fi
  local target_mode="${explicit_mode:-${PROVIDER_MODE:-live}}"

  if any_service_running; then
    local current_mode=""
    [[ -f "$MODE_FILE" ]] && current_mode="$(<"$MODE_FILE")"
    if [[ "$restart" == "1" ]]; then
      stop_services 0
    elif ! all_services_running || ! is_healthy; then
      echo "Processos incompletos ou indisponíveis detectados; reiniciando de forma limpa..."
      stop_services 1
    elif [[ -n "$explicit_mode" && "$current_mode" != "$explicit_mode" ]]; then
      echo "Reiniciando Chatlens para trocar provedores: ${current_mode:-desconhecido} -> $explicit_mode"
      stop_services 0
    else
      echo "Chatlens já está rodando: $APP_URL | providers=${current_mode:-$target_mode}"
      return 0
    fi
  fi

  export PROVIDER_MODE="$target_mode"
  ensure_postgres
  (
    cd "$ROOT_DIR"
    "$PYTHON" "$MANAGE" migrate --noinput
    "$PYTHON" "$MANAGE" check
  )

  rm -f "$STATE_FILE" "$MODE_FILE"
  : > "$STATE_FILE"

  on_start_error() {
    stop_services 1
    exit 1
  }
  trap on_start_error ERR INT TERM

  spawn_service "api" "$ROOT_DIR" "$MANAGE" "$PYTHON" "$MANAGE" runserver 127.0.0.1:8094 --noreload
  spawn_service "worker" "$ROOT_DIR" "$MANAGE" "$PYTHON" "$MANAGE" worker
  spawn_service "worker-2" "$ROOT_DIR" "$MANAGE" "$PYTHON" "$MANAGE" worker
  spawn_service "web" "$SAAS_DIR/web" "$SAAS_DIR/web/node_modules/vite" node "$VITE_BIN" --host 127.0.0.1

  local i
  for ((i = 0; i < 30; i++)); do
    if is_healthy; then
      trap - ERR INT TERM
      printf '%s\n' "$PROVIDER_MODE" > "$MODE_FILE"
      echo "Chatlens: $APP_URL | providers=$PROVIDER_MODE"
      return 0
    fi
    sleep 0.5
  done

  echo "Erro: tempo esgotado aguardando $APP_URL/api/v1/health; verifique saas/.data/*.log" >&2
  on_start_error
}

show_status() {
  local mode=""
  [[ -f "$MODE_FILE" ]] && mode="$(<"$MODE_FILE")"
  if [[ ! -f "$STATE_FILE" ]]; then
    echo "Chatlens parado."
    return 0
  fi

  local name pid marker state
  while IFS=$'\t' read -r name pid marker; do
    [[ -n "$name" ]] || continue
    if pid_owned "$pid" "$marker"; then
      state="running"
    else
      state="stopped"
    fi
    printf '%-10s pid=%-8s %s\n' "$name" "$pid" "$state"
  done < "$STATE_FILE"

  if [[ -n "$mode" ]]; then
    echo "providers: $mode | url: $APP_URL"
  fi
}

show_mail() {
  local latest=""
  if [[ -d "$DATA_DIR/mail" ]]; then
    latest="$(ls -1t "$DATA_DIR/mail"/*.log 2>/dev/null | head -n 1 || true)"
  fi
  if [[ -z "$latest" ]]; then
    echo "Nenhuma mensagem local de e-mail encontrada ainda." >&2
    exit 1
  fi
  cat "$latest"
}

run_admin() {
  local email=""
  while [[ $# -gt 0 ]]; do
    case "$1" in
      --email)
        shift
        email="${1:-}"
        ;;
      --email=*)
        email="${1#--email=}"
        ;;
      -*)
        echo "Opção desconhecida para admin: $1" >&2
        exit 2
        ;;
      *)
        email="$1"
        ;;
    esac
    shift || true
  done
  if [[ -z "$email" ]]; then
    echo "Uso: ./run-app.sh admin --email seu-email@example.com" >&2
    exit 2
  fi
  ensure_postgres
  (
    cd "$ROOT_DIR"
    "$PYTHON" "$MANAGE" bootstrap --admin-email "$email"
  )
}

run_tests() {
  export PROVIDER_MODE="fixture"
  ensure_postgres
  (
    cd "$ROOT_DIR"
    "$PYTHON" -m pytest -c "$SAAS_DIR/api/pyproject.toml" "$SAAS_DIR/api/tests" -q --tb=short
    Rscript --vanilla -e 'testthat::test_local(reporter="summary", stop_on_failure=TRUE)'
    npm run --prefix "$SAAS_DIR/web" build
  )
}

open_in_chromium() {
  local url="$1"
  local app_mode="$2"
  local browser=""

  if [[ -n "${CHATLENS_BROWSER:-}" ]]; then
    if command -v "$CHATLENS_BROWSER" >/dev/null 2>&1; then
      browser="$CHATLENS_BROWSER"
    else
      echo "Aviso: navegador CHATLENS_BROWSER ('$CHATLENS_BROWSER') não encontrado." >&2
      return 0
    fi
  else
    local candidate
    for candidate in chromium chromium-browser google-chrome google-chrome-stable; do
      if command -v "$candidate" >/dev/null 2>&1; then
        browser="$candidate"
        break
      fi
    done
  fi

  if [[ -z "${DISPLAY:-}" && -z "${WAYLAND_DISPLAY:-}" ]]; then
    echo "Sessão gráfica não detectada; abra manualmente: $url"
    return 0
  fi

  if [[ -n "$browser" ]]; then
    echo "Abrindo $url no $browser..."
    if [[ "$app_mode" == "1" ]]; then
      setsid "$browser" "--app=$url" </dev/null >/dev/null 2>&1 &
    else
      setsid "$browser" "$url" </dev/null >/dev/null 2>&1 &
    fi
    disown 2>/dev/null || true
    return 0
  fi

  if command -v xdg-open >/dev/null 2>&1; then
    echo "Chromium não encontrado; abrindo $url com xdg-open..."
    setsid xdg-open "$url" </dev/null >/dev/null 2>&1 &
    disown 2>/dev/null || true
    return 0
  fi

  echo "Chromium não encontrado no PATH. Abra manualmente: $url"
}

tail_logs() {
  local files=()
  local name
  for name in api.log web.log worker.log worker-2.log; do
    if [[ -f "$DATA_DIR/$name" ]]; then
      files+=("$DATA_DIR/$name")
    fi
  done
  if [[ ${#files[@]} -eq 0 ]]; then
    echo "Nenhum arquivo de log encontrado em $DATA_DIR." >&2
    exit 1
  fi
  tail -n 30 -F "${files[@]}"
}

load_env

case "${1:-}" in
  stop)
    stop_services 0
    exit 0
    ;;
  status)
    show_status
    exit 0
    ;;
  mail)
    show_mail
    exit 0
    ;;
  setup)
    run_setup
    exit 0
    ;;
  admin)
    shift
    run_admin "$@"
    exit 0
    ;;
  test)
    run_tests
    exit 0
    ;;
  logs)
    tail_logs
    exit 0
    ;;
  -h|--help)
    usage
    exit 0
    ;;
esac

fixture=0
live=0
restart=0
app_mode=0
open_browser=1
foreground=0

while [[ $# -gt 0 ]]; do
  case "$1" in
    start)
      ;;
    restart)
      restart=1
      ;;
    --fixture)
      fixture=1
      ;;
    --live)
      live=1
      ;;
    --restart)
      restart=1
      ;;
    --app)
      app_mode=1
      ;;
    --no-browser)
      open_browser=0
      ;;
    --fg|--foreground)
      foreground=1
      ;;
    -h|--help)
      usage
      exit 0
      ;;
    *)
      echo "Opção desconhecida: $1" >&2
      echo "Use ./run-app.sh --help para ver as opções disponíveis." >&2
      exit 2
      ;;
  esac
  shift
done

if [[ "$fixture" == "1" && "$live" == "1" ]]; then
  echo "Erro: use --fixture ou --live, não ambos." >&2
  exit 2
fi

start_services "$fixture" "$live" "$restart"

if [[ "$open_browser" == "1" ]]; then
  open_in_chromium "$APP_URL" "$app_mode"
fi

if [[ "$foreground" == "1" ]]; then
  echo "Acompanhando logs (pressione Ctrl+C para encerrar o Chatlens)..."
  cleanup() {
    echo ""
    stop_services 0
    exit 0
  }
  trap cleanup INT TERM
  tail_logs
else
  echo "Para ver logs: ./run-app.sh logs | Para parar: ./run-app.sh stop"
fi
