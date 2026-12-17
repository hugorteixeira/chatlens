import { useMemo, useState } from "react";
import { useQueryClient } from "@tanstack/react-query";
import {
  Check,
  Clock3,
  FileText,
  Globe2,
  Image as ImageIcon,
  KeyRound,
  Library,
  ListFilter,
  ArrowLeft,
  ChevronLeft,
  ChevronRight,
  LoaderCircle,
  Monitor,
  Plus,
  RefreshCw,
  Speech,
} from "lucide-react";
import {
  api,
  Badge,
  date,
  ErrorBox,
  errorText,
  Field,
  formData,
  Loading,
  Modal,
  number,
  Submit,
  useAction,
  useApi,
  useSession,
} from "../lib";
import type { Profile } from "../types";
import { ComboBox } from "../ui/ComboBox";
import "./providers.css";

const uses = {
  analysis: { label: "Análise de texto", unit: "4.000 bytes", icon: FileText },
  image: { label: "Descrição de imagens", unit: "imagem", icon: ImageIcon },
  audio: { label: "Transcrição de áudio", unit: "minuto", icon: Speech },
};
type Kind = keyof typeof uses;
type Service = {
  id: string;
  label: string;
  local: boolean;
  kinds: Kind[];
  configured: boolean;
  refreshable: boolean;
  can_refresh: boolean;
  keys: {
    names: string[];
    required: boolean;
    source: string;
    active: string;
  }[];
};
type Catalog = {
  providers: Service[];
  items: Profile[];
  genflow_version: string;
  catalog_explorer: boolean;
  provider_mode: string;
};
type Choice = { id: string; type: string; confirmed: boolean; tags?: string[] };
type Choices = { items: Choice[]; manual: boolean; updated_at: string | null };

const capabilityNames: Record<string, string> = {
  decision: "Decisão",
  classification: "Classificação",
  scoring: "Pontuação",
  rerank: "Reordenação",
  similarity: "Similaridade",
  structured_output: "Saída estruturada",
  "image.output": "Saída de imagem",
  "image.upscale": "Ampliação de imagem",
  "image.segment": "Segmentação de imagem",
  "image.detect": "Detecção de objetos",
  "video.output": "Saída de vídeo",
  "video.extend": "Extensão de vídeo",
  "video.upscale": "Ampliação de vídeo",
  "audio.output": "Saída de áudio",
  "audio.edit": "Edição de áudio",
  "audio.separate": "Separação de áudio",
  "audio.segmentation": "Segmentação de fala",
  "audio.vad": "Detecção de voz",
  "text.punctuation": "Pontuação de texto",
  "model3d.edit": "Edição 3D",
  "question.answer": "Perguntas e respostas",
  "world.generate": "Geração de mundos",
  translation: "Tradução",
  summarization: "Resumo",
  training: "Treinamento",
  research: "Pesquisa",
  agent: "Agente",
  workflow: "Fluxo de trabalho",
  robotics: "Robótica",
  computer_use: "Controle do computador",
  "text.generate": "Texto",
  vision: "Visão",
  reasoning: "Raciocínio",
  "audio.transcribe": "Transcrição",
  "audio.input": "Leitura de áudio",
  "video.input": "Leitura de vídeo",
  "image.generate": "Geração de imagem",
  "image.edit": "Edição de imagem",
  "audio.speak": "Síntese de voz",
  "audio.music": "Música",
  "audio.sfx": "Efeitos sonoros",
  "video.generate": "Geração de vídeo",
  "video.edit": "Edição de vídeo",
  "model3d.generate": "Geração 3D",
  tools: "Ferramentas",
  pdf: "PDF",
  instructions: "Direção de voz",
  reference_audio: "Voz de referência",
  diarization: "Identificação de falantes",
  lyrics: "Letra",
  embedding: "Embeddings",
  moderation: "Moderação",
  "audio.chat": "Conversa por voz",
  realtime: "Tempo real",
  "realtime.transcribe": "Transcrição em tempo real",
  rigging: "Rigging",
};

const pendingCapability: Record<Kind, string> = {
  analysis: "Texto a confirmar",
  image: "Visão a confirmar",
  audio: "Transcrição a confirmar",
};

function modelOption(item: Choice, kind: Kind) {
  const labels = item.tags?.map((tag) => capabilityNames[tag] ?? tag);
  return {
    id: item.id,
    label: item.id,
    tags: labels ?? (item.type === "Unknown" ? [] : [item.type]),
    pendingTag: item.confirmed ? undefined : pendingCapability[kind],
  };
}

const root = "/admin/providers";

export function AdminProviders() {
  const query = useApi<Catalog>(root);
  const [exploring, setExploring] = useState(false);
  const [checked, setChecked] = useState("");
  if (query.isPending) return <Loading label="Lendo o catálogo do Genflow…" />;
  if (!query.data)
    return (
      <section className="panel">
        <ErrorBox error={query.error} />
        <button className="button" onClick={() => void query.refetch()}>
          Tentar novamente
        </button>
      </section>
    );
  return (
    <div className="providers">
      <section className="panel">
        <div className="section-head">
          <h2>
            Catálogo do Genflow <Badge>v{query.data.genflow_version}</Badge>
          </h2>
          <div className="catalog-actions">
            {!exploring && (
              <button
                className="text-button"
                disabled={query.isFetching}
                onClick={async () => {
                  const result = await query.refetch();
                  setChecked(
                    result.error ? "" : new Date().toLocaleTimeString("pt-BR"),
                  );
                }}
              >
                <KeyRound size={15} />
                Reler credenciais
              </button>
            )}
            {query.data.catalog_explorer && (
              <button
                className="button secondary"
                onClick={() => setExploring(!exploring)}
              >
                {exploring ? <ArrowLeft size={15} /> : <Library size={15} />}
                {exploring ? "Voltar ao cadastro" : "Explorar catálogo"}
              </button>
            )}
          </div>
        </div>
        <ErrorBox error={query.error} />
        {exploring && <CatalogExplorer providers={query.data.providers} />}
        <div hidden={exploring}>
          <CatalogEditor catalog={query.data} checked={checked} />
        </div>
      </section>
      {!exploring && <RegisteredModels catalog={query.data} />}
    </div>
  );
}

function CatalogEditor({
  catalog,
  checked,
}: {
  catalog: Catalog;
  checked: string;
}) {
  const [kind, setKind] = useState<Kind>("analysis");
  const [selected, setSelected] = useState("");
  const [confirmAll, setConfirmAll] = useState(false);
  const [progress, setProgress] = useState("");
  const [summary, setSummary] = useState("");
  const [failures, setFailures] = useState<string[]>([]);
  const { workspace } = useSession();
  const client = useQueryClient();
  const services = catalog.providers.filter((s) => s.kinds.includes(kind));
  const service =
    services.find((s) => s.id === selected) ??
    services.find((s) => s.id === "openrouter" && s.configured) ??
    services.find((s) => s.configured && !s.local) ??
    services[0];
  const busy = Boolean(progress);
  const group = services.filter(
    (s) => s.local === service?.local && s.can_refresh,
  );
  const scope = service?.local ? "locais" : "externas";
  const url =
    root +
    "/models?" +
    new URLSearchParams({ kind, service: service?.id ?? "" });
  const models = useApi<Choices>(url, { enabled: !!service });
  function clearFeedback() {
    setSummary("");
    setFailures([]);
  }
  async function refresh(targets: Service[]) {
    setConfirmAll(false);
    clearFeedback();
    const errors: string[] = [];
    const updated = new Set<string>();
    for (const [index, target] of targets.entries()) {
      setProgress(
        `Atualizando ${target.label} · ${index + 1} de ${targets.length}`,
      );
      try {
        await api(root + "/refresh", {
          method: "POST",
          workspace: workspace.id,
          data: { kind, service: target.id },
        });
        updated.add(target.id);
      } catch (error) {
        errors.push(`${target.label} — ${errorText(error)}`);
      }
    }
    if (updated.size) {
      setProgress("Lendo as listas atualizadas…");
      await client.invalidateQueries({
        predicate: ({ queryKey }) => {
          const path = String(queryKey[1] ?? "");
          if (
            queryKey[0] !== workspace.id ||
            !path.startsWith(root + "/models?")
          )
            return false;
          const id = new URLSearchParams(path.split("?")[1]).get("service");
          return id === "*" || updated.has(id ?? "");
        },
      });
    }
    setFailures(errors);
    setSummary(
      targets.length === 1 && updated.size
        ? `Lista de ${targets[0].label} atualizada.`
        : `${updated.size} de ${targets.length} listas atualizadas.`,
    );
    setProgress("");
  }
  const modeTest = catalog.provider_mode === "fixture";
  return (
    <>
      <div className="catalog-sources">
        <Field label="Uso">
          <select
            value={kind}
            disabled={busy}
            onChange={(e) => {
              const next = e.target.value as Kind;
              setSelected(service?.kinds.includes(next) ? service.id : "");
              setKind(next);
              clearFeedback();
            }}
          >
            {Object.entries(uses).map(([k, use]) => (
              <option key={k} value={k}>
                {use.label}
              </option>
            ))}
          </select>
        </Field>
        <Field label="Serviço">
          <select
            value={service?.id ?? ""}
            disabled={busy || !service}
            onChange={(e) => {
              setSelected(e.target.value);
              clearFeedback();
            }}
          >
            {[false, true].map((local) => (
              <optgroup
                key={String(local)}
                label={local ? "Locais" : "Externos"}
              >
                {services
                  .filter((s) => s.local === local)
                  .map((s) => (
                    <option key={s.id} value={s.id}>
                      {s.label}
                      {!s.configured ? " · Sem credencial" : ""}
                    </option>
                  ))}
              </optgroup>
            ))}
          </select>
        </Field>
        <div className="catalog-actions">
          <button
            className="button secondary"
            disabled={busy || !service?.can_refresh}
            title={`Atualizar apenas a lista de ${service?.label ?? "modelos"}`}
            onClick={() => void refresh([service])}
          >
            <RefreshCw size={15} />
            Atualizar lista
          </button>
          <button
            className="button"
            disabled={busy || group.length === 0}
            onClick={() => setConfirmAll(true)}
          >
            {service?.local ? <Monitor size={15} /> : <Globe2 size={15} />}
            Atualizar {scope} ({group.length})
          </button>
        </div>
      </div>
      {service ? (
        <>
          <div className="catalog-meta">
            <div className="catalog-keys">
              <KeyRound size={14} />
              {service.keys.length === 0 && <span>Sem chave obrigatória</span>}
              {service.keys.map((key) => (
                <span key={key.names[0]}>
                  <code>{key.active || key.names.join(" ou ")}</code>
                  <Badge
                    state={
                      key.source
                        ? "succeeded"
                        : key.required
                          ? "needs_review"
                          : undefined
                    }
                  >
                    {key.source === "file"
                      ? ".Renviron"
                      : key.source
                        ? "Servidor"
                        : key.required
                          ? "Ausente"
                          : "Opcional"}
                  </Badge>
                </span>
              ))}
            </div>
            <span>
              <Clock3 size={14} />
              {models.isPending
                ? "Lendo lista…"
                : models.data?.updated_at
                  ? `Atualizada em ${date(models.data.updated_at, true)}`
                  : service.refreshable
                    ? "Sem atualização registrada"
                    : "Lista definida pelo Genflow"}
            </span>
          </div>
          {modeTest && (
            <p className="catalog-hint">
              Modo de testes. A atualização de listas está disponível no modo
              real.
            </p>
          )}
          {!service.configured && (
            <div className="notice">
              Configure a credencial indicada no .Renviron do servidor e clique
              em “Reler credenciais”. O modelo ficará indisponível até a
              configuração.
            </div>
          )}
          <div role="status" aria-live="polite">
            {checked && !progress && !summary && (
              <p className="catalog-result">
                <Check size={15} />
                Credenciais relidas às {checked}.
              </p>
            )}
            {(progress || summary) && (
              <p className="catalog-result">
                {busy ? (
                  <LoaderCircle size={15} className="spin" />
                ) : failures.length === 0 ? (
                  <Check size={15} />
                ) : null}
                {progress || summary}
              </p>
            )}
          </div>
          {failures.length > 0 && (
            <div className="notice error" role="alert">
              <div>
                {failures.map((failure) => (
                  <div key={failure}>{failure}</div>
                ))}
                As listas que falharam mantêm os dados anteriores.
              </div>
            </div>
          )}
          <ErrorBox error={models.error} />
          <ModelEditor
            key={url}
            service={service}
            kind={kind}
            profiles={catalog.items}
            choices={models.data}
            busy={busy || models.isFetching}
          />
        </>
      ) : (
        <div className="notice">
          Nenhum serviço compatível com este uso no Genflow.
        </div>
      )}
      {confirmAll && (
        <Modal
          title={`Atualizar listas ${scope}?`}
          onClose={() => setConfirmAll(false)}
        >
          <p>
            O Genflow vai consultar os {group.length} serviços{" "}
            {service.local ? "locais" : "externos"} disponíveis para{" "}
            {uses[kind].label.toLowerCase()}.
          </p>
          <p className="catalog-group">
            {group.map((s) => s.label).join(" · ")}
          </p>
          <p>
            Os cadastros e preços do Chatlens serão mantidos. A atualização
            consulta apenas os catálogos.
          </p>
          <div className="form-actions">
            <button className="button" onClick={() => setConfirmAll(false)}>
              Cancelar
            </button>
            <button
              className="button primary"
              onClick={() => void refresh(group)}
            >
              Atualizar listas
            </button>
          </div>
        </Modal>
      )}
    </>
  );
}

function ModelEditor({
  service,
  kind,
  choices,
  profiles,
  busy,
}: {
  service: Service;
  kind: Kind;
  choices?: Choices;
  profiles: Profile[];
  busy: boolean;
}) {
  const action = useAction();
  const [manual, setManual] = useState(false);
  const [model, setModel] = useState("");
  const [customName, setCustomName] = useState<string | null>(null);
  const current = choices?.items.find((item) => item.id === model);
  const value = manual ? model.trim() : (current?.id ?? "");
  const existing = profiles.find(
    (p) => p.kind === kind && p.service === service.id && p.model === value,
  );
  function choose(id: string) {
    setModel(id);
    setCustomName(null);
    action.setError("");
  }
  return (
    <form
      className="catalog-editor"
      onSubmit={async (e) => {
        const data = formData(e);
        if (!value || busy || existing || action.pending) return;
        const result = await action.run<Catalog>(
          root,
          {
            name: data.name,
            kind,
            model: value,
            service: service.id,
            credits_per_unit: Number(data.credits),
            context_chars: Number(data.context ?? 32000),
          },
          "POST",
          "Modelo cadastrado no Chatlens.",
        );
        if (result) {
          choose("");
          setManual(false);
        }
      }}
    >
      <div className="catalog-model-heading">
        <label htmlFor={manual ? "model-manual" : "model-select"}>
          Modelo
          {choices && <small>{number(choices.items.length)} na lista</small>}
        </label>
        {choices?.manual && (
          <button
            type="button"
            className="text-button"
            onClick={() => {
              choose("");
              setManual(!manual);
            }}
          >
            {manual ? "Escolher na lista" : "Informar ID manualmente"}
          </button>
        )}
      </div>
      {manual ? (
        <input
          id="model-manual"
          autoComplete="off"
          maxLength={160}
          value={model}
          required
          onChange={(e) => choose(e.target.value)}
          placeholder="ID do modelo no serviço"
        />
      ) : (
        <ComboBox
          id="model-select"
          label="Modelo"
          listLabel="Modelos"
          items={(choices?.items ?? []).map((item) => modelOption(item, kind))}
          value={value}
          onChange={choose}
          placeholder={
            !choices
              ? "Carregando modelos…"
              : choices.items.length
                ? "Buscar ou selecionar um modelo"
                : "Nenhum modelo na lista"
          }
          disabled={busy || action.pending || !choices?.items.length}
        />
      )}
      {choices && !manual && !choices.items.length && (
        <p className="catalog-hint">
          Nenhum modelo encontrado para este uso.
          {service.can_refresh
            ? " Atualize a lista ou escolha outro serviço."
            : ""}
        </p>
      )}
      {kind === "image" && current && !current.confirmed && (
        <p className="catalog-hint">
          O Genflow ainda não confirmou se este modelo aceita imagens.
        </p>
      )}
      {existing && (
        <p className="catalog-hint">
          Já cadastrado como “{existing.name}”.{" "}
          {existing.enabled ? "" : "Você pode ativá-lo abaixo."}
        </p>
      )}
      <div className="catalog-config">
        <Field label="Nome no Chatlens">
          <input
            autoComplete="off"
            name="name"
            maxLength={120}
            required
            placeholder="Nome exibido na seleção"
            value={customName ?? value.slice(0, 120)}
            onChange={(e) => setCustomName(e.target.value)}
          />
        </Field>
        <Field label={`Créditos por ${uses[kind].unit}`}>
          <input
            name="credits"
            type="number"
            min={1}
            max={10000}
            step={1}
            defaultValue={1}
            required
          />
        </Field>
        {kind === "analysis" && (
          <Field label="Limite de entrada (bytes)">
            <input
              name="context"
              type="number"
              min={8000}
              max={48000}
              step={1}
              defaultValue={32000}
              required
            />
          </Field>
        )}
        <Submit
          pending={action.pending}
          disabled={!value || !!existing || busy || !choices}
        >
          {!action.pending && <Plus size={16} />}Cadastrar modelo
        </Submit>
      </div>
      <ErrorBox error={action.error} />
    </form>
  );
}

function RegisteredModels({ catalog }: { catalog: Catalog }) {
  const action = useAction();
  const [filter, setFilter] = useState("");
  const rows = catalog.items.filter((p) =>
    [p.name, p.service, p.model, uses[p.kind as Kind].label]
      .join(" ")
      .toLowerCase()
      .includes(filter.trim().toLowerCase()),
  );
  return (
    <section className="panel">
      <div className="section-head">
        <h2>
          Modelos cadastrados <Badge>{catalog.items.length}</Badge>
        </h2>
        {catalog.items.length > 0 && (
          <input
            className="catalog-filter"
            type="search"
            aria-label="Filtrar modelos cadastrados"
            value={filter}
            onChange={(e) => setFilter(e.target.value)}
            placeholder="Filtrar por nome, serviço ou uso"
          />
        )}
      </div>
      <ErrorBox error={action.error} />
      {!rows.length && (
        <p className="catalog-empty">
          {filter
            ? "Nenhum modelo corresponde ao filtro."
            : "Cadastre um modelo acima para disponibilizá-lo no Chatlens."}
        </p>
      )}
      {rows.map((p) => {
        const use = uses[p.kind as Kind];
        const service =
          catalog.providers.find((s) => s.id === p.service)?.label ??
          (p.service === "fixture" ? "Teste" : p.service);
        return (
          <article className="profile-row" key={p.id}>
            <div className="profile-title">
              <span>
                <use.icon size={17} />
              </span>
              <div>
                <strong>{p.name}</strong>
                <small>
                  {service}
                  {p.model !== p.name && ` · ${p.model}`}
                </small>
              </div>
            </div>
            <div className="profile-kind">
              {use.label}
              <small>
                {number(p.credits_per_unit)}{" "}
                {p.credits_per_unit === 1 ? "crédito" : "créditos"} por{" "}
                {use.unit}
              </small>
            </div>
            <div className="profile-state">
              <Badge
                state={
                  p.available
                    ? "succeeded"
                    : p.enabled
                      ? "needs_review"
                      : "cancelled"
                }
              >
                {p.available
                  ? "Disponível"
                  : p.enabled
                    ? "Indisponível"
                    : "Desativado"}
              </Badge>
              {p.enabled && !p.available && <small>{p.reason}</small>}
            </div>
            <button
              className="button small"
              disabled={action.pending}
              aria-label={`${p.enabled ? "Desativar" : "Ativar"} ${p.name}`}
              onClick={() =>
                void action.run(
                  `${root}/${p.id}`,
                  { enabled: !p.enabled },
                  "PATCH",
                  "Disponibilidade atualizada.",
                )
              }
            >
              {p.enabled ? "Desativar" : "Ativar"}
            </button>
          </article>
        );
      })}
    </section>
  );
}

type CatalogItem = Choice & {
  service: string;
  canonical_id: string;
  operations: string[];
  tags: string[];
  pending_tags: string[];
};

function normalizeTerm(text: string) {
  return text.normalize("NFD").replace(/\p{M}/gu, "").toLowerCase().trim();
}
const capabilityLabel = (id: string) => capabilityNames[id] ?? id;
const pageSize = 12;

function CatalogExplorer({ providers }: { providers: Service[] }) {
  const [service, setService] = useState("*");
  const [tag, setTag] = useState("*");
  const [search, setSearch] = useState("");
  const [page, setPage] = useState(0);
  const refresh = useAction();
  const query = useApi<{ items: CatalogItem[] }>(
    root + "/models?kind=catalog&service=*",
  );
  const provider = providers.find((p) => p.id === service);
  const services = useMemo(
    () => new Map(providers.map((p) => [p.id, p.label])),
    [providers],
  );
  const index = useMemo(
    () =>
      (query.data?.items ?? []).map((item) => ({
        item,
        term: normalizeTerm(
          [
            item.id,
            item.canonical_id,
            item.service,
            services.get(item.service),
            ...item.tags,
            ...item.tags.map(capabilityLabel),
          ].join(" "),
        ),
      })),
    [query.data, services],
  );
  const available = useMemo(
    () =>
      service === "*" ? index : index.filter((r) => r.item.service === service),
    [index, service],
  );
  const filters = useMemo(() => {
    const counts = new Map<string, number>();
    for (const { item } of available) {
      for (const id of item.tags.length ? item.tags : ["?"])
        counts.set(id, (counts.get(id) ?? 0) + 1);
    }
    return [
      { id: "*", label: "Todas as capacidades", tag: number(available.length) },
      ...Array.from(counts, ([id, n]) => ({
        id,
        label: id === "?" ? "Sem confirmação" : capabilityLabel(id),
        tag: number(n),
      })).sort((a, b) => a.label.localeCompare(b.label, "pt-BR")),
    ];
  }, [available]);
  const active = filters.some((f) => f.id === tag) ? tag : "*";
  const term = normalizeTerm(search);
  const results = available.filter(
    ({ item, term: value }) =>
      (active === "*" ||
        (active === "?" ? !item.tags.length : item.tags.includes(active))) &&
      (!term || value.includes(term)),
  );
  const pages = Math.max(1, Math.ceil(results.length / pageSize));
  const current = Math.min(page, pages - 1);
  if (query.isPending)
    return <Loading label="Lendo as capacidades dos modelos…" />;
  if (!query.data)
    return (
      <>
        <ErrorBox error={query.error} />
        <button className="button" onClick={() => void query.refetch()}>
          Tentar novamente
        </button>
      </>
    );
  return (
    <section className="catalog-explorer" aria-label="Todos os modelos">
      <div className="explorer-filters">
        <Field label="Serviço">
          <select
            value={service}
            onChange={(e) => {
              setService(e.target.value);
              setTag("*");
              setPage(0);
              refresh.setError("");
            }}
            disabled={refresh.pending}
          >
            <option value="*">Todos os serviços</option>
            {providers.map((p) => (
              <option key={p.id} value={p.id}>
                {p.label}
              </option>
            ))}
          </select>
        </Field>
        <div>
          <label htmlFor="explorer-capability">Capacidade</label>
          <ComboBox
            id="explorer-capability"
            label="Capacidade"
            listLabel="Capacidades"
            icon={ListFilter}
            items={filters}
            value={active}
            onChange={(id) => {
              setTag(id);
              setPage(0);
            }}
            placeholder="Todas as capacidades"
          />
        </div>
        <Field label="Buscar no catálogo">
          <input
            type="search"
            placeholder="Modelo, serviço ou tag"
            value={search}
            onChange={(e) => {
              setSearch(e.target.value);
              setPage(0);
            }}
          />
        </Field>
      </div>
      <div className="explorer-summary">
        <span role="status">
          <strong>{number(results.length)}</strong>{" "}
          {results.length === 1 ? "modelo" : "modelos"} ·{" "}
          {number(results.filter((r) => r.item.operations.length).length)} com
          integração no Genflow
        </span>
        {provider?.refreshable && (
          <button
            className="text-button"
            disabled={!provider.can_refresh || refresh.pending}
            title={
              provider.can_refresh
                ? "Atualizar este catálogo"
                : "Verifique as credenciais e o modo do servidor"
            }
            onClick={() =>
              void refresh.run(
                root + "/refresh",
                { service, kind: "catalog" },
                "POST",
                `Lista de ${provider.label} atualizada.`,
              )
            }
          >
            <RefreshCw size={14} className={refresh.pending ? "spin" : ""} />
            {refresh.pending ? "Atualizando…" : `Atualizar ${provider.label}`}
          </button>
        )}
      </div>
      <ErrorBox error={query.error || refresh.error} />
      {results.length === 0 ? (
        <p className="catalog-empty">
          {available.length
            ? "Nenhum modelo corresponde aos filtros."
            : "Sem modelos em catálogo salvo para este serviço."}
        </p>
      ) : (
        <ul className="explorer-list">
          {results
            .slice(current * pageSize, (current + 1) * pageSize)
            .map(({ item }) => (
              <li key={item.service + "/" + item.id}>
                <div>
                  <strong>{item.id}</strong>
                  <small>
                    {services.get(item.service)}
                    {item.canonical_id !== item.id
                      ? " · " + item.canonical_id
                      : ""}
                  </small>
                </div>
                <div>
                  <div className="combo-tags">
                    {item.tags.map((id) => (
                      <span key={id}>{capabilityLabel(id)}</span>
                    ))}
                    {item.pending_tags.map((id) => (
                      <span key={id} className="combo-pending">
                        {capabilityLabel(id)} a confirmar
                      </span>
                    ))}
                    {!item.tags.length && !item.pending_tags.length && (
                      <span className="combo-pending">Sem confirmação</span>
                    )}
                  </div>
                  <small>
                    {item.operations.length
                      ? "Genflow · " +
                        item.operations.map(capabilityLabel).join(", ")
                      : "Sem integração confirmada no Genflow"}
                  </small>
                </div>
              </li>
            ))}
        </ul>
      )}
      {pages > 1 && (
        <div className="explorer-pages">
          <button
            className="button secondary"
            disabled={!current}
            onClick={() => setPage(current - 1)}
            aria-label="Página anterior"
          >
            <ChevronLeft size={16} />
          </button>
          <span>
            Página {current + 1} de {pages}
          </span>
          <button
            className="button secondary"
            disabled={current === pages - 1}
            onClick={() => setPage(current + 1)}
            aria-label="Próxima página"
          >
            <ChevronRight size={16} />
          </button>
        </div>
      )}
    </section>
  );
}
