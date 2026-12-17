import { useEffect, useRef, useState } from "react";
import {
  Link,
  useNavigate,
  useParams,
  useSearchParams,
} from "react-router-dom";
import { useInfiniteQuery } from "@tanstack/react-query";
import { useVirtualizer } from "@tanstack/react-virtual";
import {
  ArrowLeft,
  ArrowUpRight,
  Download,
  FileArchive,
  Pencil,
  Image,
  Layers3,
  MessageSquare,
  Mic,
  Plus,
  Search,
  ShieldCheck,
  Sparkles,
  Trash2,
  Users,
  X,
} from "lucide-react";
import {
  api,
  API,
  Avatar,
  Badge,
  contactKinds,
  date,
  Empty,
  ErrorBox,
  Field,
  formData,
  IconTile,
  Loading,
  Modal,
  number,
  PageHead,
  Submit,
  useAction,
  useApi,
  useSession,
} from "../lib";
import type {
  Conversation,
  Contact,
  ImportItem,
  Message,
  Page,
  Snapshot,
  Timeline,
} from "../types";
import { ContactSelect } from "../ui/ContactSelect";
import { ImportModal } from "./Import";
import { RunModal } from "./Run";

export function ConversationsPage() {
  const [params, setParams] = useSearchParams();
  const [search, setSearch] = useState(params.get("search") ?? "");
  const [purpose, setPurpose] = useState("");
  const contactId = params.get("contact_id") ?? "";
  const [upload, setUpload] = useState(false);
  const [cursor, setCursor] = useState("");
  const paramSearch = params.get("search") ?? "";
  useEffect(() => {
    setSearch(paramSearch);
    setCursor("");
  }, [paramSearch]);
  const contacts = useApi<Page<Contact>>("/contacts?limit=100");
  const query = useApi<Page<Conversation>>(
    `/conversations?search=${encodeURIComponent(search)}&purpose=${purpose}&contact_id=${encodeURIComponent(contactId)}&cursor=${cursor}`,
  );
  const { workspace } = useSession();
  const activeContact = contacts.data?.items.find((c) => c.id === contactId);
  const hasFilters = Boolean(search || purpose || contactId);
  function setContactFilter(next: string) {
    const updated = new URLSearchParams(params);
    if (next) updated.set("contact_id", next);
    else updated.delete("contact_id");
    setParams(updated, { replace: true });
    setCursor("");
  }
  function clearFilters() {
    setSearch("");
    setPurpose("");
    setCursor("");
    const updated = new URLSearchParams(params);
    updated.delete("contact_id");
    updated.delete("search");
    setParams(updated, { replace: true });
  }
  return (
    <>
      <PageHead
        eyebrow="SEU ACERVO"
        title="Conversas"
        description="Histórias e contextos, cada um no seu lugar."
      >
        <button
          className="button primary"
          disabled={workspace.role === "viewer"}
          onClick={() => setUpload(true)}
        >
          <Plus size={18} />
          Importar conversa
        </button>
      </PageHead>
      <div className="toolbar">
        <div className="segmented" aria-label="Contexto">
          {[
            ["", "Todas"],
            ["personal", "Pessoais"],
            ["business", "Trabalho"],
          ].map(([value, label]) => (
            <button
              key={value}
              className={purpose === value ? "selected" : ""}
              onClick={() => {
                setPurpose(value);
                setCursor("");
              }}
            >
              {label}
            </button>
          ))}
        </div>
        <div className="toolbar-filters">
          <select
            className="toolbar-select"
            aria-label="Filtrar por contato"
            value={contactId}
            onChange={(e) => setContactFilter(e.target.value)}
          >
            <option value="">Todos os contatos</option>
            <option value="none">Sem contato</option>
            {contacts.data?.items.map((c) => (
              <option key={c.id} value={c.id}>
                {c.name}
              </option>
            ))}
          </select>
          <div className="search-field">
            <Search size={17} />
            <input
              placeholder="Buscar conversa ou contato…"
              aria-label="Filtrar conversas"
              value={search}
              onChange={(e) => {
                setSearch(e.target.value);
                setCursor("");
              }}
            />
          </div>
        </div>
      </div>
      {activeContact && (
        <div className="context-bar contact-filter-bar">
          <div className="contact-filter-info">
            <Avatar name={activeContact.name} size="md" />
            <div>
              <div className="conversation-contact-title">
                <strong>{activeContact.name}</strong>
                <Badge>
                  {contactKinds[activeContact.kind] ?? activeContact.kind}
                </Badge>
              </div>
              {activeContact.notes && <p>{activeContact.notes}</p>}
            </div>
          </div>
          <div className="conversation-contact-actions">
            <Link className="button small" to="/contacts">
              Gerenciar contatos
            </Link>
            <button
              className="button small"
              onClick={() => setContactFilter("")}
            >
              <X size={14} />
              Mostrar todas
            </button>
          </div>
        </div>
      )}
      <ErrorBox error={query.error} />
      {query.isPending ? (
        <Loading />
      ) : query.data?.items.length ? (
        <>
          <div className="conversation-grid">
            {query.data.items.map((c) => (
              <Link
                to={`/conversations/${c.id}`}
                className="conversation-card card-interactive"
                key={c.id}
              >
                <div className="card-top">
                  <IconTile
                    tone={c.purpose === "business" ? "warm" : "accent"}
                    size="md"
                  >
                    <MessageSquare size={18} />
                  </IconTile>
                  <Badge>
                    {c.purpose === "business" ? "Trabalho" : "Pessoal"}
                  </Badge>
                  <ArrowUpRight className="row-arrow" size={16} />
                </div>
                <h2>{c.title}</h2>
                {c.contact && (
                  <span className="card-contact">
                    <Users size={13} />
                    <strong>{c.contact.name}</strong>
                    <span>
                      · {contactKinds[c.contact.kind] ?? c.contact.kind}
                    </span>
                  </span>
                )}
                <p>
                  {c.latest_snapshot?.summary.participants.join(" · ") ||
                    "Pronta para receber uma importação"}
                </p>
                <div className="card-metrics">
                  <span>
                    <MessageSquare size={15} />
                    {number(c.latest_snapshot?.summary.message_count ?? 0)}{" "}
                    mensagens
                  </span>
                  <span>
                    <Layers3 size={15} />
                    {c.import_count} arquivos
                  </span>
                </div>
                <div className="card-footer">
                  <span>{date(c.created_at)}</span>
                  {c.latest_snapshot?.pseudonymized && (
                    <ShieldCheck size={15} aria-label="Com pseudônimos" />
                  )}
                </div>
              </Link>
            ))}
          </div>
          <div className="pagination">
            {cursor && (
              <button className="button" onClick={() => setCursor("")}>
                Primeira página
              </button>
            )}
            {query.data.next_cursor && (
              <button
                className="button"
                onClick={() => setCursor(query.data!.next_cursor!)}
              >
                Próxima página
              </button>
            )}
          </div>
        </>
      ) : (
        <section className="panel">
          <Empty
            title={
              hasFilters
                ? "Nenhuma conversa encontrada"
                : "Suas conversas merecem contexto"
            }
            description={
              hasFilters
                ? "Tente outro termo, contexto ou contato."
                : "Importe a primeira conversa para começar. Você pode manter usos pessoais e profissionais no mesmo workspace."
            }
          >
            {hasFilters ? (
              <button className="button" onClick={clearFilters}>
                Limpar filtros
              </button>
            ) : (
              <button
                className="button secondary"
                onClick={() => setUpload(true)}
              >
                Importar conversa
              </button>
            )}
          </Empty>
        </section>
      )}
      {upload && <ImportModal onClose={() => setUpload(false)} />}
    </>
  );
}

export function ConversationPage() {
  const { id } = useParams();
  const [params] = useSearchParams();
  const query = useApi<Conversation>(`/conversations/${id}`, {
    interval: 4000,
  });
  const { workspace } = useSession();
  const navigate = useNavigate();
  const [snapshotId, setSnapshotId] = useState(params.get("snapshot") ?? "");
  const [tab, setTab] = useState("messages");
  const [upload, setUpload] = useState(false);
  const [run, setRun] = useState<"analysis" | "processing" | null>(null);
  const [deleting, setDeleting] = useState(false);
  const [editing, setEditing] = useState(false);
  const action = useAction();
  const conversation = query.data;
  const snapshot =
    conversation?.snapshots?.find((s) => s.id === snapshotId) ??
    conversation?.latest_snapshot;
  if (query.isPending) return <Loading />;
  if (!conversation)
    return <ErrorBox error={query.error ?? "Conversa não encontrada."} />;
  return (
    <>
      <Link className="back-link" to="/conversations">
        <ArrowLeft size={16} />
        Conversas
      </Link>
      <PageHead
        title={conversation.title}
        description={
          snapshot
            ? `${number(snapshot.summary.message_count)} mensagens · ${snapshot.summary.participants.length} participantes`
            : "Escolha uma importação para explorar."
        }
      >
        <button
          className="icon-button"
          onClick={() => setEditing(true)}
          disabled={workspace.role === "viewer"}
          aria-label="Editar conversa"
        >
          <Pencil size={17} />
        </button>
        <button
          className="button"
          onClick={() => setUpload(true)}
          disabled={workspace.role === "viewer"}
        >
          <Plus size={16} />
          Adicionar arquivo
        </button>
        <button
          className="button primary"
          onClick={() => setRun("analysis")}
          disabled={!snapshot || workspace.role === "viewer"}
        >
          <Sparkles size={17} />
          Nova análise
        </button>
      </PageHead>
      {conversation.contact ? (
        <div className="context-bar conversation-contact-bar">
          <div className="conversation-contact-info">
            <Avatar name={conversation.contact.name} size="md" />
            <div>
              <div className="conversation-contact-title">
                <strong>{conversation.contact.name}</strong>
                <Badge>
                  {contactKinds[conversation.contact.kind] ??
                    conversation.contact.kind}
                </Badge>
              </div>
              <p>
                {conversation.contact.notes
                  ? conversation.contact.notes
                  : "Sem notas cadastradas. Adicione notas em Contatos para usar como contexto nas análises."}
              </p>
            </div>
          </div>
          <div className="conversation-contact-actions">
            <Link
              className="button small"
              to={`/conversations?contact_id=${conversation.contact.id}`}
            >
              Ver conversas
            </Link>
            {workspace.role !== "viewer" && (
              <button className="button small" onClick={() => setEditing(true)}>
                Alterar contato
              </button>
            )}
          </div>
        </div>
      ) : (
        workspace.role !== "viewer" && (
          <div className="context-bar subtle conversation-contact-bar empty-contact">
            <div className="conversation-contact-info">
              <Users size={16} />
              <span>
                Nenhum contato vinculado. Vincule um contato para agrupar
                conversas e usar notas de contexto nas análises.
              </span>
            </div>
            <button className="button small" onClick={() => setEditing(true)}>
              Vincular contato
            </button>
          </div>
        )
      )}
      <div className="context-bar snapshot-bar">
        <div>
          <Layers3 size={19} />
          <label>
            <span>VERSÃO DA CONVERSA</span>
            <select
              value={snapshot?.id ?? ""}
              onChange={(e) => setSnapshotId(e.target.value)}
              aria-label="Versão da conversa"
            >
              {conversation.snapshots?.map((s, i) => (
                <option key={s.id} value={s.id}>
                  {i === 0 ? "Mais recente · " : ""}
                  {date(s.created_at, true)} ·{" "}
                  {s.parent_id ? "Processada" : "Original"}
                  {s.pseudonymized ? " · Pseudônimos" : ""}
                </option>
              ))}
              {!snapshot && <option>Aguardando importação</option>}
            </select>
          </label>
        </div>
        <div className="snapshot-actions">
          <button
            className="button small"
            onClick={() => setRun("processing")}
            disabled={!snapshot || workspace.role === "viewer"}
          >
            <Mic size={15} />
            Preparar mídias
          </button>
          {snapshot && (
            <a
              className="icon-button"
              href={`${API}/snapshots/${snapshot.id}/export?workspace_id=${workspace.id}`}
              aria-label="Exportar conversa"
            >
              <Download size={18} />
            </a>
          )}
          <button
            className="icon-button danger-text"
            onClick={() => setDeleting(true)}
            disabled={workspace.role === "viewer"}
            aria-label="Excluir conversa"
          >
            <Trash2 size={17} />
          </button>
        </div>
      </div>
      <div className="tabs" role="tablist">
        {[
          ["messages", "Mensagens"],
          ["timeline", "Ao longo do tempo"],
          ["imports", `Importações (${conversation.import_count})`],
        ].map(([value, label]) => (
          <button
            role="tab"
            aria-selected={tab === value}
            className={tab === value ? "active" : ""}
            key={value}
            onClick={() => setTab(value)}
          >
            {label}
          </button>
        ))}
      </div>
      {tab === "messages" &&
        (snapshot ? (
          <MessageReader snapshotId={snapshot.id} />
        ) : (
          <section className="panel">
            <Empty
              title="A conversa está a caminho"
              description="Acompanhe a importação na área de atividades. Esta página será atualizada quando terminar."
            >
              <Link className="button" to="/jobs">
                Ver atividades
              </Link>
            </Empty>
          </section>
        ))}
      {tab === "timeline" && snapshot && <TimelineView snapshot={snapshot} />}
      {tab === "imports" && <ImportsView id={conversation.id} />}
      {upload && (
        <ImportModal
          conversation={conversation}
          onClose={() => setUpload(false)}
        />
      )}
      {run && snapshot && (
        <RunModal
          kind={run}
          snapshot={snapshot}
          conversation={conversation}
          onClose={() => setRun(null)}
        />
      )}
      {editing && (
        <ConversationEditor
          conversation={conversation}
          onClose={() => setEditing(false)}
        />
      )}
      {deleting && (
        <Modal
          title="Excluir esta conversa?"
          onClose={() => setDeleting(false)}
        >
          <p>
            As importações, mídias e análises de{" "}
            <strong>{conversation.title}</strong> serão removidas. Trabalhos em
            andamento serão cancelados. Registros de consumo permanecem
            separados para o histórico de cobrança.
          </p>
          <ErrorBox error={action.error} />
          <div className="modal-actions">
            <button className="button" onClick={() => setDeleting(false)}>
              Manter conversa
            </button>
            <button
              className="button danger"
              disabled={action.pending}
              onClick={async () => {
                const result = await action.run(
                  `/conversations/${conversation.id}`,
                  undefined,
                  "DELETE",
                  "Conversa excluída.",
                );
                if (result) navigate("/conversations");
              }}
            >
              Excluir conversa
            </button>
          </div>
        </Modal>
      )}
    </>
  );
}

export function MessageReader({
  snapshotId,
  ordinal,
}: {
  snapshotId: string;
  ordinal?: number;
}) {
  const { workspace } = useSession();
  const [search, setSearch] = useState("");
  const parent = useRef<HTMLDivElement>(null);
  const query = useInfiniteQuery({
    queryKey: [workspace.id, "messages", snapshotId, search, ordinal],
    initialPageParam: "",
    queryFn: ({ pageParam, signal }) =>
      api<Page<Message>>(
        `/messages?snapshot_id=${snapshotId}&search=${encodeURIComponent(search)}&cursor=${pageParam}${ordinal ? `&ordinal=${ordinal}` : ""}`,
        { workspace: workspace.id, signal },
      ),
    getNextPageParam: (last) => last.next_cursor ?? undefined,
  });
  const messages = query.data?.pages.flatMap((p) => p.items) ?? [];
  const virtual = useVirtualizer({
    count: messages.length,
    getScrollElement: () => parent.current,
    estimateSize: () => 130,
    overscan: 6,
  });
  return (
    <section className="panel reader-panel">
      <div className="reader-toolbar">
        <span>
          <MessageSquare size={17} />
          {ordinal ? `Contexto da mensagem #${ordinal}` : "Leitor da conversa"}
        </span>
        {!ordinal && (
          <div className="search-field">
            <Search size={16} />
            <input
              aria-label="Buscar nas mensagens"
              placeholder="Buscar mensagem ou pessoa…"
              value={search}
              onChange={(e) => setSearch(e.target.value)}
            />
          </div>
        )}
      </div>
      <ErrorBox error={query.error} />
      {query.isPending ? (
        <Loading />
      ) : messages.length === 0 ? (
        <Empty
          title="Nenhuma mensagem encontrada"
          description="Experimente outro termo de busca."
        />
      ) : (
        <>
          <div
            className="message-scroll"
            ref={parent}
            tabIndex={0}
            aria-label="Mensagens da conversa"
          >
            <div
              style={{
                height: `${virtual.getTotalSize()}px`,
                position: "relative",
              }}
            >
              {virtual.getVirtualItems().map((item) => {
                const m = messages[item.index];
                return (
                  <article
                    className={`message-item ${m.ordinal === ordinal ? "focused" : ""}`}
                    key={m.id}
                    data-index={item.index}
                    ref={virtual.measureElement}
                    style={{
                      position: "absolute",
                      top: 0,
                      left: 0,
                      width: "100%",
                      transform: `translateY(${item.start}px)`,
                    }}
                  >
                    <Avatar
                      name={m.sender || "·"}
                      size="sm"
                      tone={(item.index % 2) as 0 | 1}
                    />
                    <div className="message-body">
                      <div className="message-meta">
                        <strong>{m.sender || "Sistema"}</strong>
                        <time>{date(m.timestamp, true)}</time>
                        <span>#{m.ordinal}</span>
                      </div>
                      <p>{m.enriched || m.text}</p>
                      {m.attachments.map((a) => (
                        <div className="attachment" key={a.id}>
                          {a.kind === "audio" ? (
                            <Mic size={16} />
                          ) : a.kind === "image" ? (
                            <Image size={16} />
                          ) : (
                            <FileArchive size={16} />
                          )}
                          <span>{a.filename || "Mídia omitida"}</span>
                          {a.status === "present" ? (
                            <a
                              href={`${API}/attachments/${a.id}/download?workspace_id=${workspace.id}`}
                              aria-label={`Baixar ${a.filename}`}
                            >
                              <Download size={15} />
                            </a>
                          ) : (
                            <small>Não incluída no arquivo</small>
                          )}
                          {a.versions.length > 0 && (
                            <Badge>{a.versions.length} versão</Badge>
                          )}
                        </div>
                      ))}
                    </div>
                  </article>
                );
              })}
            </div>
          </div>
          {query.hasNextPage && (
            <button
              className="load-more"
              disabled={query.isFetchingNextPage}
              onClick={() => void query.fetchNextPage()}
            >
              {query.isFetchingNextPage
                ? "Carregando…"
                : "Carregar mais mensagens"}
            </button>
          )}
        </>
      )}
    </section>
  );
}

function ImportsView({ id }: { id: string }) {
  const { workspace } = useSession();
  const query = useApi<Page<ImportItem>>(`/imports?conversation_id=${id}`, {
    interval: 4000,
  });
  return (
    <section className="panel">
      <div className="section-head">
        <h2>Arquivos preservados</h2>
        <span className="muted">
          Cada importação tem seu próprio histórico.
        </span>
      </div>
      <ErrorBox error={query.error} />
      {query.isPending ? (
        <Loading />
      ) : (
        query.data?.items.map((i) => (
          <div className="list-row import-row" key={i.id}>
            <IconTile tone="accent" size="sm">
              <FileArchive size={16} />
            </IconTile>
            <div>
              <strong>{i.filename}</strong>
              <small>
                {date(i.created_at, true)}
                {i.duplicate_of ? " · ZIP já importado anteriormente" : ""}
              </small>
            </div>
            {i.job && <Badge state={i.job.state} />}
            <a
              className="icon-button"
              aria-label={`Baixar original ${i.filename}`}
              href={`${API}/imports/${i.id}/download?workspace_id=${workspace.id}`}
            >
              <Download size={17} />
            </a>
          </div>
        ))
      )}
    </section>
  );
}
function TimelineView({ snapshot }: { snapshot: Snapshot }) {
  const query = useApi<Timeline>(`/timeline?snapshot_id=${snapshot.id}`);
  if (query.isPending) return <Loading />;
  if (!query.data) return <ErrorBox error={query.error} />;
  const data = query.data;
  const days = data.days;
  const max = Math.max(1, ...days.map((d) => d.messages));
  const total = data.participants.reduce((s, p) => s + p.messages, 0);
  return (
    <div className="timeline-grid">
      <section className="panel">
        <div className="section-head">
          <div>
            <h2>Ritmo da conversa</h2>
            <p>Mensagens por dia · {data.timezone}</p>
          </div>
          <Badge>Contagem real</Badge>
        </div>
        {days.length ? (
          <>
            <svg
              viewBox="0 0 680 210"
              className="timeline-chart"
              role="img"
              aria-label="Quantidade de mensagens por dia"
            >
              {[0, 1, 2, 3].map((n) => (
                <line
                  key={n}
                  x1="28"
                  x2="670"
                  y1={20 + n * 52}
                  y2={20 + n * 52}
                  stroke="var(--border)"
                />
              ))}
              {days.map((d, i) => {
                const width = 620 / days.length;
                const height = (d.messages / max) * 155;
                return (
                  <rect
                    key={d.date}
                    x={35 + i * width}
                    y={176 - height}
                    width={Math.max(1, width * 0.66)}
                    height={height}
                    rx={Math.min(5, width / 4)}
                    fill={
                      i % 3 === 0 ? "var(--accent)" : "var(--accent-border)"
                    }
                  >
                    <title>
                      {d.date}: {d.messages} mensagens
                    </title>
                  </rect>
                );
              })}
            </svg>
            <div className="chart-axis">
              <span>{days[0].date}</span>
              <span>{days[days.length - 1].date}</span>
            </div>
          </>
        ) : (
          <Empty
            title="Sem datas reconhecidas"
            description="Revise o formato de data escolhido na importação."
          />
        )}
        <p className="fine-print">
          Volume de mensagens não representa sentimento, qualidade da relação ou
          tempo de atendimento.
        </p>
      </section>
      <section className="panel">
        <div className="section-head">
          <h2>Quem participa</h2>
        </div>
        <div className="participant-list">
          {data.participants.map((p, i) => (
            <div key={p.name}>
              <div>
                <Avatar
                  name={p.name || "·"}
                  size="sm"
                  tone={(i % 3) as 0 | 1 | 2}
                />
                <strong>{p.name || "Sistema"}</strong>
                <span>{number(p.messages)}</span>
              </div>
              <progress
                value={p.messages}
                max={total}
                aria-label={`Mensagens de ${p.name}`}
              />
            </div>
          ))}
        </div>
      </section>
    </div>
  );
}

function ConversationEditor({
  conversation,
  onClose,
}: {
  conversation: Conversation;
  onClose: () => void;
}) {
  const [contactId, setContactId] = useState(conversation.contact_id ?? "");
  const action = useAction();
  return (
    <Modal
      title="Organizar conversa"
      onClose={() => {
        if (!action.pending) onClose();
      }}
    >
      <form
        onSubmit={async (event) => {
          const data = formData(event);
          if (
            await action.run(
              `/conversations/${conversation.id}`,
              data,
              "PATCH",
              "Conversa atualizada.",
            )
          )
            onClose();
        }}
      >
        <Field label="Nome da conversa">
          <input
            name="title"
            defaultValue={conversation.title}
            required
            maxLength={160}
          />
        </Field>
        <Field label="Contexto">
          <select name="purpose" defaultValue={conversation.purpose}>
            <option value="personal">Pessoal</option>
            <option value="business">Trabalho</option>
          </select>
        </Field>
        <ContactSelect
          label="Contato relacionado"
          name="contact_id"
          value={contactId}
          onChange={setContactId}
          hint="Opcional. Permite agrupar conversas e incluir notas do contato nas análises."
        />
        <ErrorBox error={action.error} />
        <div className="modal-actions">
          <Submit pending={action.pending}>Salvar conversa</Submit>
        </div>
      </form>
    </Modal>
  );
}
