import { useState } from "react";
import { Link, useSearchParams } from "react-router-dom";
import {
  Activity,
  ArrowRight,
  ArrowUpRight,
  Check,
  CreditCard,
  Download,
  ExternalLink,
  KeyRound,
  LoaderCircle,
  LogOut,
  MessageSquare,
  Pencil,
  Plus,
  RefreshCw,
  Search,
  ShieldCheck,
  Trash2,
  Users,
  X,
} from "lucide-react";
import { ThemePicker } from "../theme/ThemePicker";
import {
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
  kindLabels,
  Loading,
  Modal,
  money,
  number,
  PageHead,
  Submit,
  terminal,
  useAction,
  useApi,
  useSession,
  useToast,
} from "../lib";
import type { Billing, Contact, Job, Page, Usage } from "../types";

export function ContactsPage() {
  const query = useApi<Page<Contact>>("/contacts?limit=100");
  const [editor, setEditor] = useState<Contact | "new" | null>(null);
  const { workspace } = useSession();
  const [search, setSearch] = useState("");
  const [kind, setKind] = useState("");
  const term = search.trim().toLowerCase();
  const rows = query.data?.items.filter((c) => {
    if (kind && c.kind !== kind) return false;
    if (!term) return true;
    return (
      c.name.toLowerCase().includes(term) ||
      c.notes.toLowerCase().includes(term)
    );
  });
  const filtering = Boolean(term || kind);
  return (
    <>
      <PageHead
        eyebrow="RELAÇÕES E CONTEXTO"
        title="Contatos"
        description="Agrupe conversas por contato e registre notas de contexto para usar nas análises. Contatos não recebem acesso ao workspace."
      >
        <button
          className="button primary"
          disabled={workspace.role === "viewer"}
          onClick={() => setEditor("new")}
        >
          <Plus size={18} />
          Adicionar contato
        </button>
      </PageHead>
      <div className="toolbar">
        <span className="muted">
          {rows?.length ?? 0}{" "}
          {(rows?.length ?? 0) === 1 ? "contato" : "contatos"} neste workspace
        </span>
        <div className="toolbar-filters">
          <select
            className="toolbar-select"
            aria-label="Filtrar por tipo de contato"
            value={kind}
            onChange={(e) => setKind(e.target.value)}
          >
            <option value="">Todos os tipos</option>
            {Object.entries(contactKinds).map(([k, v]) => (
              <option value={k} key={k}>
                {v}
              </option>
            ))}
          </select>
          <div className="search-field">
            <Search size={17} />
            <input
              placeholder="Buscar contato ou nota…"
              aria-label="Buscar contato"
              value={search}
              onChange={(e) => setSearch(e.target.value)}
            />
          </div>
        </div>
      </div>
      <ErrorBox error={query.error} />
      {query.isPending ? (
        <Loading />
      ) : rows?.length ? (
        <section className="panel table-panel">
          <table>
            <thead>
              <tr>
                <th>Nome</th>
                <th>Contexto</th>
                <th>Conversas</th>
                <th>Notas</th>
                <th>
                  <span className="sr-only">Ações</span>
                </th>
              </tr>
            </thead>
            <tbody>
              {rows.map((c) => (
                <tr key={c.id}>
                  <td>
                    <span className="table-person">
                      <Avatar name={c.name} size="sm" />
                      <strong>{c.name}</strong>
                    </span>
                  </td>
                  <td>
                    <Badge>{contactKinds[c.kind] ?? c.kind}</Badge>
                  </td>
                  <td>
                    {(c.conversation_count ?? 0) > 0 ? (
                      <div className="contact-conversations-cell">
                        <Link
                          className="contact-count-link"
                          to={`/conversations?contact_id=${c.id}`}
                        >
                          <MessageSquare size={14} />
                          {c.conversation_count}{" "}
                          {c.conversation_count === 1
                            ? "conversa"
                            : "conversas"}
                        </Link>
                        <div className="contact-conversation-links">
                          {(c.conversations ?? []).slice(0, 2).map((conv) => (
                            <Link
                              key={conv.id}
                              to={`/conversations/${conv.id}`}
                              className="contact-conversation-chip"
                            >
                              {conv.title}
                            </Link>
                          ))}
                          {c.conversation_count > 2 && (
                            <Link
                              to={`/conversations?contact_id=${c.id}`}
                              className="contact-conversation-more"
                            >
                              +{c.conversation_count - 2}
                            </Link>
                          )}
                        </div>
                      </div>
                    ) : (
                      <span className="muted">Nenhuma</span>
                    )}
                  </td>
                  <td className="muted truncate-cell">{c.notes || "—"}</td>
                  <td>
                    <button
                      className="icon-button"
                      onClick={() => setEditor(c)}
                      aria-label={`Editar ${c.name}`}
                    >
                      <Pencil size={16} />
                    </button>
                  </td>
                </tr>
              ))}
            </tbody>
          </table>
        </section>
      ) : (
        <section className="panel">
          <Empty
            title={
              filtering
                ? "Nenhum contato encontrado"
                : "Organize seus contatos e contextos"
            }
            description={
              filtering
                ? "Tente outro nome, nota ou tipo de contato."
                : "Adicione contatos para agrupar conversas e enviar notas de contexto junto às suas análises."
            }
          >
            {filtering ? (
              <button
                className="button"
                onClick={() => {
                  setSearch("");
                  setKind("");
                }}
              >
                Limpar filtros
              </button>
            ) : (
              <button
                className="button"
                disabled={workspace.role === "viewer"}
                onClick={() => setEditor("new")}
              >
                Adicionar primeiro contato
              </button>
            )}
          </Empty>
        </section>
      )}
      {editor && (
        <ContactEditor
          contact={editor === "new" ? undefined : editor}
          onClose={() => setEditor(null)}
        />
      )}
    </>
  );
}
function ContactEditor({
  contact,
  onClose,
}: {
  contact?: Contact;
  onClose: () => void;
}) {
  const action = useAction();
  const { workspace } = useSession();
  const [remove, setRemove] = useState(false);
  return (
    <Modal
      title={contact ? "Editar contato" : "Novo contato"}
      onClose={onClose}
    >
      <form
        onSubmit={async (e) => {
          const data = formData(e);
          const result = await action.run(
            contact ? `/contacts/${contact.id}` : "/contacts",
            data,
            contact ? "PATCH" : "POST",
            "Contato salvo.",
          );
          if (result) onClose();
        }}
      >
        <Field label="Nome">
          <input
            name="name"
            defaultValue={contact?.name}
            required
            maxLength={120}
            disabled={workspace.role === "viewer"}
          />
        </Field>
        <Field label="Contexto">
          <select
            name="kind"
            defaultValue={contact?.kind ?? "person"}
            disabled={workspace.role === "viewer"}
          >
            {Object.entries(contactKinds).map(([k, v]) => (
              <option value={k} key={k}>
                {v}
              </option>
            ))}
          </select>
        </Field>
        <Field
          label="Notas (opcional)"
          hint="Contexto, objetivos, preferências ou histórico. Você pode incluir essas notas como pano de fundo ao rodar análises."
        >
          <textarea
            name="notes"
            defaultValue={contact?.notes}
            rows={4}
            maxLength={5000}
            disabled={workspace.role === "viewer"}
          />
        </Field>
        {contact && (
          <div className="contact-linked-box">
            <div className="contact-linked-head">
              <strong>
                Conversas vinculadas ({contact.conversation_count ?? 0})
              </strong>
              {(contact.conversation_count ?? 0) > 0 && (
                <Link
                  to={`/conversations?contact_id=${contact.id}`}
                  onClick={onClose}
                >
                  Ver em Conversas <ArrowUpRight size={14} />
                </Link>
              )}
            </div>
            {(contact.conversations ?? []).length > 0 ? (
              <div className="contact-linked-list">
                {(contact.conversations ?? []).map((conv) => (
                  <Link
                    key={conv.id}
                    to={`/conversations/${conv.id}`}
                    className="contact-linked-item"
                    onClick={onClose}
                  >
                    <MessageSquare size={15} />
                    <span>{conv.title}</span>
                    <Badge>
                      {conv.purpose === "business" ? "Trabalho" : "Pessoal"}
                    </Badge>
                  </Link>
                ))}
              </div>
            ) : (
              <p className="muted">
                Nenhuma conversa vinculada ainda. Vincule ao importar ou editar
                uma conversa.
              </p>
            )}
          </div>
        )}
        <ErrorBox error={action.error} />
        <div className="modal-actions">
          {contact && workspace.role !== "viewer" && (
            <button
              type="button"
              className="button danger-ghost"
              onClick={() => setRemove(true)}
            >
              <Trash2 size={16} />
              Remover
            </button>
          )}
          <Submit
            pending={action.pending}
            disabled={workspace.role === "viewer"}
          >
            Salvar contato
          </Submit>
        </div>
        {remove && (
          <div className="notice error">
            <span>Remover o contato? As conversas serão mantidas.</span>
            <button
              className="button small danger"
              type="button"
              onClick={async () => {
                const result = await action.run(
                  `/contacts/${contact!.id}`,
                  undefined,
                  "DELETE",
                  "Contato removido.",
                );
                if (result) onClose();
              }}
            >
              Confirmar
            </button>
          </div>
        )}
      </form>
    </Modal>
  );
}

export function ActivityPage() {
  const query = useApi<Page<Job>>("/jobs?limit=100", { interval: 2500 });
  const [filter, setFilter] = useState("all");
  const { workspace } = useSession();
  const action = useAction();
  const rows = query.data?.items.filter(
    (j) =>
      filter === "all" ||
      (filter === "active"
        ? !terminal.includes(j.state)
        : ["failed", "needs_review", "partially_succeeded"].includes(j.state)),
  );
  return (
    <>
      <PageHead
        eyebrow="ACOMPANHE CADA ETAPA"
        title="Atividades"
        description="Você pode sair desta página. O processamento continua no servidor."
      >
        <button className="button" onClick={() => void query.refetch()}>
          <RefreshCw size={16} />
          Atualizar
        </button>
      </PageHead>
      <div className="toolbar">
        <div className="segmented">
          {[
            ["all", "Todas"],
            ["active", "Em andamento"],
            ["attention", "Precisam de atenção"],
          ].map(([v, label]) => (
            <button
              className={filter === v ? "selected" : ""}
              onClick={() => setFilter(v)}
              key={v}
            >
              {label}
            </button>
          ))}
        </div>
        <span className="live-label">
          <span className="tiny-dot" />
          Atualização automática
        </span>
      </div>
      <ErrorBox error={query.error || action.error} />
      {query.isPending ? (
        <Loading />
      ) : rows?.length ? (
        <div className="jobs-list">
          {rows.map((j) => (
            <article className="panel job-card" key={j.id}>
              <div className="job-head">
                <IconTile
                  tone={
                    j.state === "running" || j.state === "retry_wait"
                      ? "info"
                      : j.state === "succeeded"
                        ? "success"
                        : j.state === "failed" || j.state === "needs_review"
                          ? "danger"
                          : "accent"
                  }
                  size="md"
                >
                  {j.state === "running" ? (
                    <LoaderCircle className="spin" size={18} />
                  ) : j.state === "succeeded" ? (
                    <Check size={18} />
                  ) : (
                    <Activity size={18} />
                  )}
                </IconTile>
                <div>
                  <h2>{kindLabels[j.kind]}</h2>
                  <span>
                    {date(j.created_at, true)} · Tentativa {j.attempt || 1}
                  </span>
                </div>
                <Badge state={j.state} />
              </div>
              {j.progress.total && (
                <div className="job-progress">
                  <progress
                    value={j.progress.completed ?? 0}
                    max={j.progress.total}
                  />
                  <span>
                    {j.progress.completed ?? 0} de {j.progress.total} etapas
                    concluídas
                  </span>
                </div>
              )}
              {j.error.message && (
                <div
                  className={
                    j.state === "needs_review" ? "notice" : "notice subtle"
                  }
                >
                  {j.error.message}
                </div>
              )}
              <div className="job-footer">
                <code>#{j.id.slice(0, 8)}</code>
                <div>
                  {j.result.analysis_id && (
                    <Link
                      className="button small"
                      to={`/analyses/${j.result.analysis_id}`}
                    >
                      Abrir análise <ArrowUpRight size={15} />
                    </Link>
                  )}
                  {j.result.conversation_id && (
                    <Link
                      className="button small"
                      to={`/conversations/${j.result.conversation_id}?snapshot=${j.result.snapshot_id}`}
                    >
                      Abrir conversa <ArrowUpRight size={15} />
                    </Link>
                  )}
                  {!terminal.includes(j.state) &&
                    j.state !== "cancel_requested" &&
                    workspace.role !== "viewer" && (
                      <button
                        className="text-button"
                        disabled={action.pending}
                        onClick={() =>
                          void action.run(
                            `/jobs/${j.id}/cancel`,
                            {},
                            "POST",
                            "Cancelamento solicitado.",
                          )
                        }
                      >
                        <X size={15} />
                        Cancelar
                      </button>
                    )}
                  {["failed", "cancelled"].includes(j.state) &&
                    j.kind === "import" &&
                    workspace.role !== "viewer" && (
                      <button
                        className="button small"
                        disabled={action.pending}
                        onClick={() =>
                          void action.run(
                            `/jobs/${j.id}/retry`,
                            {},
                            "POST",
                            "Importação reenviada para a fila.",
                          )
                        }
                      >
                        <RefreshCw size={15} />
                        Tentar novamente
                      </button>
                    )}
                </div>
              </div>
            </article>
          ))}
        </div>
      ) : (
        <section className="panel">
          <Empty
            title={
              filter === "all"
                ? "Tudo pronto para a primeira atividade"
                : "Nenhuma atividade neste filtro"
            }
            description="Importações, processamento de mídia e análises aparecem aqui com seu progresso."
          />
        </section>
      )}
    </>
  );
}

export function BillingPage() {
  const query = useApi<Billing>("/billing/summary", { interval: 5000 });
  const usage = useApi<Page<Usage>>("/billing/usage?limit=100");
  const action = useAction();
  const [params] = useSearchParams();
  const { workspace } = useSession();
  async function redirect(path: string, data: unknown = {}) {
    const result = await action.run<{ url: string }>(path, data);
    if (result) {
      const url = new URL(result.url);
      if (
        url.protocol === "https:" &&
        (url.hostname === "checkout.stripe.com" ||
          url.hostname === "billing.stripe.com")
      )
        window.location.assign(url.href);
      else
        action.setError(
          "O provedor retornou um endereço de pagamento inesperado.",
        );
    }
  }
  const bill = query.data;
  return (
    <>
      <PageHead
        eyebrow="TRANSPARÊNCIA EM CADA ANÁLISE"
        title="Consumo e plano"
        description="Acompanhe o consumo de créditos e escolha um plano para o workspace."
      >
        {bill?.subscription_status !== "none" && (
          <button
            className="button"
            disabled={action.pending || workspace.role !== "owner"}
            onClick={() => void redirect("/billing/portal")}
          >
            <ExternalLink size={16} />
            Gerenciar assinatura
          </button>
        )}
      </PageHead>
      <ErrorBox error={query.error || action.error} />
      {params.get("checkout") === "pending" && (
        <div className="notice">
          A confirmação do pagamento está sendo conferida com o provedor. O
          saldo será atualizado após o processamento do evento,
          independentemente desta página.
        </div>
      )}
      {query.isPending ? (
        <Loading />
      ) : (
        bill && (
          <>
            <div className="billing-overview">
              <div className="balance-card">
                <span className="eyebrow">SEU SALDO DISPONÍVEL</span>
                <strong>
                  {number(bill.available_credits)} <span>créditos</span>
                </strong>
                <p>
                  <span className="tiny-dot" />
                  {number(bill.reserved_credits)} reservados em trabalhos em
                  andamento
                </p>
                <CreditCard className="balance-decoration" size={130} />
              </div>
              <div className="panel current-plan">
                <span className="eyebrow">SEU PLANO ATUAL</span>
                <h2>{bill.plan}</h2>
                <Badge>
                  {bill.subscription_status === "none"
                    ? "Sem assinatura"
                    : bill.subscription_status}
                </Badge>
                <p>
                  Os créditos são reservados antes de processar e ajustados
                  conforme as etapas concluídas.
                </p>
              </div>
            </div>
            <div className="section-head">
              <div>
                <h2>Um plano para o seu ritmo</h2>
                <p>Mesmas ferramentas para conversas pessoais e de negócios.</p>
              </div>
              {bill.test_mode && <Badge>Stripe em modo de teste</Badge>}
            </div>
            {!bill.billing_enabled && (
              <div className="notice subtle">
                O pagamento ainda não está configurado neste ambiente. Os
                valores abaixo são propostas de plano; nenhuma contratação está
                disponível agora.
              </div>
            )}
            <div className="plans-grid">
              {bill.plans.map((p, i) => (
                <article
                  className={`plan-card ${i === 1 ? "featured" : ""}`}
                  key={p.id}
                >
                  {i === 1 && (
                    <span className="plan-ribbon">MAIS CRÉDITOS</span>
                  )}
                  <span className="eyebrow">{p.name.toUpperCase()}</span>
                  <h3>
                    {money(p.price_minor, p.currency)}
                    <small>/ mês</small>
                  </h3>
                  <p>{number(p.credits)} créditos por ciclo</p>
                  <ul>
                    <li>
                      <Check size={16} />
                      Conversas e importações organizadas
                    </li>
                    <li>
                      <Check size={16} />
                      Prompts prontos e personalizados
                    </li>
                    <li>
                      <Check size={16} />
                      Transcrição, imagens e análises
                    </li>
                    <li>
                      <Check size={16} />
                      Histórico com referências às mensagens
                    </li>
                  </ul>
                  <button
                    className={`button ${i === 1 ? "primary" : "secondary"}`}
                    disabled={
                      !p.available ||
                      action.pending ||
                      workspace.role !== "owner" ||
                      ["active", "trialing", "past_due"].includes(
                        bill.subscription_status,
                      )
                    }
                    onClick={() =>
                      void redirect("/billing/checkout", { plan_id: p.id })
                    }
                  >
                    {p.available
                      ? "Escolher plano"
                      : "Pagamento não configurado"}
                    <ArrowRight size={16} />
                  </button>
                </article>
              ))}
            </div>
          </>
        )
      )}
      <section className="panel table-panel">
        <div className="section-head">
          <h2>Histórico de créditos</h2>
          <span className="muted">Reservas, consumo e devoluções</span>
        </div>
        <ErrorBox error={usage.error} />
        {usage.isPending ? (
          <Loading />
        ) : usage.data?.items.length ? (
          <table>
            <thead>
              <tr>
                <th>Data</th>
                <th>Movimentação</th>
                <th>Disponível</th>
                <th>Reservado</th>
              </tr>
            </thead>
            <tbody>
              {usage.data.items.map((e) => (
                <tr key={e.id}>
                  <td>{date(e.created_at, true)}</td>
                  <td>
                    {{
                      welcome: "Créditos de boas-vindas",
                      reservation: "Reserva para processamento",
                      settlement: `Conclusão · ${e.details.charged_credits ?? 0} créditos utilizados`,
                      purchase: "Créditos do plano",
                    }[e.kind] ?? e.kind}
                  </td>
                  <td className={e.available_delta > 0 ? "success-text" : ""}>
                    {e.available_delta > 0 ? "+" : ""}
                    {number(e.available_delta)}
                  </td>
                  <td>
                    {e.reserved_delta > 0 ? "+" : ""}
                    {number(e.reserved_delta)}
                  </td>
                </tr>
              ))}
            </tbody>
          </table>
        ) : (
          <Empty
            title="Seu histórico começa com o primeiro uso"
            description="Toda movimentação de créditos aparecerá aqui."
          />
        )}
      </section>
    </>
  );
}

type SettingsData = {
  name: string;
  purpose: string;
  timezone: string;
  settings: { default_period?: string; pseudonymize_default?: boolean };
};
type Member = { id: string; name: string; email: string; role: string };

export function SettingsPage() {
  const { me, workspace, refresh } = useSession();
  const config = useApi<SettingsData>(`/workspaces/${workspace.id}/settings`);
  const members = useApi<Page<Member>>(`/workspaces/${workspace.id}/members`);
  const action = useAction();
  const toast = useToast();
  const [newWorkspace, setNewWorkspace] = useState(false);
  const [privacyAction, setPrivacyAction] = useState<
    "delete" | "sessions" | "verify" | null
  >(null);
  return (
    <>
      <PageHead
        eyebrow="DO SEU JEITO"
        title="Configurações"
        description="Gerencie sua conta, o workspace e os acessos dos membros."
      />
      <ErrorBox error={action.error} />
      <div className="settings-grid">
        <section className="panel settings-panel">
          <div className="settings-title">
            <Users size={21} />
            <div>
              <h2>Workspace</h2>
              <p>Preferências compartilhadas por todos os membros.</p>
            </div>
          </div>
          {config.isPending ? (
            <Loading />
          ) : (
            config.data && (
              <form
                onSubmit={async (e) => {
                  const data = formData(e);
                  await action.run(
                    `/workspaces/${workspace.id}/settings`,
                    data,
                    "PATCH",
                    "Preferências salvas.",
                  );
                  await refresh();
                }}
              >
                <Field label="Nome do workspace">
                  <input
                    name="name"
                    defaultValue={config.data.name}
                    required
                    maxLength={120}
                    disabled={workspace.role !== "owner"}
                  />
                </Field>
                <div className="form-grid">
                  <Field label="Uso principal">
                    <select
                      name="purpose"
                      defaultValue={config.data.purpose}
                      disabled={workspace.role !== "owner"}
                    >
                      <option value="both">Pessoal e trabalho</option>
                      <option value="personal">Pessoal</option>
                      <option value="business">Trabalho</option>
                    </select>
                  </Field>
                  <Field label="Fuso horário">
                    <select
                      name="timezone"
                      defaultValue={config.data.timezone}
                      disabled={workspace.role !== "owner"}
                    >
                      {[
                        "America/Sao_Paulo",
                        "America/Manaus",
                        "America/Recife",
                        "America/New_York",
                        "Europe/Lisbon",
                        "Europe/London",
                        "UTC",
                      ].map((t) => (
                        <option value={t} key={t}>
                          {t}
                        </option>
                      ))}
                    </select>
                  </Field>
                </div>
                <div className="form-actions">
                  <button
                    className="text-button"
                    type="button"
                    onClick={() => setNewWorkspace(true)}
                  >
                    <Plus size={15} />
                    Criar outro workspace
                  </button>
                  <Submit
                    pending={action.pending}
                    disabled={workspace.role !== "owner"}
                  >
                    Salvar preferências
                  </Submit>
                </div>
              </form>
            )
          )}
        </section>
        <section className="panel settings-panel">
          <div className="settings-title">
            <ShieldCheck size={22} />
            <div>
              <h2>Conta e segurança</h2>
              <p>Seu acesso é pessoal, mesmo em workspaces compartilhados.</p>
            </div>
          </div>
          <form
            className="account-name"
            onSubmit={async (e) => {
              const data = formData(e);
              const result = await action.run("/me", data, "PATCH");
              if (result) {
                await refresh();
                toast("Seu nome foi atualizado.");
              }
            }}
          >
            <Field label="Seu nome">
              <input
                name="name"
                defaultValue={me.user.name}
                maxLength={100}
                required
              />
            </Field>
            <button
              className="text-button"
              type="submit"
              disabled={action.pending}
            >
              Atualizar nome
            </button>
          </form>
          <Field label="E-mail">
            <input value={me.user.email} readOnly />
          </Field>
          <div className="account-status">
            <Badge
              state={me.user.email_verified ? "succeeded" : "needs_review"}
            >
              {me.user.email_verified
                ? "E-mail confirmado"
                : "Confirmação pendente"}
            </Badge>
            {me.user.platform_admin && !me.user.email_verified && (
              <button
                className="text-button"
                onClick={() => setPrivacyAction("verify")}
              >
                Confirmar e-mail
              </button>
            )}
          </div>
          <section
            className="account-access"
            aria-labelledby="account-access-title"
          >
            <h3 id="account-access-title">Seus dados e acessos</h3>
            <div className="account-actions">
              <a className="button small" href={`${API}/me/export`}>
                <Download size={16} />
                Exportar meus dados
              </a>
              <button
                className="button small"
                onClick={() => setPrivacyAction("sessions")}
              >
                <LogOut size={16} />
                Encerrar outros acessos
              </button>
              <Link className="button small" to="/forgot-password">
                <KeyRound size={16} />
                Redefinir senha
              </Link>
              <button
                className="button small danger-ghost"
                onClick={() => setPrivacyAction("delete")}
              >
                <Trash2 size={16} />
                Excluir minha conta
              </button>
            </div>
          </section>
        </section>
      </div>
      <ThemePicker />
      {privacyAction && (
        <Modal
          title={
            privacyAction === "delete"
              ? "Excluir sua conta?"
              : privacyAction === "verify"
                ? "Confirmar seu e-mail"
                : "Encerrar outros acessos"
          }
          onClose={() => {
            if (!action.pending) setPrivacyAction(null);
          }}
        >
          <p>
            {privacyAction === "delete"
              ? "Os workspaces que você possui serão excluídos para todos os membros, incluindo conversas, arquivos, contatos e prompts. As assinaturas desses workspaces serão canceladas. Registros financeiros necessários ficam separados. Baixe seus dados e os ZIPs originais antes de continuar."
              : privacyAction === "verify"
                ? "Como admin da plataforma, você pode confirmar o seu próprio e-mail sem usar o link. Confirme sua senha para continuar."
                : "Todas as outras sessões da sua conta serão encerradas. Esta sessão continuará ativa."}
          </p>
          <form
            onSubmit={async (event) => {
              const data = formData(event);
              const deleting = privacyAction === "delete";
              const verifying = privacyAction === "verify";
              const result = await action.run(
                deleting
                  ? "/me/delete"
                  : verifying
                    ? "/auth/admin-verify-email"
                    : "/auth/revoke-sessions",
                data,
                deleting ? "DELETE" : "POST",
              );
              if (result) {
                if (deleting) window.location.assign("/login");
                else if (verifying) {
                  setPrivacyAction(null);
                  await refresh();
                  toast("E-mail confirmado.");
                } else {
                  setPrivacyAction(null);
                  toast("Os outros acessos foram encerrados.");
                }
              }
            }}
          >
            <Field label="Confirme sua senha">
              <input
                name="password"
                type="password"
                required
                autoComplete="current-password"
              />
            </Field>
            <ErrorBox error={action.error} />
            <div className="modal-actions">
              <Submit pending={action.pending}>
                {privacyAction === "delete"
                  ? "Excluir conta e meus workspaces"
                  : privacyAction === "verify"
                    ? "Confirmar e-mail"
                    : "Confirmar encerramento"}
              </Submit>
            </div>
          </form>
        </Modal>
      )}
      <section className="panel settings-panel">
        <div className="settings-title">
          <Users size={21} />
          <div>
            <h2>Membros do workspace</h2>
            <p>
              Proprietários gerenciam o workspace. Membros podem importar e
              analisar; leitores apenas consultam.
            </p>
          </div>
        </div>
        <ErrorBox error={members.error} />
        <div className="members-list">
          {members.data?.items.map((m) => (
            <div className="list-row member-row" key={m.id}>
              <Avatar name={m.name} size="sm" />
              <div>
                <strong>{m.name}</strong>
                <small>{m.email}</small>
              </div>
              <Badge>
                {
                  { owner: "Proprietário", member: "Membro", viewer: "Leitor" }[
                    m.role
                  ]
                }
              </Badge>
              {workspace.role === "owner" && m.role !== "owner" && (
                <button
                  className="icon-button"
                  onClick={() =>
                    void action.run(
                      `/workspaces/${workspace.id}/members`,
                      { id: m.id },
                      "DELETE",
                      "Acesso removido.",
                    )
                  }
                  aria-label={`Remover acesso de ${m.name}`}
                >
                  <X size={17} />
                </button>
              )}
            </div>
          ))}
        </div>
        {workspace.role === "owner" && (
          <form
            className="member-form"
            onSubmit={async (e) => {
              const data = formData(e);
              const form = e.currentTarget;
              const result = await action.run(
                `/workspaces/${workspace.id}/members`,
                data,
                "POST",
                "Membro adicionado.",
              );
              if (result) form.reset();
            }}
          >
            <Field label="E-mail de uma conta já verificada">
              <input
                name="email"
                type="email"
                required
                placeholder="pessoa@exemplo.com"
              />
            </Field>
            <Field label="Permissão">
              <select name="role">
                <option value="member">Membro</option>
                <option value="viewer">Leitor</option>
              </select>
            </Field>
            <Submit pending={action.pending}>Adicionar membro</Submit>
          </form>
        )}
      </section>
      {newWorkspace && (
        <Modal
          title="Criar um novo workspace"
          onClose={() => setNewWorkspace(false)}
        >
          <form
            onSubmit={async (e) => {
              const result = await action.run(
                "/workspaces",
                formData(e),
                "POST",
                "Workspace criado. Selecione-o no seletor de workspace.",
              );
              if (result) {
                await refresh();
                setNewWorkspace(false);
              }
            }}
          >
            <Field label="Nome">
              <input name="name" required maxLength={120} />
            </Field>
            <Field label="Contexto">
              <select name="purpose" defaultValue="both">
                <option value="both">Pessoal e trabalho</option>
                <option value="personal">Pessoal</option>
                <option value="business">Trabalho</option>
              </select>
            </Field>
            <p className="fine-print">
              Conversas, membros, prompts e saldo são separados por workspace.
              Novos workspaces começam sem créditos.
            </p>
            <ErrorBox error={action.error} />
            <Submit pending={action.pending}>Criar workspace</Submit>
          </form>
        </Modal>
      )}
    </>
  );
}
