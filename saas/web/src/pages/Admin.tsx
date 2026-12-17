import { useState } from "react";
import { Link, useSearchParams } from "react-router-dom";
import {
  Activity,
  ArrowUpRight,
  Check,
  CirclePause,
  CloudUpload,
  Layers3,
  LockKeyhole,
  Users,
} from "lucide-react";
import {
  Badge,
  date,
  ErrorBox,
  Field,
  formData,
  IconTile,
  Loading,
  Modal,
  money,
  PageHead,
  Submit,
  useAction,
  useApi,
  useSession,
} from "../lib";
import { AdminProviders } from "./Providers";
import type { Job, Page, Plan } from "../types";

type Account = {
  id: string;
  email: string;
  name: string;
  is_active: boolean;
  email_verified: boolean;
  joined_at: string;
};
type Release = {
  id: string;
  name: string;
  versions: Record<string, string>;
  status: string;
  active: boolean;
  validation: Record<string, unknown>;
  created_at: string;
};
type Audit = {
  id: string;
  action: string;
  target: string;
  actor_id: string | null;
  created_at: string;
  details: Record<string, unknown>;
};
const tabs = [
  ["jobs", "Trabalhos"],
  ["accounts", "Contas"],
  ["providers", "Modelos e serviços"],
  ["plans", "Planos"],
  ["runtimes", "Bibliotecas"],
  ["audit", "Auditoria"],
];

export function AdminPage() {
  const { me } = useSession();
  const [params, setParams] = useSearchParams();
  const tab = tabs.find(([id]) => id === params.get("tab"))?.[0] ?? "jobs";
  const overview = useApi<{
    accounts: number;
    workspaces: number;
    active_jobs: number;
    needs_review: number;
  }>("/admin/overview", { enabled: me.admin_access, interval: 5000 });
  if (!me.admin_access)
    return (
      <>
        <PageHead
          title="Administração"
          description="Acesso restrito a administradores da plataforma."
        />
        <section className="panel admin-locked">
          <LockKeyhole size={36} />
          <h2>Sua conta não tem permissão administrativa.</h2>
          <Link className="button" to="/">
            Voltar ao início <ArrowUpRight size={16} />
          </Link>
        </section>
      </>
    );
  return (
    <>
      <PageHead
        eyebrow="OPERAÇÃO DA PLATAFORMA"
        title="Administração"
        description="Contas, provedores, consumo e versões do motor em um só lugar."
      />
      <ErrorBox error={overview.error} />
      <div className="stats-grid">
        {(
          [
            [Users, "Contas", overview.data?.accounts, "accent"],
            [Layers3, "Workspaces", overview.data?.workspaces, "warm"],
            [Activity, "Em execução", overview.data?.active_jobs, "info"],
            [
              CirclePause,
              "Para revisão",
              overview.data?.needs_review,
              "violet",
            ],
          ] as const
        ).map(([Icon, label, value, tone]) => (
          <div className="stat-card" key={label}>
            <div className="stat-card-top">
              <IconTile tone={tone} size="sm">
                <Icon size={17} />
              </IconTile>
            </div>
            <strong>{value ?? "—"}</strong>
            <span>{label}</span>
          </div>
        ))}
      </div>
      <div className="tabs admin-tabs">
        {tabs.map(([v, label]) => (
          <button
            key={v}
            className={tab === v ? "active" : ""}
            aria-current={tab === v ? "page" : undefined}
            onClick={() => setParams(v === "jobs" ? {} : { tab: v })}
          >
            {label}
          </button>
        ))}
      </div>
      {tab === "jobs" && <AdminJobs />}
      {tab === "accounts" && <AdminAccounts />}
      {tab === "providers" && <AdminProviders />}
      {tab === "plans" && <AdminPlans />}
      {tab === "runtimes" && <AdminRuntimes />}
      {tab === "audit" && <AdminAudit />}
    </>
  );
}
function AdminJobs() {
  const query = useApi<Page<Job>>("/admin/jobs?limit=100", { interval: 4000 });
  const action = useAction();
  const [review, setReview] = useState<Job | null>(null);
  return (
    <>
      <section className="panel table-panel">
        <div className="section-head">
          <h2>Fila e resultados</h2>
          <span className="muted">
            Dados operacionais; conteúdo das conversas não é exibido.
          </span>
        </div>
        <ErrorBox error={query.error} />
        {query.isPending ? (
          <Loading />
        ) : (
          <table>
            <thead>
              <tr>
                <th>Trabalho</th>
                <th>Workspace</th>
                <th>Estado</th>
                <th>Data</th>
                <th>Ação</th>
              </tr>
            </thead>
            <tbody>
              {query.data?.items.map((j) => (
                <tr key={j.id}>
                  <td>
                    <strong>{j.kind}</strong>
                    <small>#{j.id.slice(0, 8)}</small>
                  </td>
                  <td>
                    <code>{j.workspace_id?.slice(0, 8)}</code>
                  </td>
                  <td>
                    <Badge state={j.state} />
                  </td>
                  <td>{date(j.created_at, true)}</td>
                  <td>
                    {j.state === "needs_review" && (
                      <button
                        className="button small"
                        onClick={() => setReview(j)}
                      >
                        Revisar
                      </button>
                    )}
                  </td>
                </tr>
              ))}
            </tbody>
          </table>
        )}
      </section>
      {review && (
        <Modal
          title="Revisar resultado incerto"
          onClose={() => setReview(null)}
        >
          <p>
            Confira os registros do provedor antes de encerrar esta reserva.
            Nenhuma chamada será repetida automaticamente.
          </p>
          <p className="fine-print">
            Etapas com cobrança confirmada:{" "}
            {review.progress.confirmed_credits ?? 0} créditos.
          </p>
          <form
            onSubmit={async (e) => {
              const data = formData(e);
              const result = await action.run(
                `/admin/jobs/${review.id}/review`,
                {
                  note: data.note,
                  charged_credits: Number(data.charged_credits),
                },
                "POST",
                "Revisão registrada.",
              );
              if (result) setReview(null);
            }}
          >
            <Field label="Créditos confirmados">
              <input
                name="charged_credits"
                type="number"
                min={review.progress.confirmed_credits ?? 0}
                required
                defaultValue={review.progress.confirmed_credits ?? 0}
              />
            </Field>
            <Field label="Evidência da conferência">
              <textarea
                name="note"
                required
                rows={4}
                maxLength={2000}
                placeholder="Registre o resultado da conferência sem copiar conteúdo privado da conversa."
              />
            </Field>
            <ErrorBox error={action.error} />
            <Submit pending={action.pending}>
              Confirmar revisão e ajustar reserva
            </Submit>
          </form>
        </Modal>
      )}
    </>
  );
}
function AdminAccounts() {
  const query = useApi<Page<Account>>("/admin/accounts?limit=100");
  const action = useAction();
  const [target, setTarget] = useState<Account | null>(null);
  return (
    <>
      <section className="panel table-panel">
        <div className="section-head">
          <h2>Contas da plataforma</h2>
        </div>
        <ErrorBox error={query.error} />
        {query.isPending ? (
          <Loading />
        ) : (
          <table>
            <thead>
              <tr>
                <th>Conta</th>
                <th>E-mail</th>
                <th>Estado</th>
                <th>Cadastro</th>
                <th>Ação</th>
              </tr>
            </thead>
            <tbody>
              {query.data?.items.map((a) => (
                <tr key={a.id}>
                  <td>
                    <strong>{a.name}</strong>
                  </td>
                  <td>{a.email}</td>
                  <td>
                    <Badge state={a.is_active ? "succeeded" : "cancelled"}>
                      {a.is_active ? "Ativa" : "Suspensa"}
                    </Badge>
                  </td>
                  <td>{date(a.joined_at)}</td>
                  <td>
                    <button
                      className="text-button"
                      onClick={() => setTarget(a)}
                    >
                      {a.is_active ? "Suspender" : "Reativar"}
                    </button>
                  </td>
                </tr>
              ))}
            </tbody>
          </table>
        )}
      </section>
      {target && (
        <Modal
          title={`${target.is_active ? "Suspender" : "Reativar"} conta`}
          onClose={() => setTarget(null)}
        >
          <p>
            Confirmar a alteração do acesso de <strong>{target.email}</strong>?
          </p>
          <ErrorBox error={action.error} />
          <div className="modal-actions">
            <button className="button" onClick={() => setTarget(null)}>
              Cancelar
            </button>
            <button
              className="button primary"
              disabled={action.pending}
              onClick={async () => {
                const result = await action.run(
                  `/admin/accounts/${target.id}`,
                  { is_active: !target.is_active },
                  "PATCH",
                  "Acesso atualizado.",
                );
                if (result) setTarget(null);
              }}
            >
              Confirmar
            </button>
          </div>
        </Modal>
      )}
    </>
  );
}
function AdminPlans() {
  const query = useApi<Page<Plan>>("/admin/plans");
  const action = useAction();
  return (
    <section className="panel">
      <div className="section-head">
        <h2>Planos e IDs de preço</h2>
      </div>
      <p>
        Associe cada plano a um preço recorrente criado no Stripe com o mesmo
        valor e moeda. Alterações comerciais exigem um novo plano; o histórico
        de créditos permanece.
      </p>
      <ErrorBox error={query.error || action.error} />
      {query.data?.items.map((p) => (
        <form
          className="admin-plan"
          key={p.id}
          onSubmit={async (e) => {
            const data = formData(e);
            await action.run(
              `/admin/plans/${p.id}`,
              data,
              "PATCH",
              "Plano configurado.",
            );
          }}
        >
          <div>
            <h3>{p.name}</h3>
            <small>
              {money(p.price_minor, p.currency)} · {p.credits} créditos/ciclo
            </small>
          </div>
          <Field label="Preço recorrente do Stripe">
            <input
              name="stripe_price"
              defaultValue={p.stripe_price}
              required
              placeholder="price_…"
            />
          </Field>
          <Submit pending={action.pending}>Salvar</Submit>
        </form>
      ))}
    </section>
  );
}
function AdminRuntimes() {
  const query = useApi<
    Page<Release> & { build_available: boolean; build_source: string }
  >("/admin/runtime-releases", { interval: 5000 });
  const action = useAction();
  const [promote, setPromote] = useState<Release | null>(null);
  return (
    <>
      <section className="panel">
        <div className="section-head">
          <div>
            <h2>Versões do motor</h2>
            <p>Chatlens e genflow em bibliotecas isoladas.</p>
          </div>
          <button
            className="button primary"
            disabled={action.pending || !query.data?.build_available}
            onClick={() =>
              void action.run(
                "/admin/runtime-releases",
                {},
                "POST",
                "Construção enfileirada. Acompanhe em Trabalhos.",
              )
            }
          >
            <CloudUpload size={17} />
            Preparar atualização
          </button>
        </div>
        <div className="notice subtle">
          A preparação constrói e testa o checkout autorizado do servidor. Uma
          release só fica disponível depois das verificações. A promoção altera
          os novos trabalhos; execuções existentes mantêm sua versão.
        </div>
        <ErrorBox error={query.error || action.error} />
        {query.isPending ? (
          <Loading />
        ) : (
          <div className="releases">
            {query.data?.items.map((r) => (
              <article key={r.id} className="list-row release-row">
                <IconTile tone="accent" size="md">
                  <Layers3 size={18} />
                </IconTile>
                <div>
                  <h3>{r.name}</h3>
                  <p>
                    Chatlens {r.versions.chatlens} · genflow{" "}
                    {r.versions.genflow} · R {r.versions.R}
                  </p>
                  <small>{date(r.created_at, true)}</small>
                </div>
                {r.active ? (
                  <Badge state="succeeded">
                    <Check size={13} />
                    Em uso
                  </Badge>
                ) : (
                  <button
                    className="button small"
                    disabled={r.status !== "ready"}
                    onClick={() => setPromote(r)}
                  >
                    Usar esta versão
                  </button>
                )}
              </article>
            ))}
          </div>
        )}
        {!query.data?.build_available && (
          <p className="fine-print">
            Neste ambiente, a construção é feita pelo pipeline de publicação.
            Releases validadas podem ser promovidas aqui.
          </p>
        )}
      </section>
      {promote && (
        <Modal title="Promover esta release?" onClose={() => setPromote(null)}>
          <p>
            Novos trabalhos usarão <strong>{promote.name}</strong>. Você pode
            voltar a uma release anterior por esta mesma tela.
          </p>
          <ErrorBox error={action.error} />
          <div className="modal-actions">
            <button className="button" onClick={() => setPromote(null)}>
              Cancelar
            </button>
            <button
              className="button primary"
              disabled={action.pending}
              onClick={async () => {
                const result = await action.run(
                  `/admin/runtime-releases/${promote.id}/promote`,
                  {},
                  "POST",
                  "Release promovida.",
                );
                if (result) setPromote(null);
              }}
            >
              Promover versão
            </button>
          </div>
        </Modal>
      )}
    </>
  );
}
function AdminAudit() {
  const query = useApi<Page<Audit>>("/admin/audit-events?limit=100");
  return (
    <section className="panel table-panel">
      <div className="section-head">
        <h2>Registro de auditoria</h2>
      </div>
      <ErrorBox error={query.error} />
      {query.isPending ? (
        <Loading />
      ) : (
        <table>
          <thead>
            <tr>
              <th>Data</th>
              <th>Ação</th>
              <th>Responsável</th>
              <th>Recurso</th>
            </tr>
          </thead>
          <tbody>
            {query.data?.items.map((e) => (
              <tr key={e.id}>
                <td>{date(e.created_at, true)}</td>
                <td>{e.action}</td>
                <td>
                  <code>{e.actor_id?.slice(0, 8) ?? "Sistema"}</code>
                </td>
                <td>
                  <code>{e.target.slice(0, 16)}</code>
                </td>
              </tr>
            ))}
          </tbody>
        </table>
      )}
    </section>
  );
}
