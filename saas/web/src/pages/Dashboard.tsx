import { useState } from "react";
import { Link } from "react-router-dom";
import {
  Activity,
  ArrowRight,
  ArrowUpRight,
  FileSearch,
  HeartHandshake,
  Layers3,
  MessageSquare,
  Plus,
  Sparkles,
  Users,
  Workflow,
} from "lucide-react";
import {
  Badge,
  date,
  Empty,
  ErrorBox,
  IconTile,
  kindLabels,
  Loading,
  number,
  PageHead,
  useApi,
  useSession,
} from "../lib";
import type { Conversation, Job } from "../types";
import { ImportModal } from "./Import";

type DashboardData = {
  conversations: number;
  imports: number;
  analyses: number;
  active_jobs: number;
  recent_jobs: Job[];
  recent_conversations: Conversation[];
};

const statTones = ["accent", "warm", "violet", "info"] as const;

export function Dashboard() {
  const query = useApi<DashboardData>("/dashboard", { interval: 5000 });
  const { me, workspace } = useSession();
  const [upload, setUpload] = useState(false);
  const data = query.data;
  return (
    <>
      <PageHead
        eyebrow="SEU PANORAMA"
        title={`Olá, ${me.user.name.split(" ")[0]}.`}
        description="Organize conversas, transcreva mídias e descubra padrões com evidências."
      >
        <span className="today">
          {new Intl.DateTimeFormat("pt-BR", {
            day: "numeric",
            month: "long",
          }).format(new Date())}
        </span>
        <button
          className="button primary"
          onClick={() => setUpload(true)}
          disabled={workspace.role === "viewer"}
        >
          <Plus size={17} />
          Importar conversa
        </button>
      </PageHead>

      <section className="hero-compact">
        <div className="hero-compact-body">
          <span className="pill">
            <span className="tiny-dot" /> FLUXO DO CHATLENS
          </span>
          <h2>Suas conversas com mais clareza e contexto.</h2>
          <p>
            Importe um ZIP do WhatsApp, vincule contatos, processe áudios e
            imagens e aplique diferentes prompts sobre a mesma versão.
          </p>
        </div>
        <div className="hero-compact-actions">
          <Link to="/contacts" className="button small">
            <Users size={15} />
            Contatos
          </Link>
          <Link to="/prompts" className="button small secondary">
            <Sparkles size={15} />
            Prompts
          </Link>
        </div>
      </section>

      {query.isPending ? (
        <Loading />
      ) : query.error ? (
        <ErrorBox error={query.error} />
      ) : (
        data && (
          <>
            <div className="stats-grid">
              {(
                [
                  [
                    MessageSquare,
                    "Conversas organizadas",
                    data.conversations,
                    "conversations",
                  ],
                  [
                    Layers3,
                    "Arquivos importados",
                    data.imports,
                    "conversations",
                  ],
                  [FileSearch, "Análises criadas", data.analyses, "analyses"],
                  [
                    Activity,
                    "Trabalhos em andamento",
                    data.active_jobs,
                    "jobs",
                  ],
                ] as const
              ).map(([Icon, label, value, path], i) => (
                <Link
                  to={"/" + path}
                  className="stat-card card-interactive"
                  key={label}
                >
                  <div className="stat-card-top">
                    <IconTile tone={statTones[i]} size="sm">
                      <Icon size={17} />
                    </IconTile>
                    <ArrowUpRight className="stat-arrow" size={15} />
                  </div>
                  <strong>{number(value)}</strong>
                  <span>{label}</span>
                </Link>
              ))}
            </div>
            <div className="dashboard-columns">
              <section className="panel">
                <div className="section-head">
                  <h2>Conversas recentes</h2>
                  <Link to="/conversations">
                    Ver todas <ArrowRight size={14} />
                  </Link>
                </div>
                {data.recent_conversations.length ? (
                  <div className="conversation-list">
                    {data.recent_conversations.map((c) => (
                      <Link
                        className="list-row"
                        to={`/conversations/${c.id}`}
                        key={c.id}
                      >
                        <IconTile
                          tone={c.purpose === "business" ? "warm" : "accent"}
                          size="md"
                        >
                          <MessageSquare size={17} />
                        </IconTile>
                        <div>
                          <strong>{c.title}</strong>
                          <small>
                            {c.contact ? `${c.contact.name} · ` : ""}
                            {c.latest_snapshot
                              ? `${number(c.latest_snapshot.summary.message_count)} mensagens`
                              : "Aguardando importação"}{" "}
                            · {c.import_count}{" "}
                            {c.import_count === 1 ? "arquivo" : "arquivos"}
                          </small>
                        </div>
                        <Badge>
                          {c.purpose === "business" ? "Trabalho" : "Pessoal"}
                        </Badge>
                        <ArrowUpRight className="row-arrow" size={15} />
                      </Link>
                    ))}
                  </div>
                ) : (
                  <Empty
                    title="Sua primeira conversa começa aqui"
                    description="Importe um ZIP do WhatsApp para explorar mensagens, mídias e novos pontos de vista."
                  >
                    <button
                      className="button secondary"
                      onClick={() => setUpload(true)}
                      disabled={workspace.role === "viewer"}
                    >
                      Escolher arquivo <Plus size={16} />
                    </button>
                  </Empty>
                )}
              </section>
              <section className="panel activity-panel">
                <div className="section-head">
                  <h2>Últimas atividades</h2>
                  <Link to="/jobs">
                    Ver fila <ArrowUpRight size={14} />
                  </Link>
                </div>
                {data.recent_jobs.length ? (
                  <div className="activity-list">
                    {data.recent_jobs.map((j) => (
                      <Link key={j.id} to="/jobs" className="list-row">
                        <span className={`activity-dot ${j.state}`} />
                        <div>
                          <strong>{kindLabels[j.kind]}</strong>
                          <small>{date(j.created_at, true)}</small>
                        </div>
                        <Badge state={j.state} />
                      </Link>
                    ))}
                  </div>
                ) : (
                  <Empty
                    title="Tudo pronto para começar"
                    description="O progresso das suas importações e análises aparece aqui."
                  />
                )}
              </section>
            </div>
          </>
        )
      )}

      <div className="section-head explore-head">
        <div>
          <span className="eyebrow">PERSPECTIVAS PRONTAS</span>
          <h2>O que você quer entender melhor?</h2>
        </div>
        <Link to="/prompts">
          Explorar prompts <ArrowRight size={14} />
        </Link>
      </div>
      <div className="use-case-grid">
        <Link
          to="/prompts?category=personal"
          className="use-case card-interactive"
        >
          <IconTile tone="accent" size="md">
            <HeartHandshake size={20} />
          </IconTile>
          <div>
            <span className="eyebrow">VIDA PESSOAL</span>
            <h3>Entenda melhor suas relações</h3>
            <p>
              Revisite momentos, perceba padrões de comunicação e reflita sobre
              suas relações.
            </p>
          </div>
          <ArrowUpRight className="row-arrow" size={18} />
        </Link>
        <Link
          to="/prompts?category=business"
          className="use-case business card-interactive"
        >
          <IconTile tone="warm" size="md">
            <Workflow size={20} />
          </IconTile>
          <div>
            <span className="eyebrow">TRABALHO</span>
            <h3>Boas conversas, melhores decisões</h3>
            <p>
              Encontre necessidades, acompanhe acordos e descubra oportunidades
              com seus contatos.
            </p>
          </div>
          <ArrowUpRight className="row-arrow" size={18} />
        </Link>
      </div>
      {upload && <ImportModal onClose={() => setUpload(false)} />}
    </>
  );
}
