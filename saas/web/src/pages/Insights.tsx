import { useState } from "react";
import { Link, useParams, useSearchParams } from "react-router-dom";
import ReactMarkdown from "react-markdown";
import remarkGfm from "remark-gfm";
import {
  ArrowLeft,
  ArrowUpRight,
  BookOpen,
  Check,
  Copy,
  FileSearch,
  History,
  Pencil,
  Plus,
  Sparkles,
} from "lucide-react";
import {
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
  PageHead,
  Submit,
  useAction,
  useApi,
  useSession,
  useToast,
} from "../lib";
import type { Analysis, Contact, Page, Prompt } from "../types";
import { MessageReader } from "./Conversations";

export function PromptsPage() {
  const query = useApi<Page<Prompt>>("/prompts?limit=100");
  const [params] = useSearchParams();
  const [category, setCategory] = useState(params.get("category") ?? "");
  const [editor, setEditor] = useState<Prompt | "new" | null>(null);
  const { workspace } = useSession();
  const rows = query.data?.items.filter(
    (p) => !category || p.category === category,
  );
  return (
    <>
      <PageHead
        eyebrow="PERGUNTAS QUE ABREM CAMINHOS"
        title="Sua biblioteca de prompts"
        description="Explore perspectivas prontas ou crie suas próprias perguntas."
      >
        <button
          className="button primary"
          disabled={workspace.role === "viewer"}
          onClick={() => setEditor("new")}
        >
          <Plus size={18} />
          Criar prompt
        </button>
      </PageHead>
      <div className="toolbar">
        <div className="segmented">
          {[
            ["", "Todos"],
            ["personal", "Pessoal"],
            ["business", "Trabalho"],
            ["custom", "Meus prompts"],
          ].map(([v, label]) => (
            <button
              key={v}
              className={category === v ? "selected" : ""}
              onClick={() => setCategory(v)}
            >
              {label}
            </button>
          ))}
        </div>
        <span className="muted">
          {rows?.length ?? 0} perspectivas disponíveis
        </span>
      </div>
      <ErrorBox error={query.error} />
      {query.isPending ? (
        <Loading />
      ) : rows?.length ? (
        <div className="prompt-grid">
          {rows.map((p) => (
            <article className="prompt-card card-interactive" key={p.id}>
              <div className="card-top">
                <IconTile
                  tone={
                    p.category === "business"
                      ? "warm"
                      : p.category === "custom"
                        ? "violet"
                        : "accent"
                  }
                  size="md"
                >
                  <Sparkles size={17} />
                </IconTile>
                <Badge>
                  {p.kind === "image"
                    ? "Imagem"
                    : p.category === "personal"
                      ? "Pessoal"
                      : p.category === "business"
                        ? "Trabalho"
                        : "Personalizado"}
                </Badge>
              </div>
              <h2>{p.name}</h2>
              <p>{p.versions[0]?.body}</p>
              <div className="card-footer">
                <span>
                  <History size={14} />
                  Versão {p.versions[0]?.number}
                </span>
                <button className="text-button" onClick={() => setEditor(p)}>
                  <Pencil size={15} />
                  {workspace.role === "viewer" ? "Visualizar" : "Abrir prompt"}
                </button>
              </div>
            </article>
          ))}
        </div>
      ) : (
        <section className="panel">
          <Empty
            title="A sua próxima pergunta começa aqui"
            description="Crie um prompt sobre algo específico que você quer entender nas conversas."
          >
            <button className="button" onClick={() => setEditor("new")}>
              Criar prompt
            </button>
          </Empty>
        </section>
      )}
      {editor && (
        <PromptEditor
          prompt={editor === "new" ? undefined : editor}
          onClose={() => setEditor(null)}
        />
      )}
    </>
  );
}
function PromptEditor({
  prompt,
  onClose,
}: {
  prompt?: Prompt;
  onClose: () => void;
}) {
  const action = useAction();
  const { workspace } = useSession();
  const [version, setVersion] = useState(prompt?.versions[0]?.id ?? "");
  const [body, setBody] = useState(prompt?.versions[0]?.body ?? "");
  const [name, setName] = useState(prompt?.name ?? "");
  const readOnly = workspace.role === "viewer";
  return (
    <Modal
      title={prompt ? prompt.name : "Criar um novo prompt"}
      onClose={onClose}
      wide
    >
      <form
        onSubmit={async (e) => {
          const data = formData(e);
          let result;
          if (prompt) {
            result = await action.run(
              `/prompts/${prompt.id}/versions`,
              { body },
              "POST",
              "Nova versão criada.",
            );
            if (result && name !== prompt.name)
              result = await action.run(
                `/prompts/${prompt.id}`,
                { name },
                "PATCH",
              );
          } else
            result = await action.run(
              "/prompts",
              { ...data, name, body },
              "POST",
              "Prompt criado.",
            );
          if (result) onClose();
        }}
      >
        <Field label="Nome do prompt">
          <input
            required
            maxLength={140}
            value={name}
            onChange={(e) => setName(e.target.value)}
            disabled={readOnly}
          />
        </Field>
        {!prompt && (
          <Field label="Usar para">
            <select name="kind">
              <option value="analysis">Análise da conversa</option>
              <option value="image">Descrição de imagens</option>
            </select>
          </Field>
        )}
        {prompt && (
          <Field label="Histórico de versões">
            <select
              value={version}
              onChange={(e) => {
                setVersion(e.target.value);
                setBody(
                  prompt.versions.find((v) => v.id === e.target.value)!.body,
                );
              }}
            >
              {prompt.versions.map((v) => (
                <option value={v.id} key={v.id}>
                  Versão {v.number} · {date(v.created_at, true)}
                </option>
              ))}
            </select>
          </Field>
        )}
        <Field
          label="O que você quer que a IA observe?"
          hint="Seja específico. Peça referências às mensagens e diferencie fatos de hipóteses."
        >
          <textarea
            rows={10}
            value={body}
            onChange={(e) => setBody(e.target.value)}
            required
            maxLength={20000}
            readOnly={readOnly}
            placeholder="Ex.: Identifique acordos que ainda não foram confirmados. Cite as mensagens e sugira perguntas para esclarecer cada ponto."
          />
        </Field>
        <div className="editor-footer">
          <span>{body.length.toLocaleString("pt-BR")} / 20.000 caracteres</span>
          {prompt && (
            <span>Salvar cria uma versão nova; as anteriores permanecem.</span>
          )}
        </div>
        <ErrorBox error={action.error} />
        <div className="modal-actions">
          {prompt && !readOnly && (
            <>
              <button
                type="button"
                className="button"
                disabled={action.pending}
                onClick={async () => {
                  if (
                    await action.run(
                      "/prompts",
                      {
                        name: `${name} (cópia)`.slice(0, 140),
                        body,
                        kind: prompt.kind,
                      },
                      "POST",
                      "Prompt duplicado.",
                    )
                  )
                    onClose();
                }}
              >
                Duplicar
              </button>
              <button
                type="button"
                className="button danger-ghost"
                disabled={action.pending}
                onClick={async () => {
                  if (
                    await action.run(
                      `/prompts/${prompt.id}`,
                      { archived: true },
                      "PATCH",
                      "Prompt arquivado. As análises existentes foram preservadas.",
                    )
                  )
                    onClose();
                }}
              >
                Arquivar
              </button>
            </>
          )}
          <button type="button" className="button" onClick={onClose}>
            Fechar
          </button>
          {!readOnly && (
            <Submit pending={action.pending}>
              {prompt ? "Salvar nova versão" : "Criar prompt"}
            </Submit>
          )}
        </div>
      </form>
    </Modal>
  );
}

export function AnalysesPage() {
  const [contactId, setContactId] = useState("");
  const contacts = useApi<Page<Contact>>("/contacts?limit=100");
  const query = useApi<Page<Analysis>>(
    contactId
      ? `/analyses?contact_id=${encodeURIComponent(contactId)}`
      : "/analyses",
  );
  const [compare, setCompare] = useState<string[]>([]);
  const [showCompare, setShowCompare] = useState(false);
  return (
    <>
      <PageHead
        eyebrow="DO CONTEXTO À REFLEXÃO"
        title="Análises"
        description="Volte às descobertas, confira as evidências e compare perspectivas."
      >
        <Link to="/conversations" className="button primary">
          <Plus size={18} />
          Analisar uma conversa
        </Link>
      </PageHead>
      {(contacts.data?.items.length ?? 0) > 0 && (
        <div className="toolbar">
          <span className="muted">
            {query.data?.items.length ?? 0}{" "}
            {(query.data?.items.length ?? 0) === 1 ? "análise" : "análises"}
          </span>
          <select
            className="toolbar-select"
            aria-label="Filtrar análises por contato"
            value={contactId}
            onChange={(e) => {
              setContactId(e.target.value);
              setCompare([]);
            }}
          >
            <option value="">Todos os contatos</option>
            <option value="none">Sem contato</option>
            {contacts.data?.items.map((c) => (
              <option key={c.id} value={c.id}>
                {c.name}
              </option>
            ))}
          </select>
        </div>
      )}
      {compare.length > 0 && (
        <div className="compare-bar">
          <span>{compare.length} de 2 análises selecionadas</span>
          <button
            className="button small"
            disabled={compare.length !== 2}
            onClick={() => setShowCompare(true)}
          >
            Comparar perspectivas
          </button>
          <button className="text-button" onClick={() => setCompare([])}>
            Limpar
          </button>
        </div>
      )}
      <ErrorBox error={query.error} />
      {query.isPending ? (
        <Loading />
      ) : query.data?.items.length ? (
        <div className="analysis-list">
          {query.data.items.map((a) => (
            <article className="analysis-card card-interactive" key={a.id}>
              <label className="compare-check">
                <input
                  type="checkbox"
                  aria-label={`Selecionar ${a.prompt_name} para comparar`}
                  checked={compare.includes(a.id)}
                  disabled={compare.length === 2 && !compare.includes(a.id)}
                  onChange={(e) =>
                    setCompare(
                      e.target.checked
                        ? [...compare, a.id]
                        : compare.filter((id) => id !== a.id),
                    )
                  }
                />
              </label>
              <IconTile tone="accent" size="lg">
                <FileSearch size={20} />
              </IconTile>
              <Link className="analysis-card-body" to={`/analyses/${a.id}`}>
                <span className="eyebrow">
                  {a.conversation_title}
                  {a.contact ? ` · ${a.contact.name}` : ""}
                </span>
                <h2>{a.prompt_name}</h2>
                <div className="analysis-meta">
                  <span>{date(a.created_at, true)}</span>
                  <span>{a.model}</span>
                  <span>
                    {a.parts} {a.parts === 1 ? "parte" : "partes"}
                  </span>
                  {a.used_contact_context && <Badge>Contexto do contato</Badge>}
                  {a.fixture && <Badge>Teste sintético</Badge>}
                </div>
              </Link>
              <Link
                to={`/analyses/${a.id}`}
                className="icon-button"
                aria-label={`Abrir ${a.prompt_name}`}
              >
                <ArrowUpRight size={20} />
              </Link>
            </article>
          ))}
        </div>
      ) : (
        <section className="panel">
          <Empty
            title={
              contactId
                ? "Nenhuma análise para este contato"
                : "Seu primeiro insight está por vir"
            }
            description={
              contactId
                ? "Escolha outro contato ou rode uma análise em uma conversa vinculada."
                : "Abra uma conversa, escolha um prompt e revise o consumo antes de iniciar."
            }
          >
            {contactId ? (
              <button className="button" onClick={() => setContactId("")}>
                Mostrar todas as análises
              </button>
            ) : (
              <Link to="/conversations" className="button secondary">
                Escolher conversa <ArrowUpRight size={16} />
              </Link>
            )}
          </Empty>
        </section>
      )}
      {showCompare && (
        <Modal
          title="Compare duas perspectivas"
          onClose={() => setShowCompare(false)}
          wide
        >
          <p className="modal-description">
            Observe o modelo, a versão e o período. Resultados diferentes são
            interpretações que precisam ser conferidas nas mensagens.
          </p>
          <div className="comparison">
            <Comparison id={compare[0]} />
            <Comparison id={compare[1]} />
          </div>
        </Modal>
      )}
    </>
  );
}
function Comparison({ id }: { id: string }) {
  const query = useApi<Analysis>(`/analyses/${id}`);
  return (
    <div className="comparison-column">
      {query.isPending ? (
        <Loading />
      ) : query.data ? (
        <>
          <h3>{query.data.prompt_name}</h3>
          <small>
            {query.data.conversation_title} · {query.data.model} ·{" "}
            {query.data.period}
          </small>
          <p className="fine-print">
            Versão da conversa: {query.data.snapshot_id.slice(0, 8)}
            {query.data.contact_context
              ? ` · Contexto: ${query.data.contact_context.name}`
              : ""}
          </p>
          {query.data.results?.map((r, i) => (
            <div className="markdown" key={i}>
              <ReactMarkdown
                remarkPlugins={[remarkGfm]}
                components={{
                  img: ({ alt }) => (
                    <span>[Imagem: {alt || "conteúdo externo"}]</span>
                  ),
                  a: ({ href, children }) => (
                    <a href={href} target="_blank" rel="noopener noreferrer">
                      {children}
                    </a>
                  ),
                }}
              >
                {r.text}
              </ReactMarkdown>
            </div>
          ))}
        </>
      ) : (
        <ErrorBox error={query.error} />
      )}
    </div>
  );
}
export function AnalysisPage() {
  const { id } = useParams();
  const query = useApi<Analysis>(`/analyses/${id}`);
  const [citation, setCitation] = useState<number | null>(null);
  const [prompt, setPrompt] = useState(false);
  const toast = useToast();
  if (query.isPending) return <Loading />;
  const a = query.data;
  if (!a) return <ErrorBox error={query.error} />;
  return (
    <>
      <Link to="/analyses" className="back-link">
        <ArrowLeft size={16} />
        Análises
      </Link>
      <PageHead
        eyebrow={
          a.contact
            ? `${a.conversation_title} · ${a.contact.name}`
            : a.conversation_title
        }
        title={a.prompt_name}
        description={`${date(a.created_at, true)} · ${a.model} · Prompt v${a.prompt_version}`}
      >
        <button className="button" onClick={() => setPrompt(true)}>
          <BookOpen size={16} />
          Ver prompt
        </button>
        <button
          className="button"
          onClick={async () => {
            try {
              await navigator.clipboard.writeText(
                a.results?.map((r) => r.text).join("\n\n") ?? "",
              );
              toast("Texto copiado.");
            } catch {
              toast("Não foi possível copiar o texto neste navegador.");
            }
          }}
        >
          <Copy size={16} />
          Copiar
        </button>
      </PageHead>
      {a.fixture && (
        <div className="notice">
          Esta é uma resposta sintética para validar a aplicação. Não use estas
          conclusões como uma análise real.
        </div>
      )}
      {a.partial && (
        <div className="notice">
          Esta execução foi interrompida. As partes concluídas estão preservadas
          abaixo; a cobertura é parcial.
        </div>
      )}
      {a.parts > 1 && !a.results?.some((r) => r.final_synthesis) && (
        <div className="notice subtle">
          Esta análise está organizada em {a.parts} partes. As conclusões de
          cada parte se referem ao trecho identificado; não equivalem a uma
          síntese de toda a conversa.
        </div>
      )}
      <div className="analysis-layout">
        <div>
          {a.results
            ?.slice()
            .sort(
              (x, y) => Number(y.final_synthesis) - Number(x.final_synthesis),
            )
            .map((r, i) => (
              <article className="panel analysis-result" key={i}>
                <div className="result-kicker">
                  <Badge>
                    {r.period_key === "all"
                      ? "Conversa selecionada"
                      : r.period_key}
                  </Badge>
                  <span>
                    {r.final_synthesis
                      ? "Síntese conjunta"
                      : r.synthesis
                        ? "Síntese intermediária"
                        : `Parte ${r.part}`}
                  </span>
                </div>
                {r.evidence_warning && (
                  <div className="notice">
                    Algumas afirmações não têm referências válidas. Confira o
                    contexto antes de tirar conclusões.
                  </div>
                )}
                <div className="markdown">
                  <ReactMarkdown
                    remarkPlugins={[remarkGfm]}
                    components={{
                      img: ({ alt }) => (
                        <span>[Imagem: {alt || "conteúdo externo"}]</span>
                      ),
                      a: ({ href, children }) => {
                        const match = href?.match(/^#evidence-(\d+)$/);
                        return match ? (
                          <button
                            className="citation"
                            onClick={() => setCitation(Number(match[1]))}
                          >
                            {children}
                          </button>
                        ) : (
                          <a
                            href={href}
                            target="_blank"
                            rel="noopener noreferrer"
                          >
                            {children}
                          </a>
                        );
                      },
                    }}
                  >
                    {r.text.replace(/\[\[MSG-(\d+)\]\]/g, "[$1](#evidence-$1)")}
                  </ReactMarkdown>
                </div>
              </article>
            ))}
        </div>
        <aside className="analysis-aside">
          <IconTile tone="accent" size="md">
            <Sparkles size={18} />
          </IconTile>
          <h3>Um ponto de partida.</h3>
          <p>
            Uma análise ajuda a formular perguntas. Contexto, ambiguidades e
            perspectivas diferentes continuam importantes.
          </p>
          <div className="aside-divider" />
          <h4>Confira as referências</h4>
          <p>
            Toque nos números destacados para abrir as mensagens que sustentam
            uma observação.
          </p>
          <Link
            className="button small"
            to={`/conversations/${a.conversation_id}?snapshot=${a.snapshot_id}`}
          >
            Abrir esta versão <ArrowUpRight size={15} />
          </Link>
          {a.contact_context ? (
            <>
              <div className="aside-divider" />
              <h4>Contexto do contato usado</h4>
              <p>
                <strong>{a.contact_context.name}</strong> ·{" "}
                {contactKinds[a.contact_context.kind] ?? a.contact_context.kind}
              </p>
              {a.contact_context.notes && (
                <p className="aside-contact-notes">{a.contact_context.notes}</p>
              )}
            </>
          ) : a.contact ? (
            <>
              <div className="aside-divider" />
              <h4>Contato da conversa</h4>
              <p>
                <strong>{a.contact.name}</strong> ·{" "}
                {contactKinds[a.contact.kind] ?? a.contact.kind} (contexto não
                enviado nesta análise)
              </p>
            </>
          ) : null}
          <div className="aside-divider" />
          <small>
            <Check size={14} /> Versão e prompt preservados.
          </small>
        </aside>
      </div>
      {citation !== null && (
        <Modal
          title={`Evidência · Mensagem #${citation}`}
          onClose={() => setCitation(null)}
          wide
        >
          <MessageReader snapshotId={a.snapshot_id} ordinal={citation} />
        </Modal>
      )}
      {prompt && (
        <Modal
          title={`Prompt · versão ${a.prompt_version}`}
          onClose={() => setPrompt(false)}
        >
          <p className="preserve-text">{a.prompt}</p>
          {a.contact_context && (
            <div className="prompt-contact-snapshot">
              <h4>Contexto do contato enviado</h4>
              <p>
                <strong>{a.contact_context.name}</strong> ·{" "}
                {contactKinds[a.contact_context.kind] ?? a.contact_context.kind}
              </p>
              {a.contact_context.notes ? (
                <p className="preserve-text">{a.contact_context.notes}</p>
              ) : (
                <p className="muted">
                  Sem notas cadastradas no momento da execução.
                </p>
              )}
            </div>
          )}
        </Modal>
      )}
    </>
  );
}
