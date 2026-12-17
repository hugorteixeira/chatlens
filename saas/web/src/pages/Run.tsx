import { useId, useState } from "react";
import { useNavigate } from "react-router-dom";
import { useQueryClient } from "@tanstack/react-query";
import {
  ArrowRight,
  Check,
  Image,
  Info,
  LoaderCircle,
  Mic,
  RefreshCw,
  type LucideIcon,
  ShieldCheck,
  Sparkles,
  Users,
} from "lucide-react";
import {
  api,
  contactKinds,
  ErrorBox,
  errorText,
  Field,
  Modal,
  number,
  useApi,
  useCapabilities,
  useSession,
} from "../lib";
import { ComboBox } from "../ui/ComboBox";
import type {
  Billing,
  Conversation,
  Page,
  Profile,
  Prompt,
  Quote,
  Snapshot,
} from "../types";
import "./run.css";

const processingOptions = [
  [Mic, "audio", "Transcrever áudios", "Transforme mensagens de voz em texto."],
  [Image, "image", "Descrever imagens", "Inclua o contexto visual na análise."],
  [
    ShieldCheck,
    "pseudonymize",
    "Usar pseudônimos",
    "Substitua os nomes dos participantes.",
  ],
] as const;

function ProcessingOption({
  icon: Icon,
  title,
  description,
  checked,
  disabled,
  onChange,
}: {
  icon: LucideIcon;
  title: string;
  description: string;
  checked: boolean;
  disabled?: boolean;
  onChange: (checked: boolean) => void;
}) {
  const id = useId();
  return (
    <label className="processing-option">
      <Icon size={21} strokeWidth={1.8} aria-hidden="true" />
      <span>
        <strong id={id}>{title}</strong>
        <small id={id + "-hint"}>{description}</small>
      </span>
      <input
        type="checkbox"
        checked={checked}
        disabled={disabled}
        aria-labelledby={id}
        aria-describedby={id + "-hint"}
        onChange={(e) => onChange(e.target.checked)}
      />
      <span className="processing-check" aria-hidden="true">
        {checked && <Check size={14} strokeWidth={3} />}
      </span>
    </label>
  );
}

export function RunModal({
  kind,
  snapshot,
  conversation,
  onClose,
}: {
  kind: "analysis" | "processing";
  snapshot: Snapshot;
  conversation?: Conversation;
  onClose: () => void;
}) {
  const { workspace } = useSession();
  const navigate = useNavigate();
  const cache = useQueryClient();
  const caps = useCapabilities();
  const prompts = useApi<Page<Prompt>>("/prompts?limit=100");
  const billing = useApi<Billing>("/billing/summary");
  const contact = conversation?.contact ?? null;
  const [selectedPrompts, setSelectedPrompts] = useState<string[] | null>(null);
  const [profileId, setProfileId] = useState("");
  const [audioId, setAudioId] = useState("");
  const [imageId, setImageId] = useState("");
  const [period, setPeriod] = useState("all");
  const [synthesize, setSynthesize] = useState(true);
  const [includeContactContext, setIncludeContactContext] = useState(() =>
    Boolean(contact && !snapshot.pseudonymized),
  );
  const [from, setFrom] = useState("");
  const [to, setTo] = useState("");
  const [actions, setActions] = useState<string[]>(["audio", "image"]);
  const [force, setForce] = useState(false);
  const hasMedia = actions.includes("audio") || actions.includes("image");
  function toggleAction(value: string, checked: boolean) {
    const next = checked
      ? [...actions, value]
      : actions.filter((a) => a !== value);
    setActions(next);
    if (!next.includes("audio") && !next.includes("image")) setForce(false);
  }
  const [imagePrompt, setImagePrompt] = useState(
    "Descreva os elementos visíveis relevantes ao contexto da conversa. Não identifique pessoas nem infira atributos sensíveis.",
  );
  const [quotes, setQuotes] = useState<Quote[]>([]);
  const [pending, setPending] = useState(false);
  const [error, setError] = useState("");
  const models = caps.data?.models ?? [];
  const chosen = (id: string, type: string) =>
    id || models.find((m) => m.kind === type && m.available)?.id || "";
  const analysisPrompts =
    prompts.data?.items.filter((p) => p.kind === "analysis") ?? [];
  const promptIds =
    selectedPrompts ?? analysisPrompts.slice(0, 1).map((p) => p.versions[0].id);
  const total = quotes.reduce((sum, q) => sum + q.max_credits, 0);
  async function estimate() {
    setPending(true);
    setError("");
    try {
      const results: Quote[] = [];
      if (kind === "analysis") {
        if (!promptIds.length) throw new Error("Escolha ao menos um prompt.");
        for (const id of promptIds)
          results.push(
            await api<Quote>("/analysis-quotes", {
              method: "POST",
              workspace: workspace.id,
              data: {
                snapshot_id: snapshot.id,
                profile_id: chosen(profileId, "analysis"),
                prompt_version_id: id,
                period,
                synthesize,
                from_date: from || null,
                to_date: to || null,
                include_contact_context: Boolean(
                  contact && includeContactContext,
                ),
              },
            }),
          );
      } else
        results.push(
          await api<Quote>("/processing-quotes", {
            method: "POST",
            workspace: workspace.id,
            data: {
              snapshot_id: snapshot.id,
              actions,
              audio_profile_id: chosen(audioId, "audio"),
              image_profile_id: chosen(imageId, "image"),
              image_prompt: imagePrompt,
              force,
            },
          }),
        );
      setQuotes(results);
    } catch (e) {
      setError(errorText(e));
    } finally {
      setPending(false);
    }
  }
  async function start() {
    setPending(true);
    setError("");
    try {
      for (const quote of quotes)
        await api(`/${kind === "analysis" ? "analysis" : "processing"}-runs`, {
          method: "POST",
          workspace: workspace.id,
          data: { quote_id: quote.id },
          idempotencyKey: `run-${quote.id}`,
        });
      await cache.invalidateQueries({ queryKey: [workspace.id] });
      onClose();
      navigate("/jobs");
    } catch (e) {
      setError(errorText(e));
    } finally {
      setPending(false);
    }
  }
  return (
    <Modal
      title={
        kind === "analysis"
          ? "Um novo olhar para esta conversa"
          : "Prepare o contexto da conversa"
      }
      onClose={() => {
        if (!pending) onClose();
      }}
      wide
    >
      <p className="modal-description">
        {kind === "analysis"
          ? "Escolha as perguntas que quer fazer. Cada prompt cria uma análise independente, com referências às mensagens."
          : "O resultado será salvo em uma nova versão da conversa."}
      </p>
      {quotes.length ? (
        <div className="quote-review">
          <div className="quote-icon">
            <Sparkles size={27} />
          </div>
          <span className="eyebrow">TUDO PRONTO PARA COMEÇAR</span>
          <h3>
            {number(total)} <span>créditos no máximo</span>
          </h3>
          <p>
            {quotes.reduce((s, q) => s + q.units, 0)} etapas · {quotes.length}{" "}
            {quotes.length === 1 ? "execução" : "execuções"} · Saldo:{" "}
            {number(billing.data?.available_credits ?? 0)}
          </p>
          <div className="quote-lines">
            {quotes.flatMap((q, i) =>
              q.steps.map((step, j) => (
                <div key={`${i}-${j}`}>
                  <span>
                    {kind === "analysis"
                      ? `Análise ${i + 1} · ${step.period_key === "all" ? "Conversa completa" : step.period_key} · Parte ${step.part}`
                      : ({
                          audio: "Transcrição de áudio",
                          image: "Descrição de imagem",
                          pseudonymize: "Aplicação de pseudônimos",
                        }[step.action] ?? step.action)}
                  </span>
                  <strong>{step.credits} créditos</strong>
                </div>
              )),
            )}
          </div>
          {quotes[0].contact_context && (
            <div className="notice subtle">
              <Users size={18} />
              <span>
                Contexto do contato incluído:{" "}
                <strong>{quotes[0].contact_context.name}</strong> (
                {contactKinds[quotes[0].contact_context.kind] ??
                  quotes[0].contact_context.kind}
                )
                {quotes[0].contact_context.notes
                  ? " com notas cadastradas."
                  : "."}
              </span>
            </div>
          )}
          <div className="notice subtle">
            <ShieldCheck size={19} />
            <span>{quotes[0].notice}</span>
          </div>
          {caps.data?.provider_mode === "fixture" && (
            <div className="notice">
              Este ambiente usa respostas sintéticas e créditos de teste.
            </div>
          )}
          <ErrorBox error={error} />
          <div className="modal-actions">
            <button
              className="button"
              disabled={pending}
              onClick={() => setQuotes([])}
            >
              Ajustar seleção
            </button>
            <button
              className="button primary"
              disabled={
                pending || total > (billing.data?.available_credits ?? 0)
              }
              onClick={() => void start()}
            >
              {pending ? (
                <LoaderCircle className="spin" size={17} />
              ) : (
                <Check size={17} />
              )}
              Confirmar e iniciar
            </button>
          </div>
          {total > (billing.data?.available_credits ?? 0) && (
            <p className="danger-text">
              Saldo insuficiente. Revise a seleção ou seu plano.
            </p>
          )}
        </div>
      ) : (
        <>
          {kind === "analysis" ? (
            <>
              <ModelSelect
                models={models}
                kind="analysis"
                value={chosen(profileId, "analysis")}
                onChange={setProfileId}
              />
              <div className="field">
                <span>O que você quer explorar?</span>
                <div className="prompt-options">
                  {analysisPrompts.map((p) => (
                    <label
                      className={`prompt-option ${promptIds.includes(p.versions[0].id) ? "selected" : ""}`}
                      key={p.id}
                    >
                      <input
                        type="checkbox"
                        checked={promptIds.includes(p.versions[0].id)}
                        onChange={(e) =>
                          setSelectedPrompts(
                            e.target.checked
                              ? [...promptIds, p.versions[0].id]
                              : promptIds.filter((v) => v !== p.versions[0].id),
                          )
                        }
                      />
                      <div>
                        <strong>{p.name}</strong>
                        <small>
                          {p.category === "business"
                            ? "Trabalho"
                            : p.category === "personal"
                              ? "Pessoal"
                              : "Seu prompt"}{" "}
                          · Versão {p.versions[0].number}
                        </small>
                      </div>
                    </label>
                  ))}
                </div>
              </div>
              <div className="form-grid">
                <Field label="Organizar a análise por">
                  <select
                    value={period}
                    onChange={(e) => setPeriod(e.target.value)}
                  >
                    {[
                      ["all", "Conversa completa"],
                      ["year", "Ano"],
                      ["month", "Mês"],
                      ["week", "Semana"],
                      ["day", "Dia"],
                    ].map(([v, l]) => (
                      <option key={v} value={v}>
                        {l}
                      </option>
                    ))}
                  </select>
                </Field>
                <Field label="A partir de (opcional)">
                  <input
                    type="date"
                    value={from}
                    onChange={(e) => setFrom(e.target.value)}
                  />
                </Field>
                <Field label="Até (opcional)">
                  <input
                    type="date"
                    value={to}
                    min={from}
                    onChange={(e) => setTo(e.target.value)}
                  />
                </Field>
              </div>
              <label className="check-row">
                <input
                  type="checkbox"
                  checked={synthesize}
                  onChange={(e) => setSynthesize(e.target.checked)}
                />
                Gerar uma síntese conjunta quando a análise precisar de várias
                partes
              </label>
              {contact ? (
                <div className="contact-context-card">
                  <label className="check-row">
                    <input
                      type="checkbox"
                      checked={includeContactContext}
                      onChange={(e) =>
                        setIncludeContactContext(e.target.checked)
                      }
                    />
                    <span>
                      Incluir contexto do contato na análise (
                      <strong>{contact.name}</strong> ·{" "}
                      {contactKinds[contact.kind] ?? contact.kind})
                    </span>
                  </label>
                  <p className="contact-context-preview">
                    {contact.notes
                      ? contact.notes
                      : "Sem notas cadastradas — serão enviados o nome e o tipo do contato."}
                  </p>
                  {snapshot.pseudonymized && includeContactContext && (
                    <div className="notice">
                      <Info size={16} />
                      <span>
                        Esta versão usa pseudônimos. Ao incluir o contexto do
                        contato, o nome e as notas cadastradas serão enviados ao
                        provedor de IA.
                      </span>
                    </div>
                  )}
                </div>
              ) : (
                <div className="notice subtle">
                  <Users size={17} />
                  <span>
                    Nenhum contato vinculado a esta conversa. Vincule um contato
                    para enviar notas de contexto junto ao prompt.
                  </span>
                </div>
              )}
            </>
          ) : (
            <>
              <div className="processing-options">
                {processingOptions.map(([icon, value, title, description]) => (
                  <ProcessingOption
                    key={value}
                    icon={icon}
                    title={title}
                    description={description}
                    checked={actions.includes(value)}
                    onChange={(checked) => toggleAction(value, checked)}
                  />
                ))}
                <ProcessingOption
                  icon={RefreshCw}
                  title="Reprocessar mídias já concluídas"
                  description={
                    hasMedia
                      ? "Cria novas versões com cobrança adicional."
                      : "Selecione áudios ou imagens para reprocessar."
                  }
                  checked={force}
                  disabled={!hasMedia}
                  onChange={setForce}
                />
              </div>
              {hasMedia && (
                <div className="processing-models">
                  {actions.includes("audio") && (
                    <ModelSelect
                      models={models}
                      kind="audio"
                      value={chosen(audioId, "audio")}
                      onChange={setAudioId}
                    />
                  )}
                  {actions.includes("image") && (
                    <ModelSelect
                      models={models}
                      kind="image"
                      value={chosen(imageId, "image")}
                      onChange={setImageId}
                    />
                  )}
                </div>
              )}
              {actions.includes("image") && (
                <>
                  <Field label="Instruções para descrever as imagens">
                    <textarea
                      rows={3}
                      maxLength={10000}
                      value={imagePrompt}
                      onChange={(e) => setImagePrompt(e.target.value)}
                    />
                  </Field>
                  {prompts.data?.items.some((p) => p.kind === "image") && (
                    <Field label="Usar um prompt de imagem salvo">
                      <select
                        defaultValue=""
                        onChange={(e) => {
                          const body = prompts.data?.items
                            .flatMap((p) =>
                              p.kind === "image" ? p.versions : [],
                            )
                            .find((v) => v.id === e.target.value)?.body;
                          if (body) setImagePrompt(body);
                        }}
                      >
                        <option value="">Escolha um prompt</option>
                        {prompts.data.items
                          .filter((p) => p.kind === "image")
                          .map((p) => (
                            <option key={p.id} value={p.versions[0].id}>
                              {p.name} · v{p.versions[0].number}
                            </option>
                          ))}
                      </select>
                    </Field>
                  )}
                </>
              )}
              {actions.includes("pseudonymize") && (
                <div className="notice subtle">
                  <Info size={18} />
                  <span>
                    Pseudônimos não removem todos os dados pessoais. Áudios e
                    imagens ainda podem identificar pessoas; as mídias
                    selecionadas serão enviadas ao provedor antes da
                    substituição dos nomes no texto.
                  </span>
                </div>
              )}
            </>
          )}
          {!models.some((m) => m.available) && (
            <div className="notice">
              <Info size={18} />
              <span>
                Nenhum provedor de IA está configurado. O administrador pode
                adicionar os modelos e as credenciais do servidor. A aplicação
                de pseudônimos funciona sem provedor.
              </span>
            </div>
          )}
          <ErrorBox error={error} />
          <div className="modal-actions">
            <span className="fine-print">
              Você revisa o custo antes de iniciar.
            </span>
            <button
              className="button primary"
              disabled={
                pending ||
                (kind === "analysis" &&
                  (!chosen(profileId, "analysis") || !promptIds.length))
              }
              onClick={() => void estimate()}
            >
              {pending ? (
                <LoaderCircle className="spin" size={17} />
              ) : (
                <ArrowRight size={17} />
              )}
              Revisar consumo
            </button>
          </div>
        </>
      )}
    </Modal>
  );
}

const modelFields = {
  audio: { task: "transcrição", icon: Mic },
  image: { task: "imagem", icon: Image },
  analysis: { task: "análise", icon: Sparkles },
};

function ModelSelect({
  models,
  kind,
  value,
  onChange,
}: {
  models: Profile[];
  kind: keyof typeof modelFields;
  value: string;
  onChange: (v: string) => void;
}) {
  const id = useId();
  const { task, icon } = modelFields[kind];
  const label = "Modelo de " + task;
  const items = models
    .filter((m) => m.kind === kind)
    .map((m) => ({
      id: m.id,
      label: m.name,
      tag: m.service !== "fixture" ? m.service : undefined,
      detail: !m.available
        ? m.reason || "Modelo indisponível"
        : m.service !== "fixture" && m.model !== m.name
          ? m.model
          : undefined,
      disabled: !m.available,
    }));
  return (
    <div className="field">
      <label htmlFor={id}>{label}</label>
      <ComboBox
        id={id}
        label={label}
        listLabel={"Modelos de " + task}
        icon={icon}
        items={items}
        value={value}
        onChange={onChange}
        placeholder={
          items.length
            ? "Selecione um modelo disponível"
            : "Nenhum modelo cadastrado"
        }
        disabled={!items.length}
      />
    </div>
  );
}
