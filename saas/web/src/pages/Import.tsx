import { useState } from "react";
import { useNavigate } from "react-router-dom";
import { useQueryClient } from "@tanstack/react-query";
import {
  ArrowRight,
  Check,
  FileArchive,
  FolderUp,
  Info,
  LoaderCircle,
  UploadCloud,
  X,
} from "lucide-react";
import {
  api,
  Badge,
  ErrorBox,
  errorText,
  Field,
  Modal,
  upload,
  useApi,
  useCapabilities,
  useSession,
} from "../lib";
import type { Conversation, Page, Uploaded } from "../types";
import { ContactSelect } from "../ui/ContactSelect";

type FileRow = {
  file: File;
  progress: number;
  uploaded?: Uploaded;
  completed?: boolean;
  conversationId?: string;
  queued?: boolean;
  selected?: string;
  error?: string;
};
export function ImportModal({
  onClose,
  conversation,
}: {
  onClose: () => void;
  conversation?: Conversation;
}) {
  const { workspace, me } = useSession();
  const caps = useCapabilities();
  const query = useQueryClient();
  const navigate = useNavigate();
  const conversations = useApi<Page<Conversation>>("/conversations?limit=100");
  const [files, setFiles] = useState<FileRow[]>([]);
  const [busy, setBusy] = useState(false);
  const [error, setError] = useState("");
  const [target, setTarget] = useState(conversation?.id ?? "new");
  const [purpose, setPurpose] = useState("personal");
  const [contactId, setContactId] = useState("");
  const [phase, setPhase] = useState<"files" | "review">("files");
  const [dateOrder, setDateOrder] = useState("dmy");
  const patch = (index: number, values: Partial<FileRow>) =>
    setFiles((old) =>
      old.map((r, i) => (i === index ? { ...r, ...values } : r)),
    );
  function selectFiles(list: FileList | null) {
    if (!list) return;
    const selected = Array.from(list);
    if (selected.some((f) => !f.name.toLowerCase().endsWith(".zip"))) {
      setError("Selecione somente arquivos ZIP exportados do WhatsApp.");
      return;
    }
    if (selected.length > 10) {
      setError("Envie até 10 arquivos por vez.");
      return;
    }
    if (
      selected.some(
        (f) => f.size > (caps.data?.upload_limit_bytes ?? 209715200),
      )
    ) {
      setError("Um dos arquivos excede o limite de upload.");
      return;
    }
    setError("");
    setFiles(selected.map((file) => ({ file, progress: 0 })));
  }
  async function sendFiles() {
    setBusy(true);
    setError("");
    let ok = true;
    for (let i = 0; i < files.length; i++) {
      if (files[i].completed) continue;
      try {
        const result =
          files[i].uploaded ??
          (await upload(files[i].file, workspace.id, (progress) =>
            patch(i, { progress }),
          ));
        patch(i, {
          uploaded: result,
          selected:
            result.candidates.length === 1 ? result.candidates[0].path : "",
          error: undefined,
        });
        await api(`/uploads/${result.id}/complete`, {
          method: "POST",
          workspace: workspace.id,
          data: {},
        });
        patch(i, { completed: true });
      } catch (e) {
        patch(i, { error: errorText(e) });
        ok = false;
      }
    }
    setBusy(false);
    if (ok) setPhase("review");
  }
  async function beginImport() {
    setBusy(true);
    setError("");
    try {
      for (const [index, row] of files.entries()) {
        if (row.queued) continue;
        if (!row.uploaded || !row.selected)
          throw new Error("Escolha a conversa TXT de cada arquivo.");
        let conversationId = row.conversationId ?? target;
        if (conversationId === "new") {
          const created = await api<Conversation>("/conversations", {
            workspace: workspace.id,
            method: "POST",
            idempotencyKey: `conversation-${row.uploaded.id}`,
            data: {
              title:
                row.file.name
                  .replace(/\.zip$/i, "")
                  .replace(/^WhatsApp (Chat|Conversa)( com)?[ -]*/i, "") ||
                "Nova conversa",
              purpose,
              contact_id: contactId || null,
            },
          });
          conversationId = created.id;
          patch(index, { conversationId });
        }
        await api("/imports", {
          workspace: workspace.id,
          method: "POST",
          idempotencyKey: `import-${row.uploaded.id}`,
          data: {
            upload_id: row.uploaded.id,
            conversation_id: conversationId,
            text_file: row.selected,
            timezone: workspace.timezone,
            date_order: dateOrder,
          },
        });
        patch(index, { queued: true });
      }
      await query.invalidateQueries({ queryKey: [workspace.id] });
      onClose();
      navigate("/jobs");
    } catch (e) {
      setError(errorText(e));
    } finally {
      setBusy(false);
    }
  }
  return (
    <Modal
      title="Importar conversas"
      onClose={() => {
        if (!busy) onClose();
      }}
      wide
    >
      <p className="modal-description">
        Traga seu histórico do WhatsApp. Cada arquivo fica preservado como uma
        importação separada.
      </p>
      <div className="step-indicator">
        <span className="active">
          1 <b>Escolher arquivos</b>
        </span>
        <i />
        <span className={phase === "review" ? "active" : ""}>
          2 <b>Revisar e importar</b>
        </span>
      </div>
      {!me.user.email_verified && (
        <div className="notice">
          <Info size={18} />
          <span>
            Confirme o e-mail da sua conta antes de enviar arquivos. O link foi
            enviado ao cadastrar.
          </span>
        </div>
      )}
      {phase === "files" && (
        <>
          <label
            className="dropzone"
            onDragOver={(e) => e.preventDefault()}
            onDrop={(e) => {
              e.preventDefault();
              if (!busy) selectFiles(e.dataTransfer.files);
            }}
          >
            <span className="upload-icon">
              <UploadCloud size={29} />
            </span>
            <strong>Arraste seus arquivos ZIP para cá</strong>
            <span>
              ou <b>escolha no seu dispositivo</b>
            </span>
            <small>
              WhatsApp Android · Até 10 arquivos ·{" "}
              {Math.round(
                (caps.data?.upload_limit_bytes ?? 209715200) / 1048576,
              )}{" "}
              MB por arquivo
            </small>
            <input
              type="file"
              accept=".zip,application/zip"
              multiple
              disabled={busy || !me.user.email_verified}
              onChange={(e) => selectFiles(e.target.files)}
              aria-label="Escolher arquivos ZIP"
            />
          </label>
          <details className="help-details">
            <summary>Como exportar uma conversa do WhatsApp?</summary>
            <p>
              Na conversa, abra o menu, escolha Mais → Exportar conversa e
              inclua as mídias se quiser processar áudios e imagens. Envie o ZIP
              com o TXT e seus anexos. Por enquanto, o formato reconhecido é o
              do Android.
            </p>
          </details>
        </>
      )}
      <div className="upload-files">
        {files.map((row, i) => (
          <div key={`${row.file.name}-${i}`} className="upload-file">
            <FileArchive size={23} />
            <div className="upload-file-content">
              <strong>{row.file.name}</strong>
              <small>
                {(row.file.size / 1048576).toFixed(1)} MB{" "}
                {row.uploaded?.duplicate &&
                  "· Este ZIP já foi enviado neste workspace"}
              </small>
              {busy && (
                <progress
                  max={100}
                  value={row.progress}
                  aria-label={`Progresso de ${row.file.name}`}
                />
              )}
              <ErrorBox error={row.error} />
              {phase === "review" && row.uploaded && (
                <Field label="Arquivo da conversa">
                  <select
                    value={row.selected}
                    onChange={(e) => patch(i, { selected: e.target.value })}
                  >
                    <option value="" disabled>
                      Escolha um TXT…
                    </option>
                    {row.uploaded.candidates.map((c) => (
                      <option key={c.path} value={c.path}>
                        {c.path}
                      </option>
                    ))}
                  </select>
                </Field>
              )}
            </div>
            {row.uploaded ? (
              <Check size={18} className="success-text" />
            ) : (
              !busy && (
                <button
                  className="icon-button"
                  onClick={() =>
                    setFiles((old) => old.filter((_, j) => i !== j))
                  }
                  aria-label={`Remover ${row.file.name}`}
                >
                  <X size={17} />
                </button>
              )
            )}
          </div>
        ))}
      </div>
      {phase === "review" && (
        <>
          <div className="form-grid">
            <Field label="Organizar em">
              <select
                value={target}
                onChange={(e) => setTarget(e.target.value)}
              >
                <option value="new">Criar uma conversa por arquivo</option>
                {conversations.data?.items.map((c) => (
                  <option key={c.id} value={c.id}>
                    {c.title}
                  </option>
                ))}
              </select>
            </Field>
            {target === "new" ? (
              <Field label="Contexto">
                <select
                  value={purpose}
                  onChange={(e) => setPurpose(e.target.value)}
                >
                  <option value="personal">Pessoal</option>
                  <option value="business">Trabalho</option>
                </select>
              </Field>
            ) : (
              <div className="notice subtle">
                <Info size={17} />
                <span>
                  Novos arquivos criam versões separadas; mensagens não são
                  mescladas automaticamente.
                </span>
              </div>
            )}
          </div>
          {target === "new" && (
            <ContactSelect
              label="Contato relacionado (opcional)"
              value={contactId}
              onChange={setContactId}
              disabled={busy}
              hint="Agrupa esta conversa e permite usar as notas do contato nas análises."
            />
          )}
          <Field label="Formato das datas">
            <select
              value={dateOrder}
              onChange={(e) => setDateOrder(e.target.value)}
            >
              <option value="dmy">Dia / mês / ano (Brasil)</option>
              <option value="mdy">Mês / dia / ano</option>
            </select>
          </Field>
          <div className="notice subtle">
            <FolderUp size={18} />
            <span>
              Fuso: {workspace.timezone}. A importação organiza os dados e não
              envia mensagens para provedores de IA.
            </span>
          </div>
        </>
      )}
      <ErrorBox error={error} />
      <div className="modal-actions">
        {phase === "review" && (
          <button
            className="button"
            disabled={busy}
            onClick={() => setPhase("files")}
          >
            Voltar
          </button>
        )}
        <span className="muted">
          {files.length > 0 && (
            <Badge>
              {files.length} {files.length === 1 ? "arquivo" : "arquivos"}
            </Badge>
          )}
        </span>
        <button
          className="button primary"
          disabled={
            busy ||
            !files.length ||
            !me.user.email_verified ||
            (phase === "review" && files.some((r) => !r.selected))
          }
          onClick={() => void (phase === "files" ? sendFiles() : beginImport())}
        >
          {busy ? (
            <LoaderCircle className="spin" size={17} />
          ) : (
            <ArrowRight size={17} />
          )}{" "}
          {busy
            ? "Processando…"
            : phase === "files"
              ? "Enviar e revisar"
              : "Iniciar importação"}
        </button>
      </div>
    </Modal>
  );
}
