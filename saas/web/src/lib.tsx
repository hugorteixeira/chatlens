import {
  cloneElement,
  createContext,
  isValidElement,
  useContext,
  useEffect,
  useId,
  useRef,
  useState,
} from "react";
import type { FormEvent, ReactElement, ReactNode } from "react";
import { useQuery, useQueryClient } from "@tanstack/react-query";
import { AlertCircle, Check, LoaderCircle, X } from "lucide-react";
import type { Capabilities, Me, Uploaded, Workspace } from "./types";

export const API = "/api/v1";
export class ApiError extends Error {
  constructor(
    message: string,
    public status: number,
    public details?: unknown,
  ) {
    super(message);
  }
}
function csrf() {
  return (
    document.cookie
      .split("; ")
      .find((v) => v.startsWith("csrftoken="))
      ?.split("=")
      .slice(1)
      .join("=") ?? ""
  );
}
export async function ensureCsrf() {
  await fetch(`${API}/auth/csrf`, { credentials: "same-origin" });
}
export async function api<T>(
  path: string,
  opts: {
    method?: string;
    data?: unknown;
    workspace?: string;
    signal?: AbortSignal;
    idempotent?: boolean;
    idempotencyKey?: string;
  } = {},
): Promise<T> {
  const headers: Record<string, string> = {
    "Content-Type": "application/json",
  };
  if (opts.workspace) headers["X-Workspace-ID"] = opts.workspace;
  if (opts.method && opts.method !== "GET") headers["X-CSRFToken"] = csrf();
  if (opts.idempotent || opts.idempotencyKey)
    headers["Idempotency-Key"] = opts.idempotencyKey ?? crypto.randomUUID();
  const response = await fetch(`${API}${path}`, {
    method: opts.method ?? "GET",
    credentials: "same-origin",
    headers,
    body: opts.data === undefined ? undefined : JSON.stringify(opts.data),
    signal: opts.signal,
  });
  if (response.status === 204) return {} as T;
  const body = await response.json().catch(() => null);
  if (!response.ok) {
    const details = body?.error?.details;
    let message =
      body?.error?.message ?? "Não foi possível concluir. Tente novamente.";
    if (details && message === "Verifique os campos informados.")
      message = Object.values(details).flat().join(" ");
    throw new ApiError(message, response.status, details);
  }
  return body as T;
}
export function upload(
  file: File,
  workspace: string,
  onProgress: (value: number) => void,
): Promise<Uploaded> {
  return new Promise((resolve, reject) => {
    const xhr = new XMLHttpRequest();
    xhr.open("POST", `${API}/uploads`);
    xhr.setRequestHeader("X-CSRFToken", csrf());
    xhr.setRequestHeader("X-Workspace-ID", workspace);
    xhr.upload.onprogress = (e) =>
      e.lengthComputable && onProgress(Math.round((e.loaded / e.total) * 100));
    xhr.onload = () => {
      let data;
      try {
        data = JSON.parse(xhr.responseText);
      } catch {
        reject(new Error("Não foi possível ler a resposta do servidor."));
        return;
      }
      if (xhr.status >= 200 && xhr.status < 300) resolve(data);
      else
        reject(
          new Error(
            data?.error?.message ??
              "Falha no upload. Verifique o arquivo e tente novamente.",
          ),
        );
    };
    xhr.onerror = () =>
      reject(
        new Error(
          "Conexão interrompida. O arquivo pode ser enviado novamente.",
        ),
      );
    const form = new FormData();
    form.append("file", file);
    xhr.send(form);
  });
}

type Session = {
  me: Me;
  workspace: Workspace;
  switchWorkspace: (id: string) => void;
  refresh: () => Promise<void>;
};
export const SessionContext = createContext<Session | null>(null);
export function useSession() {
  const value = useContext(SessionContext);
  if (!value) throw new Error("Session missing");
  return value;
}
export function useApi<T>(
  path: string,
  { enabled = true, interval = false as number | false } = {},
) {
  const { workspace } = useSession();
  return useQuery({
    queryKey: [workspace.id, path],
    queryFn: ({ signal }) => api<T>(path, { workspace: workspace.id, signal }),
    enabled,
    refetchInterval: interval,
  });
}
export function useCapabilities() {
  return useApi<Capabilities>("/capabilities");
}
export function useAction() {
  const { workspace } = useSession();
  const query = useQueryClient();
  const toast = useToast();
  const [pending, setPending] = useState(false);
  const [error, setError] = useState("");
  async function run<T>(
    path: string,
    data?: unknown,
    method = "POST",
    message?: string,
    idempotent = false,
  ): Promise<T | undefined> {
    setPending(true);
    setError("");
    try {
      const result = await api<T>(path, {
        data,
        method,
        workspace: workspace.id,
        idempotent,
      });
      await query.invalidateQueries({ queryKey: [workspace.id] });
      if (message) toast(message);
      return result;
    } catch (e) {
      setError(errorText(e));
      return undefined;
    } finally {
      setPending(false);
    }
  }
  return { run, pending, error, setError };
}
export function errorText(error: unknown) {
  return error instanceof Error
    ? error.message
    : "Não foi possível concluir a operação.";
}
export const ToastContext = createContext<(message: string) => void>(() => {});
export const useToast = () => useContext(ToastContext);
export function ToastProvider({ children }: { children: ReactNode }) {
  const [message, setMessage] = useState("");
  useEffect(() => {
    if (message) {
      const timer = setTimeout(() => setMessage(""), 4500);
      return () => clearTimeout(timer);
    }
  }, [message]);
  return (
    <ToastContext.Provider value={setMessage}>
      {children}
      <div className={`toast ${message ? "show" : ""}`} role="status">
        <Check size={18} />
        {message}
      </div>
    </ToastContext.Provider>
  );
}
export function Modal({
  title,
  children,
  onClose,
  wide = false,
}: {
  title: string;
  children: ReactNode;
  onClose: () => void;
  wide?: boolean;
}) {
  const ref = useRef<HTMLDialogElement>(null);
  useEffect(() => {
    ref.current?.showModal();
    const node = ref.current;
    return () => node?.close();
  }, []);
  return (
    <dialog
      ref={ref}
      className={wide ? "modal wide" : "modal"}
      onCancel={(event) => {
        event.preventDefault();
        onClose();
      }}
      onClick={(e) => {
        if (e.target === e.currentTarget) onClose();
      }}
      aria-label={title}
    >
      <div className="modal-inner">
        <div className="modal-head">
          <h2>{title}</h2>
          <button className="icon-button" onClick={onClose} aria-label="Fechar">
            <X size={20} />
          </button>
        </div>
        {children}
      </div>
    </dialog>
  );
}
export function ErrorBox({ error }: { error?: unknown }) {
  return error ? (
    <div className="notice error" role="alert">
      <AlertCircle size={18} />
      <span>{typeof error === "string" ? error : errorText(error)}</span>
    </div>
  ) : null;
}
export function Loading({ label = "Carregando…" }: { label?: string }) {
  return (
    <div className="loading" role="status">
      <LoaderCircle className="spin" size={22} />
      {label}
    </div>
  );
}
export function Empty({
  title,
  description,
  children,
}: {
  title: string;
  description: string;
  children?: ReactNode;
}) {
  return (
    <div className="empty">
      <div className="empty-mark">✦</div>
      <h3>{title}</h3>
      <p>{description}</p>
      {children}
    </div>
  );
}
export function PageHead({
  eyebrow,
  title,
  description,
  children,
}: {
  eyebrow?: string;
  title: string;
  description?: string;
  children?: ReactNode;
}) {
  return (
    <div className="page-head">
      <div>
        {eyebrow && <div className="eyebrow">{eyebrow}</div>}
        <h1>{title}</h1>
        {description && <p>{description}</p>}
      </div>
      <div className="page-actions">{children}</div>
    </div>
  );
}
export function Field({
  label,
  children,
  hint,
}: {
  label: string;
  children: ReactNode;
  hint?: string;
}) {
  const id = useId();
  return (
    <label className="field">
      <span id={id}>{label}</span>
      {isValidElement(children)
        ? cloneElement(children as ReactElement<Record<string, unknown>>, {
            "aria-labelledby": id,
            "aria-describedby": hint ? `${id}-hint` : undefined,
          })
        : children}
      {hint && <small id={`${id}-hint`}>{hint}</small>}
    </label>
  );
}
export function Submit({
  pending,
  children,
  disabled,
}: {
  pending: boolean;
  children: ReactNode;
  disabled?: boolean;
}) {
  return (
    <button
      className="button primary"
      type="submit"
      disabled={pending || disabled}
    >
      {pending && <LoaderCircle className="spin" size={16} />} {children}
    </button>
  );
}
export function formData(event: FormEvent<HTMLFormElement>) {
  event.preventDefault();
  return Object.fromEntries(new FormData(event.currentTarget));
}
export function date(value: string | null, full = false) {
  return value
    ? new Intl.DateTimeFormat("pt-BR", {
        dateStyle: "medium",
        ...(full ? { timeStyle: "short" as const } : {}),
      }).format(new Date(value))
    : "Sem data";
}
export function number(value: number) {
  return new Intl.NumberFormat("pt-BR").format(value);
}
export function money(value: number, currency = "BRL") {
  return new Intl.NumberFormat("pt-BR", { style: "currency", currency }).format(
    value / 100,
  );
}
export const stateLabels: Record<string, string> = {
  queued: "Na fila",
  running: "Em andamento",
  retry_wait: "Aguardando retomada",
  cancel_requested: "Cancelando",
  cancelled: "Cancelado",
  succeeded: "Concluído",
  partially_succeeded: "Concluído em parte",
  failed: "Falhou",
  needs_review: "Precisa de revisão",
};
export const kindLabels: Record<string, string> = {
  import: "Importação",
  processing: "Processamento de mídia",
  analysis: "Análise",
  runtime: "Preparação de release",
};
export const contactKinds: Record<string, string> = {
  person: "Pessoa",
  client: "Cliente",
  company: "Empresa",
  family: "Família",
  partner: "Parceiro(a)",
};
export const terminal = [
  "cancelled",
  "succeeded",
  "partially_succeeded",
  "failed",
  "needs_review",
];
export function Badge({
  state,
  children,
}: {
  state?: string;
  children?: ReactNode;
}) {
  return (
    <span className={`badge ${state ?? ""}`}>
      {children ?? stateLabels[state ?? ""] ?? state}
    </span>
  );
}
export function IconTile({
  tone = "accent",
  size = "md",
  children,
}: {
  tone?:
    "accent" | "warm" | "info" | "violet" | "success" | "danger" | "neutral";
  size?: "sm" | "md" | "lg";
  children: ReactNode;
}) {
  return (
    <span className={`icon-tile tone-${tone} ${size}`} aria-hidden="true">
      {children}
    </span>
  );
}
export function Avatar({
  name,
  size = "md",
  tone = 0,
}: {
  name: string;
  size?: "sm" | "md" | "lg";
  tone?: 0 | 1 | 2;
}) {
  return (
    <span
      className={`avatar ${size}${tone ? ` tone-${tone}` : ""}`}
      aria-hidden="true"
    >
      {name.slice(0, 1) || "·"}
    </span>
  );
}
