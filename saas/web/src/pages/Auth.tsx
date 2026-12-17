import { useState } from "react";
import {
  Link,
  useLocation,
  useNavigate,
  useSearchParams,
} from "react-router-dom";
import {
  ArrowRight,
  Check,
  LockKeyhole,
  MessageSquare,
  Moon,
  Sparkles,
  Sun,
} from "lucide-react";
import {
  api,
  ensureCsrf,
  ErrorBox,
  errorText,
  Field,
  formData,
  Submit,
} from "../lib";
import { Logo } from "../Logo";
import { useTheme } from "../theme/Theme";

export function AuthPage({ refresh }: { refresh: () => Promise<void> }) {
  const { resolvedMode, toggleMode } = useTheme();
  const location = useLocation();
  const navigate = useNavigate();
  const [params] = useSearchParams();
  const [pending, setPending] = useState(false);
  const [error, setError] = useState("");
  const [success, setSuccess] = useState("");
  const mode =
    location.pathname === "/register"
      ? "register"
      : location.pathname === "/forgot-password"
        ? "forgot"
        : location.pathname === "/reset-password"
          ? "reset"
          : location.pathname === "/verify-email"
            ? "verify"
            : "login";
  const titles = {
    register: "Crie seu workspace.",
    login: "Bom ter você por aqui.",
    forgot: "Vamos recuperar seu acesso.",
    reset: "Uma nova senha, um novo começo.",
    verify: "Confirme seu e-mail.",
  };
  async function submit(data: Record<string, FormDataEntryValue>) {
    setPending(true);
    setError("");
    try {
      await ensureCsrf();
      const paths = {
        login: "/auth/login",
        register: "/auth/register",
        forgot: "/auth/password-reset",
        reset: "/auth/reset-password",
        verify: "/auth/verify-email",
      };
      await api(paths[mode], {
        method: "POST",
        data: { ...data, token: params.get("token") },
      });
      if (mode === "forgot")
        setSuccess(
          "Se a conta existir, o link de recuperação chegará por e-mail.",
        );
      else if (mode === "verify") {
        setSuccess("E-mail confirmado. Você já pode importar suas conversas.");
        await refresh();
      } else if (mode === "reset") {
        setSuccess("Senha atualizada. Entre com sua nova senha.");
      } else {
        await refresh();
        navigate("/");
      }
    } catch (e) {
      setError(errorText(e));
    } finally {
      setPending(false);
    }
  }
  return (
    <div className="auth-layout">
      <section className="auth-story">
        <Link to="/" className="brand-link">
          <Logo light />
        </Link>
        <div className="auth-story-body">
          <span className="auth-tag">
            <Sparkles size={15} /> CLAREZA NAS CONVERSAS
          </span>
          <h1>
            Toda conversa
            <br />
            tem algo a<br />
            <em>revelar.</em>
          </h1>
          <p>
            Reúna suas mensagens, conecte os detalhes e enxergue suas relações
            por novos ângulos.
          </p>
          <div className="conversation-art" aria-hidden="true">
            <div className="art-bubble one">
              <span className="art-avatar">A</span>
              <div>
                <i />
                <i />
              </div>
              <span>09:41</span>
            </div>
            <div className="art-bubble two">
              <MessageSquare size={18} />
              <span>Um novo ponto de vista.</span>
              <Check size={14} />
            </div>
            <div className="art-insight">
              <Sparkles size={21} />
              <div>
                <strong>Contexto que vira compreensão</strong>
                <span>Pessoas, momentos e possibilidades.</span>
              </div>
            </div>
            <div className="art-orbit" />
          </div>
        </div>
        <div className="auth-story-footer">
          <LockKeyhole size={15} /> Você controla o acesso ao seu workspace.
        </div>
      </section>
      <section className="auth-form-side">
        <div className="auth-topbar">
          <div className="auth-mobile-logo">
            <Logo compact />
          </div>
          <button
            type="button"
            className="icon-button"
            onClick={toggleMode}
            aria-label={
              resolvedMode === "dark"
                ? "Ativar modo claro"
                : "Ativar modo escuro"
            }
            title={resolvedMode === "dark" ? "Modo claro" : "Modo escuro"}
          >
            {resolvedMode === "dark" ? <Sun size={18} /> : <Moon size={18} />}
          </button>
        </div>
        <div className="auth-card">
          <div className="eyebrow">BEM-VINDO AO CHATLENS</div>
          <h2>{titles[mode]}</h2>
          <p>
            {mode === "register"
              ? "Para conversas da vida, do trabalho e de tudo que acontece entre os dois."
              : mode === "login"
                ? "Entre para continuar de onde parou."
                : "Use o e-mail da sua conta para continuar."}
          </p>
          {success ? (
            <div className="auth-success">
              <Check size={28} />
              <p>{success}</p>
              <Link
                className="button primary"
                to={mode === "verify" ? "/" : "/login"}
                onClick={() => setSuccess("")}
              >
                Continuar <ArrowRight size={16} />
              </Link>
            </div>
          ) : (
            <form onSubmit={(e) => void submit(formData(e))}>
              {mode === "register" && (
                <Field label="Seu nome">
                  <input
                    name="name"
                    autoComplete="name"
                    required
                    maxLength={100}
                    placeholder="Como podemos chamar você?"
                  />
                </Field>
              )}
              {!["reset", "verify"].includes(mode) && (
                <Field label="E-mail">
                  <input
                    name="email"
                    type="email"
                    autoComplete="email"
                    required
                    placeholder="voce@exemplo.com"
                  />
                </Field>
              )}
              {["login", "register", "reset"].includes(mode) && (
                <Field
                  label="Senha"
                  hint={
                    mode !== "login"
                      ? "Pelo menos 10 caracteres. Prefira uma frase que só você conheça."
                      : undefined
                  }
                >
                  <input
                    name="password"
                    type="password"
                    autoComplete={
                      mode === "login" ? "current-password" : "new-password"
                    }
                    minLength={mode === "login" ? undefined : 10}
                    required
                    placeholder="Sua senha"
                  />
                </Field>
              )}
              {mode === "register" && (
                <Field label="Como você pretende usar?">
                  <select name="purpose" defaultValue="both">
                    <option value="both">Vida pessoal e trabalho</option>
                    <option value="personal">Conversas pessoais</option>
                    <option value="business">Conversas de negócios</option>
                  </select>
                </Field>
              )}
              <ErrorBox error={error} />
              <Submit pending={pending}>
                {
                  {
                    login: "Entrar no workspace",
                    register: "Criar minha conta",
                    forgot: "Enviar link de recuperação",
                    reset: "Salvar nova senha",
                    verify: "Confirmar meu e-mail",
                  }[mode]
                }
                <ArrowRight size={17} />
              </Submit>
              {mode === "login" && (
                <Link
                  to="/forgot-password"
                  className="forgot-link"
                  onClick={() => setError("")}
                >
                  Esqueci minha senha
                </Link>
              )}
            </form>
          )}
          {["login", "register"].includes(mode) && (
            <p className="auth-switch">
              {mode === "login"
                ? "Ainda não tem uma conta?"
                : "Já tem uma conta?"}{" "}
              <Link
                to={mode === "login" ? "/register" : "/login"}
                onClick={() => setError("")}
              >
                {mode === "login" ? "Comece por aqui" : "Entrar"}
              </Link>
            </p>
          )}
          {mode === "register" && (
            <p className="fine-print">
              Você controla o que importa e compartilha com os provedores de IA.
              Os resultados são interpretações revisáveis, acompanhadas de
              contexto.
            </p>
          )}
        </div>
        <span className="auth-footer">Menos ruído. Mais entendimento.</span>
      </section>
    </div>
  );
}
