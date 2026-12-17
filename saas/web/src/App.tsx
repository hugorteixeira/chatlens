import { lazy, Suspense, useEffect, useState } from "react";
import {
  NavLink,
  Navigate,
  Route,
  Routes,
  useLocation,
  useNavigate,
} from "react-router-dom";
import { useQuery, useQueryClient } from "@tanstack/react-query";
import {
  Activity,
  ArrowUpRight,
  ChevronsUpDown,
  CreditCard,
  FileSearch,
  LogOut,
  Menu,
  MessageSquare,
  Moon,
  PanelLeftClose,
  PanelLeftOpen,
  Search,
  Settings,
  ShieldCheck,
  Sparkles,
  Sun,
  Users,
  X,
} from "lucide-react";
import {
  api,
  ApiError,
  Avatar,
  ensureCsrf,
  ErrorBox,
  Loading,
  SessionContext,
  useAction,
  useCapabilities,
  useSession,
} from "./lib";
import type { Me } from "./types";
import { Logo } from "./Logo";
import { ThemeProvider, useTheme } from "./theme/Theme";

const AuthPage = lazy(() =>
  import("./pages/Auth").then((m) => ({ default: m.AuthPage })),
);
const Dashboard = lazy(() =>
  import("./pages/Dashboard").then((m) => ({ default: m.Dashboard })),
);
const ConversationPage = lazy(() =>
  import("./pages/Conversations").then((m) => ({
    default: m.ConversationPage,
  })),
);
const ConversationsPage = lazy(() =>
  import("./pages/Conversations").then((m) => ({
    default: m.ConversationsPage,
  })),
);
const AnalysesPage = lazy(() =>
  import("./pages/Insights").then((m) => ({ default: m.AnalysesPage })),
);
const AnalysisPage = lazy(() =>
  import("./pages/Insights").then((m) => ({ default: m.AnalysisPage })),
);
const PromptsPage = lazy(() =>
  import("./pages/Insights").then((m) => ({ default: m.PromptsPage })),
);
const ActivityPage = lazy(() =>
  import("./pages/Workspace").then((m) => ({ default: m.ActivityPage })),
);
const BillingPage = lazy(() =>
  import("./pages/Workspace").then((m) => ({ default: m.BillingPage })),
);
const ContactsPage = lazy(() =>
  import("./pages/Workspace").then((m) => ({ default: m.ContactsPage })),
);
const SettingsPage = lazy(() =>
  import("./pages/Workspace").then((m) => ({ default: m.SettingsPage })),
);
const AdminPage = lazy(() =>
  import("./pages/Admin").then((m) => ({ default: m.AdminPage })),
);

const SIDEBAR_KEY = "chatlens.sidebar.expanded";

function readSidebarPref(): boolean {
  try {
    return localStorage.getItem(SIDEBAR_KEY) === "1";
  } catch {
    return false;
  }
}

export function App() {
  return (
    <Suspense
      fallback={
        <div className="boot">
          <Logo />
          <Loading />
        </div>
      }
    >
      <AppContent />
    </Suspense>
  );
}

function AppContent() {
  const query = useQueryClient();
  const [selected, setSelected] = useState(
    () => sessionStorage.getItem("chatlens.workspace") ?? "",
  );
  const location = useLocation();
  useEffect(() => {
    void ensureCsrf();
  }, []);
  const me = useQuery({
    queryKey: ["me"],
    queryFn: async ({ signal }) => {
      try {
        return await api<Me>("/me", { signal });
      } catch (e) {
        if (e instanceof ApiError && [401, 403].includes(e.status)) return null;
        throw e;
      }
    },
    retry: false,
  });

  const userId = me.data?.user.id;

  const content = (() => {
    if (
      ["/verify-email", "/reset-password", "/forgot-password"].includes(
        location.pathname,
      )
    )
      return (
        <AuthPage
          refresh={() => query.invalidateQueries({ queryKey: ["me"] })}
        />
      );
    if (me.isPending)
      return (
        <div className="boot">
          <Logo />
          <Loading label="Preparando o workspace…" />
        </div>
      );
    if (me.isError)
      return (
        <div className="boot">
          <Logo />
          <ErrorBox error={me.error} />
          <button className="button" onClick={() => void me.refetch()}>
            Tentar novamente
          </button>
        </div>
      );
    if (!me.data)
      return (
        <AuthPage
          refresh={() => query.invalidateQueries({ queryKey: ["me"] })}
        />
      );
    const workspace =
      me.data.workspaces.find((w) => w.id === selected) ??
      me.data.workspaces[0];
    if (!workspace)
      return (
        <div className="boot">
          <ErrorBox error="Nenhum workspace disponível para esta conta." />
        </div>
      );
    async function switchWorkspace(id: string) {
      sessionStorage.setItem("chatlens.workspace", id);
      await query.cancelQueries();
      query.removeQueries({ predicate: (q) => q.queryKey[0] !== "me" });
      setSelected(id);
    }
    return (
      <SessionContext.Provider
        value={{
          me: me.data,
          workspace,
          switchWorkspace: (id) => void switchWorkspace(id),
          refresh: () => query.invalidateQueries({ queryKey: ["me"] }),
        }}
      >
        <Shell key={workspace.id} />
      </SessionContext.Provider>
    );
  })();

  return <ThemeProvider userId={userId}>{content}</ThemeProvider>;
}

function Shell() {
  const { me, workspace, switchWorkspace } = useSession();
  const { resolvedMode, toggleMode } = useTheme();
  const caps = useCapabilities();
  const query = useQueryClient();
  const navigate = useNavigate();
  const location = useLocation();
  const [expanded, setExpanded] = useState<boolean>(readSidebarPref);
  const [mobile, setMobile] = useState(false);
  const [search, setSearch] = useState("");
  const action = useAction();

  useEffect(() => {
    setMobile(false);
  }, [location.pathname]);

  useEffect(() => {
    function onKeyDown(e: KeyboardEvent) {
      if (e.key === "Escape" && mobile) setMobile(false);
      if ((e.metaKey || e.ctrlKey) && e.key.toLowerCase() === "b") {
        e.preventDefault();
        toggleSidebar();
      }
    }
    window.addEventListener("keydown", onKeyDown);
    return () => window.removeEventListener("keydown", onKeyDown);
  }, [mobile]);

  function toggleSidebar() {
    setExpanded((prev) => {
      const next = !prev;
      try {
        localStorage.setItem(SIDEBAR_KEY, next ? "1" : "0");
      } catch {
        // Ignore private mode storage restriction.
      }
      return next;
    });
  }

  const nav = [
    [MessageSquare, "Conversas", "/conversations"],
    [Users, "Contatos", "/contacts"],
    [Sparkles, "Prompts", "/prompts"],
    [FileSearch, "Análises", "/analyses"],
    [Activity, "Atividades", "/jobs"],
  ] as const;

  const accountNav = [
    [CreditCard, "Consumo e plano", "/billing"],
    [Settings, "Configurações", "/settings"],
    ...(me.user.platform_admin
      ? ([[ShieldCheck, "Administração", "/admin"]] as const)
      : []),
  ] as const;

  const roleLabel =
    workspace.role === "owner"
      ? "Proprietário"
      : workspace.role === "member"
        ? "Membro"
        : "Leitor";

  async function signOut() {
    await api("/auth/logout", { method: "POST", data: {} });
    sessionStorage.removeItem("chatlens.workspace");
    await query.cancelQueries();
    query.clear();
    navigate("/login");
    window.location.assign("/login");
  }

  const collapsed = !expanded && !mobile;

  return (
    <div
      className={`app-shell ${expanded ? "sidebar-expanded" : "sidebar-collapsed"}`}
    >
      {mobile && (
        <button
          type="button"
          className="drawer-scrim"
          onClick={() => setMobile(false)}
          aria-label="Fechar navegação"
        />
      )}

      <aside
        className={`sidebar ${expanded ? "expanded" : "collapsed"} ${mobile ? "mobile-open" : ""}`}
        aria-label="Navegação lateral"
      >
        <div className="sidebar-head">
          <NavLink
            to="/"
            className="brand-link sidebar-brand"
            aria-label="Chatlens, página inicial"
            tabIndex={collapsed ? -1 : undefined}
            aria-hidden={collapsed || undefined}
            onClick={() => setMobile(false)}
          >
            <span className="brand-icon">
              <MessageSquare size={16} />
              <i />
            </span>
            <span className="sidebar-brand-text">
              chatlens<span className="brand-dot">.</span>
            </span>
          </NavLink>
          <button
            type="button"
            className="icon-button sidebar-collapse-btn"
            onClick={toggleSidebar}
            aria-label={
              expanded ? "Recolher barra lateral" : "Expandir barra lateral"
            }
            aria-expanded={expanded}
            data-tip={collapsed ? "Abrir barra lateral" : undefined}
            title={expanded ? "Recolher menu (Ctrl+B)" : "Abrir menu (Ctrl+B)"}
          >
            {expanded ? (
              <PanelLeftClose size={18} />
            ) : (
              <PanelLeftOpen size={18} />
            )}
          </button>
          <button
            type="button"
            className="icon-button mobile-close"
            onClick={() => setMobile(false)}
            aria-label="Fechar menu"
          >
            <X size={19} />
          </button>
        </div>

        <div
          className="workspace-picker"
          data-tip={collapsed ? `Workspace: ${workspace.name}` : undefined}
          title={collapsed ? `Workspace: ${workspace.name}` : undefined}
        >
          <span className="workspace-avatar" aria-hidden="true">
            {workspace.name.slice(0, 1)}
          </span>
          <label>
            <span className="sr-only">WORKSPACE</span>
            <select
              value={workspace.id}
              onChange={(e) => {
                switchWorkspace(e.target.value);
                setMobile(false);
                navigate("/");
              }}
              aria-label="Selecionar workspace"
            >
              {me.workspaces.map((w) => (
                <option value={w.id} key={w.id}>
                  {w.name}
                </option>
              ))}
            </select>
          </label>
          <ChevronsUpDown
            className="workspace-chevron"
            size={14}
            aria-hidden="true"
          />
        </div>

        <div className="sidebar-section">
          <span className="nav-caption">Explorar</span>
          <nav aria-label="Navegação principal">
            {nav.map(([Icon, label, to]) => (
              <NavLink
                key={to}
                to={to}
                data-tip={collapsed ? label : undefined}
                title={collapsed ? label : undefined}
                aria-label={collapsed ? label : undefined}
              >
                <Icon size={18} />
                <span className="nav-label">{label}</span>
              </NavLink>
            ))}
          </nav>
        </div>

        <div className="sidebar-divider" aria-hidden="true" />

        <div className="sidebar-section">
          <span className="nav-caption">Conta</span>
          <nav aria-label="Conta">
            {accountNav.map(([Icon, label, to]) => (
              <NavLink
                key={to}
                to={to}
                data-tip={collapsed ? label : undefined}
                title={collapsed ? label : undefined}
                aria-label={collapsed ? label : undefined}
              >
                <Icon size={18} />
                <span className="nav-label">{label}</span>
              </NavLink>
            ))}
          </nav>
        </div>

        <div className="sidebar-bottom">
          <button
            type="button"
            onClick={() => void signOut()}
            className="sidebar-action"
            aria-label="Sair da conta"
            data-tip={collapsed ? "Sair da conta" : undefined}
            title={collapsed ? "Sair da conta" : undefined}
          >
            <LogOut size={18} />
            <span className="nav-label">Sair da conta</span>
          </button>
          <div
            className="profile"
            data-tip={collapsed ? `${me.user.name} · ${roleLabel}` : undefined}
            title={collapsed ? `${me.user.name} · ${roleLabel}` : undefined}
          >
            <Avatar name={me.user.name} size="sm" />
            <div className="profile-info">
              <strong>{me.user.name}</strong>
              <span>{roleLabel}</span>
            </div>
          </div>
        </div>
      </aside>

      <div className="workspace-main">
        <header className="topbar">
          <div className="topbar-left">
            <button
              type="button"
              className="icon-button menu-toggle"
              onClick={() => setMobile(true)}
              aria-label="Abrir menu"
            >
              <Menu size={20} />
            </button>
            <NavLink
              to="/"
              className="brand-link mobile-brand"
              aria-label="Chatlens, página inicial"
            >
              <Logo compact />
            </NavLink>
            <form
              className="global-search"
              role="search"
              onSubmit={(e) => {
                e.preventDefault();
                navigate("/conversations?search=" + encodeURIComponent(search));
              }}
            >
              <Search size={15} />
              <input
                aria-label="Buscar conversas"
                placeholder="Buscar conversa ou contato…"
                value={search}
                onChange={(e) => setSearch(e.target.value)}
              />
              <kbd>↵</kbd>
            </form>
          </div>
          <div className="topbar-right">
            <span className="privacy-label">
              <ShieldCheck size={14} /> Workspace privado
            </span>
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
              {resolvedMode === "dark" ? <Sun size={17} /> : <Moon size={17} />}
            </button>
          </div>
        </header>

        {caps.data?.provider_mode === "fixture" && (
          <div className="environment-banner">
            <div className="banner-inner">
              <span className="tiny-dot" /> Ambiente de testes · As respostas de
              IA são sintéticas. Seus uploads passam pelo motor real.
            </div>
          </div>
        )}
        {!me.user.email_verified && (
          <div className="verification-banner">
            <div className="banner-inner">
              <span>
                Confirme seu e-mail para importar e analisar conversas.
              </span>
              <button
                onClick={() =>
                  void action.run(
                    "/auth/resend-verification",
                    {},
                    "POST",
                    "Enviamos um novo link de verificação.",
                  )
                }
                disabled={action.pending}
              >
                Reenviar link <ArrowUpRight size={14} />
              </button>
              <ErrorBox error={action.error} />
            </div>
          </div>
        )}
        <main id="main-content">
          <Routes>
            <Route path="/" element={<Dashboard />} />
            <Route path="/conversations" element={<ConversationsPage />} />
            <Route path="/conversations/:id" element={<ConversationPage />} />
            <Route path="/contacts" element={<ContactsPage />} />
            <Route path="/prompts" element={<PromptsPage />} />
            <Route path="/analyses" element={<AnalysesPage />} />
            <Route path="/analyses/:id" element={<AnalysisPage />} />
            <Route path="/jobs" element={<ActivityPage />} />
            <Route path="/billing" element={<BillingPage />} />
            <Route path="/settings" element={<SettingsPage />} />
            <Route path="/admin" element={<AdminPage />} />
            <Route path="*" element={<Navigate to="/" replace />} />
          </Routes>
        </main>
        <footer className="app-footer">
          <div className="footer-inner">
            <span>Chatlens · Feito para entender melhor.</span>
            <span>Insights com contexto e referências.</span>
          </div>
        </footer>
      </div>
    </div>
  );
}
