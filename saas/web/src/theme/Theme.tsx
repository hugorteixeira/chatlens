import {
  createContext,
  useContext,
  useEffect,
  useLayoutEffect,
  useState,
  type ReactNode,
} from "react";

export const themes = [
  { id: "forest", name: "Floresta" },
  { id: "emerald", name: "Esmeralda" },
  { id: "ocean", name: "Oceano" },
  { id: "indigo", name: "Índigo" },
  { id: "violet", name: "Violeta" },
  { id: "rose", name: "Rosa" },
  { id: "amber", name: "Âmbar" },
  { id: "slate", name: "Grafite" },
] as const;

export const modes = [
  { id: "light", name: "Claro" },
  { id: "dark", name: "Escuro" },
  { id: "system", name: "Sistema" },
] as const;

export type Theme = (typeof themes)[number]["id"];
export type ThemeMode = (typeof modes)[number]["id"];
export type ResolvedMode = "light" | "dark";

const LAST_THEME_KEY = "chatlens.theme.last";
const LAST_MODE_KEY = "chatlens.mode.last";

const ThemeContext = createContext<{
  theme: Theme;
  choose: (theme: Theme) => void;
  mode: ThemeMode;
  resolvedMode: ResolvedMode;
  setMode: (mode: ThemeMode) => void;
  toggleMode: () => void;
} | null>(null);

function resolveTheme(value: string | null): Theme {
  return themes.find(({ id }) => id === value)?.id ?? "forest";
}

function resolveModePref(value: string | null): ThemeMode {
  return modes.find(({ id }) => id === value)?.id ?? "light";
}

function systemPrefersDark(): boolean {
  return (
    typeof window !== "undefined" &&
    typeof window.matchMedia === "function" &&
    window.matchMedia("(prefers-color-scheme: dark)").matches
  );
}

function readStorage(key: string): string | null {
  try {
    return localStorage.getItem(key);
  } catch {
    return null;
  }
}

function writeStorage(key: string, value: string) {
  try {
    localStorage.setItem(key, value);
  } catch {
    // Private browsing can block storage. The current session still works.
  }
}

/** Apply last known theme/mode synchronously before React mounts to prevent flash. */
export function primeTheme() {
  const root = document.documentElement;
  const accent = resolveTheme(readStorage(LAST_THEME_KEY));
  const modePref = resolveModePref(readStorage(LAST_MODE_KEY));
  const resolved: ResolvedMode =
    modePref === "system" ? (systemPrefersDark() ? "dark" : "light") : modePref;
  root.dataset.theme = accent;
  root.dataset.mode = resolved;
}

export function ThemeProvider({
  userId,
  children,
}: {
  userId?: string;
  children: ReactNode;
}) {
  const themeKey = userId ? `chatlens.theme.${userId}` : LAST_THEME_KEY;
  const modeKey = userId ? `chatlens.mode.${userId}` : LAST_MODE_KEY;

  const [theme, setTheme] = useState<Theme>(() =>
    resolveTheme(readStorage(themeKey)),
  );
  const [mode, setModeState] = useState<ThemeMode>(() =>
    resolveModePref(readStorage(modeKey)),
  );
  const [osDark, setOsDark] = useState<boolean>(systemPrefersDark);

  const resolvedMode: ResolvedMode =
    mode === "system" ? (osDark ? "dark" : "light") : mode;

  useEffect(() => {
    setTheme(resolveTheme(readStorage(themeKey)));
    setModeState(resolveModePref(readStorage(modeKey)));
  }, [themeKey, modeKey]);

  useEffect(() => {
    if (typeof window.matchMedia !== "function") return;
    const media = window.matchMedia("(prefers-color-scheme: dark)");
    const update = () => setOsDark(media.matches);
    media.addEventListener("change", update);
    return () => media.removeEventListener("change", update);
  }, []);

  useLayoutEffect(() => {
    const root = document.documentElement;
    const meta = document.querySelector<HTMLMetaElement>(
      'meta[name="theme-color"]',
    );
    root.dataset.theme = theme;
    root.dataset.mode = resolvedMode;
    if (meta) {
      meta.content = getComputedStyle(root)
        .getPropertyValue(resolvedMode === "dark" ? "--surface" : "--accent")
        .trim();
    }
  }, [theme, resolvedMode]);

  useEffect(() => {
    function sync(event: StorageEvent) {
      if (event.key === themeKey || event.key === null)
        setTheme(resolveTheme(event.newValue));
      if (event.key === modeKey || event.key === null)
        setModeState(resolveModePref(event.newValue));
    }
    window.addEventListener("storage", sync);
    return () => window.removeEventListener("storage", sync);
  }, [themeKey, modeKey]);

  function choose(value: Theme) {
    setTheme(value);
    writeStorage(themeKey, value);
    writeStorage(LAST_THEME_KEY, value);
  }

  function setMode(value: ThemeMode) {
    setModeState(value);
    writeStorage(modeKey, value);
    writeStorage(LAST_MODE_KEY, value);
  }

  function toggleMode() {
    setMode(resolvedMode === "dark" ? "light" : "dark");
  }

  return (
    <ThemeContext.Provider
      value={{ theme, choose, mode, resolvedMode, setMode, toggleMode }}
    >
      {children}
    </ThemeContext.Provider>
  );
}

export function useTheme() {
  const context = useContext(ThemeContext);
  if (!context) throw new Error("ThemeProvider missing");
  return context;
}
