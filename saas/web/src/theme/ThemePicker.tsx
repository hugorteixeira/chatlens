import { Check, Monitor, Moon, Palette, Sun } from "lucide-react";
import { modes, themes, useTheme, type ThemeMode } from "./Theme";
import "./picker.css";

const modeIcons: Record<ThemeMode, typeof Sun> = {
  light: Sun,
  dark: Moon,
  system: Monitor,
};

export function ThemePicker() {
  const { theme, choose, mode, setMode } = useTheme();
  const activeName = themes.find(({ id }) => id === theme)?.name ?? "";
  return (
    <section
      className="panel settings-panel appearance"
      aria-labelledby="appearance-title"
    >
      <div className="appearance-top">
        <div className="settings-title">
          <Palette size={20} aria-hidden="true" />
          <div>
            <h2 id="appearance-title">Aparência</h2>
            <p>
              Escolha o modo de cor e a cor de destaque da sua conta neste
              navegador.
            </p>
          </div>
        </div>
        <fieldset className="appearance-mode-group">
          <legend className="sr-only">Modo de cor</legend>
          <div className="mode-options">
            {modes.map(({ id, name }) => {
              const Icon = modeIcons[id];
              return (
                <label key={id} className="mode-option">
                  <input
                    type="radio"
                    name="theme-mode"
                    value={id}
                    checked={mode === id}
                    onChange={() => setMode(id)}
                  />
                  <Icon size={15} aria-hidden="true" />
                  <span>{name}</span>
                </label>
              );
            })}
          </div>
        </fieldset>
      </div>

      <fieldset className="appearance-accent-group">
        <legend>
          Cor de destaque{" "}
          <span className="appearance-active">{activeName}</span>
        </legend>
        <div className="theme-options">
          {themes.map(({ id, name }) => (
            <label key={id} data-theme={id}>
              <input
                type="radio"
                name="theme"
                value={id}
                checked={theme === id}
                onChange={() => choose(id)}
              />
              <span className="swatch" aria-hidden="true">
                {theme === id && <Check size={12} strokeWidth={3} />}
              </span>
              <span className="theme-label">{name}</span>
            </label>
          ))}
        </div>
      </fieldset>
    </section>
  );
}
