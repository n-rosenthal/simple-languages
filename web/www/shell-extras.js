// Auxiliares da interface web: tema claro/escuro, alternância nomes <-> De Bruijn
// e integração do painel de desafios verificáveis (`challenges.js`).

import { DEFAULT_CHALLENGES, renderChallenges } from "./challenges.js";

const THEME_KEY = "rv-theme";

export function applySavedTheme() {
  const saved = window.localStorage?.getItem(THEME_KEY);
  if (saved === "light" || saved === "dark") {
    document.documentElement.setAttribute("data-theme", saved);
  }
}

export function toggleTheme() {
  const cur = document.documentElement.getAttribute("data-theme");
  const next = cur === "dark" ? "light" : "dark";
  document.documentElement.setAttribute("data-theme", next);
  try {
    window.localStorage?.setItem(THEME_KEY, next);
  } catch (_) {}
  return next;
}

export function createThemeButton() {
  applySavedTheme();
  const btn = document.createElement("button");
  btn.type = "button";
  btn.className = "rv-theme-toggle";
  const syncLabel = () => {
    const mode = document.documentElement.getAttribute("data-theme") || "auto";
    btn.textContent = `Tema: ${mode}`;
  };
  syncLabel();
  btn.addEventListener("click", () => {
    toggleTheme();
    syncLabel();
  });
  return btn;
}

/**
 * Conecta `onSwitchNotation` e o painel de desafios a um callback que reexecuta
 * `(language, source)` no playground/wasm e atualiza o relatório.
 */
export function bindReportExtras({
  getCurrentLanguage,
  getCurrentSource,
  setLanguageAndSource,
  challengesContainer,
  latestReport = null,
}) {
  if (challengesContainer) {
    renderChallenges(challengesContainer, latestReport, {
      onSelectSample(lang, sample) {
        setLanguageAndSource?.(lang, sample);
      },
    });
  }

  return {
    onSwitchNotation(targetLang) {
      const src = typeof getCurrentSource === "function" ? getCurrentSource() : "";
      if (src && typeof setLanguageAndSource === "function") {
        setLanguageAndSource(targetLang, src);
      }
    },
    onSelectChallengeSample(lang, sample) {
      setLanguageAndSource?.(lang, sample);
    },
    updateChallenges(report) {
      if (!challengesContainer) return;
      renderChallenges(challengesContainer, report, {
        onSelectSample(lang, sample) {
          setLanguageAndSource?.(lang, sample);
        },
      });
    },
    challenges: DEFAULT_CHALLENGES,
    currentLanguage: getCurrentLanguage?.(),
  };
}
