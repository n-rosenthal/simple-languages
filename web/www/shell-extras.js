const THEME_KEY = "sl-web-theme";

export function applySavedTheme() {
  try {
    const saved = window.localStorage?.getItem(THEME_KEY);
    if (saved === "light" || saved === "dark") {
      document.documentElement.setAttribute("data-theme", saved);
    }
  } catch (_) {}
}

export function bindThemeButton(button) {
  if (!button) return;
  applySavedTheme();
  const sync = () => {
    const mode = document.documentElement.getAttribute("data-theme") || "auto";
    button.textContent = `Tema: ${mode}`;
  };
  sync();
  button.addEventListener("click", () => {
    const cur = document.documentElement.getAttribute("data-theme");
    const next = cur === "dark" ? "light" : "dark";
    document.documentElement.setAttribute("data-theme", next);
    try {
      window.localStorage?.setItem(THEME_KEY, next);
    } catch (_) {}
    sync();
  });
}

export function bindDrawerToggle(button, sidebar) {
  if (!button || !sidebar) return;
  button.addEventListener("click", () => {
    const open = document.body.classList.toggle("drawer-open");
    button.setAttribute("aria-expanded", String(open));
  });
  document.addEventListener("click", (e) => {
    if (!document.body.classList.contains("drawer-open")) return;
    if (!sidebar.contains(e.target) && e.target !== button) {
      document.body.classList.remove("drawer-open");
      button.setAttribute("aria-expanded", "false");
    }
  });
}
