import init, { Playground, languages, modes, report } from "./pkg/simple_languages_web.js";
import { renderReport } from "./report-view.js";
import { renderChallenges } from "./challenges.js";
import { bindDrawerToggle, bindThemeButton } from "./shell-extras.js";

const $ = (id) => document.getElementById(id);

const dom = {
  language: $("language"),
  mode: $("mode"),
  fuel: $("fuel"),
  themeToggle: $("theme-toggle"),
  menuToggle: $("menu-toggle"),
  sidebar: $("sidebar"),
  share: $("share"),
  clear: $("clear"),
  description: $("description"),
  log: $("log"),
  tabRepl: $("tab-repl"),
  tabBuffer: $("tab-buffer"),
  insertLambda: $("insert-lambda"),
  form: $("form"),
  prompt: $("prompt"),
  line: $("line"),
  submitBtn: $("submit-btn"),
  inputHint: $("input-hint"),
  inspectorTerm: $("inspector-term"),
  inspectorBody: $("inspector-body"),
  examples: $("examples"),
  definitionsPanel: $("definitions-panel"),
  definitions: $("definitions"),
  challengesPanel: $("challenges-panel"),
  sideTabs: [...document.querySelectorAll(".side-tabs button")],
  sideContext: $("side-context"),
  sideReference: $("side-reference"),
  reference: $("reference"),
};

let playground = null;
let bufferMode = false;
let savedBuffer = "";
let lastSource = "";

function fillSelect(select, values) {
  if (!select) return;
  select.replaceChildren();
  for (const v of values) {
    const opt = document.createElement("option");
    opt.value = v;
    opt.textContent = v;
    select.append(opt);
  }
}

function appendLog(role, text) {
  if (!dom.log) return;
  const entry = document.createElement("div");
  entry.className = `log-entry log-${role}`;
  entry.textContent = text;
  dom.log.append(entry);
  dom.log.scrollTop = dom.log.scrollHeight;
}

function inspectSource(source) {
  if (!playground || !source.trim()) return;
  lastSource = source;
  if (dom.inspectorTerm) {
    dom.inspectorTerm.textContent = source;
  }
  if (!dom.inspectorBody) return;

  try {
    const rawJson = report(playground.language(), source);
    const parsed = JSON.parse(rawJson);
    renderReport(dom.inspectorBody, parsed, {
      onSwitchNotation(targetLang) {
        if (dom.language && [...dom.language.options].some((o) => o.value === targetLang)) {
          dom.language.value = targetLang;
          openLanguage(targetLang);
          inspectSource(source);
        }
      },
      onIncreaseFuel(delta) {
        const cur = Number(dom.fuel?.value || playground.fuel() || 1000);
        const next = cur + delta;
        if (dom.fuel) dom.fuel.value = String(next);
        playground.setFuel(next);
        inspectSource(source);
      },
    });
  } catch (err) {
    dom.inspectorBody.textContent = String(err);
  }
}

function renderSideLists() {
  if (!playground) return;

  if (dom.examples) {
    dom.examples.replaceChildren();
    const list = playground.examples() || [];
    for (const ex of list) {
      const item = document.createElement("div");
      item.className = "example-item";

      const title = document.createElement("div");
      title.className = "example-title";
      title.textContent = ex.title;

      const code = document.createElement("code");
      code.className = "example-code";
      code.textContent = ex.source;

      const runBtn = document.createElement("button");
      runBtn.type = "button";
      runBtn.textContent = "▶";
      runBtn.title = "Executar exemplo";
      runBtn.addEventListener("click", () => {
        if (dom.line) dom.line.value = ex.source;
        executeInput(ex.source);
      });

      item.append(title, code, runBtn);
      dom.examples.append(item);
    }
  }

  if (dom.definitionsPanel && dom.definitions) {
    const defs = playground.supportsDefinitions() ? (playground.definitions() || []) : [];
    dom.definitionsPanel.hidden = defs.length === 0;
    dom.definitions.replaceChildren();
    for (const d of defs) {
      const row = document.createElement("div");
      row.className = "def-item";
      row.textContent = `${d.name} = ${d.term}`;
      dom.definitions.append(row);
    }
  }

  if (dom.reference) {
    dom.reference.replaceChildren();
    const blocks = [...(playground.syntax() || []), ...(playground.rules() || [])];
    for (const b of blocks) {
      const card = document.createElement("div");
      card.className = "ref-card";
      card.textContent = b.text || b.web || b.tex || "";
      dom.reference.append(card);
    }
  }
}

function executeInput(rawText) {
  if (!playground) return;
  const text = rawText.trim();
  if (!text) return;

  appendLog("in", `> ${text}`);
  const reply = playground.submit(text);
  if (reply?.text) {
    appendLog("out", reply.text);
  }
  renderSideLists();
  if (!text.startsWith(":")) {
    inspectSource(text);
  }
}

function openLanguage(langName) {
  if (!langName) return;
  playground = new Playground(langName);
  const fuelVal = Number(dom.fuel?.value || playground.fuel() || 10000);
  playground.setFuel(fuelVal);

  if (dom.description) {
    dom.description.textContent = `${langName}: ${playground.description()}`;
  }
  fillSelect(dom.mode, playground.availableModes());
  if (dom.mode) dom.mode.value = playground.mode();

  renderSideLists();
  renderChallenges(dom.challengesPanel, null, {
    onSelectSample(targetLang, sample) {
      if (dom.language && [...dom.language.options].some((o) => o.value === targetLang)) {
        dom.language.value = targetLang;
        openLanguage(targetLang);
      }
      if (dom.line) dom.line.value = sample;
      executeInput(sample);
    },
  });
}

function setComposerMode(useBuffer) {
  if (bufferMode === useBuffer) return;
  if (dom.line) {
    if (useBuffer) {
      savedBuffer = dom.line.value;
      dom.line.value = savedBuffer;
    } else {
      savedBuffer = dom.line.value;
      dom.line.value = "";
    }
  }
  bufferMode = useBuffer;
  dom.tabRepl?.setAttribute("aria-selected", String(!useBuffer));
  dom.tabBuffer?.setAttribute("aria-selected", String(useBuffer));
  if (dom.prompt) dom.prompt.textContent = useBuffer ? "buf>" : ">";
  if (dom.inputHint) {
    dom.inputHint.textContent = useBuffer
      ? "Modo Buffer: rascunho preservado após execução."
      : "Modo Linha Rápida: Enter executa; Shift+Enter quebra linha.";
  }
}

function bindEvents() {
  bindThemeButton(dom.themeToggle);
  bindDrawerToggle(dom.menuToggle, dom.sidebar);

  dom.language?.addEventListener("change", () => openLanguage(dom.language.value));
  dom.mode?.addEventListener("change", () => {
    if (!playground || !dom.mode) return;
    playground.setMode(dom.mode.value);
  });
  dom.fuel?.addEventListener("change", () => {
    if (!playground || !dom.fuel) return;
    const val = Math.max(1, Number(dom.fuel.value) || 1);
    dom.fuel.value = String(val);
    playground.setFuel(val);
    if (lastSource) inspectSource(lastSource);
  });

  dom.tabRepl?.addEventListener("click", () => setComposerMode(false));
  dom.tabBuffer?.addEventListener("click", () => setComposerMode(true));

  dom.insertLambda?.addEventListener("click", () => {
    if (!dom.line) return;
    const start = dom.line.selectionStart ?? dom.line.value.length;
    const end = dom.line.selectionEnd ?? dom.line.value.length;
    dom.line.setRangeText("λ", start, end, "end");
    dom.line.focus();
  });

  dom.line?.addEventListener("keydown", (e) => {
    if (!bufferMode && e.key === "Enter" && !e.shiftKey) {
      e.preventDefault();
      dom.form?.requestSubmit();
    }
  });

  dom.form?.addEventListener("submit", (e) => {
    e.preventDefault();
    if (!dom.line) return;
    const current = dom.line.value;
    executeInput(current);
    if (!bufferMode) {
      dom.line.value = "";
    }
  });

  dom.clear?.addEventListener("click", () => {
    if (dom.log) dom.log.replaceChildren();
    if (dom.inspectorTerm) dom.inspectorTerm.textContent = "";
    if (dom.inspectorBody) dom.inspectorBody.replaceChildren();
  });

  dom.share?.addEventListener("click", async () => {
    if (!playground) return;
    const url = new URL(window.location.href);
    url.searchParams.set("lang", playground.language());
    if (lastSource) url.searchParams.set("q", lastSource);
    try {
      await navigator.clipboard?.writeText(url.toString());
      appendLog("out", `Link copiado: ${url.toString()}`);
    } catch (_) {
      appendLog("out", url.toString());
    }
  });

  for (const btn of dom.sideTabs) {
    btn.addEventListener("click", () => {
      const tab = btn.dataset.tab;
      for (const b of dom.sideTabs) b.setAttribute("aria-selected", String(b === btn));
      if (dom.sideContext) dom.sideContext.hidden = tab !== "context";
      if (dom.sideReference) dom.sideReference.hidden = tab !== "reference";
    });
  }
}

async function boot() {
  await init();
  bindEvents();

  const langs = languages();
  fillSelect(dom.language, langs);

  const params = new URLSearchParams(window.location.search);
  const initialLang = langs.includes(params.get("lang") || "") ? params.get("lang") : langs[0];
  if (dom.language && initialLang) dom.language.value = initialLang;
  openLanguage(initialLang);

  const initialQuery = params.get("q");
  if (initialQuery && dom.line) {
    dom.line.value = initialQuery;
    executeInput(initialQuery);
  }
}

boot().catch((err) => {
  appendLog("out", `Falha ao inicializar WASM: ${err}`);
});
