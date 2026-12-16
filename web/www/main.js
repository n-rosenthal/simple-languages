import { applySavedTheme, createThemeButton, bindReportExtras } from "./shell-extras.js";
// Front-end do interpretador de linguagens do TAPL.
// Workspace em 3 colunas: Console (REPL/Buffer), Inspetor Focado e Contexto/Referência.

import init, { Playground, languages, modes, report } from "./pkg/simple_languages_web.js";
import { renderReport } from "./report-view.js";

function colorize(text, tokens) {
  if (!Array.isArray(tokens) || tokens.length === 0) {
    return document.createTextNode(String(text ?? ""));
  }
  const chars = [...String(text ?? "")];
  const frag = document.createDocumentFragment();
  let cursor = 0;
  for (const tok of tokens) {
    const start = Math.max(0, Number(tok?.start ?? 0));
    const end = Math.max(start, Math.min(chars.length, Number(tok?.end ?? start)));
    if (start > cursor) {
      frag.append(chars.slice(cursor, start).join(""));
    }
    const cls = tok?.kind ? `tok-${tok.kind}` : "tok";
    const span = document.createElement("span");
    span.className = cls;
    span.textContent = chars.slice(start, end).join("");
    frag.append(span);
    cursor = Math.max(cursor, end);
  }
  if (cursor < chars.length) {
    frag.append(chars.slice(cursor).join(""));
  }
  return frag;
}

const $ = (id) => document.getElementById(id);

const el = {
  language: $("language"),
  mode: $("mode"),
  fuel: $("fuel"),
  log: $("log"),
  form: $("form"),
  line: $("line"),
  prompt: $("prompt"),
  tabRepl: $("tab-repl"),
  tabBuffer: $("tab-buffer"),
  inputHint: $("input-hint"),
  submitBtn: $("submit-btn"),
  inspectorTerm: $("inspector-term"),
  inspectorBody: $("inspector-body"),
  description: $("description"),
  examples: $("examples"),
  definitionsPanel: $("definitions-panel"),
  definitions: $("definitions"),
  share: $("share"),
  clear: $("clear"),
  insertLambda: $("insert-lambda"),
  sideTabs: [...document.querySelectorAll(".side-tabs button")],
  sideContext: $("side-context"),
  sideReference: $("side-reference"),
  reference: $("reference"),
};

const katex = window.katex;

let playground = null;
let lastTerm = "";
let inputMode = "repl"; // "repl" | "buffer"
let activeSideTab = "context"; // "context" | "syntax" | "rules"
let activeEntryNode = null;
const MAX_LOG_ENTRIES = 80;

const TAB_FOR_MODE = { small: "small", type: "type", big: "big", machine: "machine" };

// --- análise estruturada -----------------------------------------------------

function analysisFor(line) {
  const isTerm =
    !line.startsWith(":") && !line.includes(";;") && !/^[\p{L}_][\w']*\s*=(?!=)/u.test(line);
  if (!isTerm) return null;
  try {
    const data = JSON.parse(report(playground.language(), line));
    return data.ok ? data : null;
  } catch {
    return null;
  }
}

// --- histórico de linhas (setas ↑ ↓) ----------------------------------------

const inputHistory = [];
let cursor = 0;
let draft = "";

function remember(line) {
  if (inputHistory[inputHistory.length - 1] !== line) inputHistory.push(line);
  cursor = inputHistory.length;
  draft = "";
}

// --- utilidades --------------------------------------------------------------

function fill(select, values) {
  select.replaceChildren(
    ...values.map((value) => {
      const option = document.createElement("option");
      option.value = option.textContent = value;
      return option;
    }),
  );
}

async function copyText(text) {
  try {
    await navigator.clipboard.writeText(text);
    return true;
  } catch {
    const area = document.createElement("textarea");
    area.value = text;
    area.style.position = "fixed";
    area.style.opacity = "0";
    document.body.append(area);
    area.select();
    const ok = document.execCommand("copy");
    area.remove();
    return ok;
  }
}

function readHash() {
  return Object.fromEntries(new URLSearchParams(location.hash.slice(1)));
}

function shareUrl() {
  const params = new URLSearchParams({
    lang: playground.language(),
    mode: playground.mode(),
    fuel: String(playground.fuel()),
  });
  const term = el.line.value.trim() || lastTerm;
  if (term) params.set("q", term);
  return `${location.href.split("#")[0]}#${params}`;
}

function node(tag, className, text) {
  const element = document.createElement(tag);
  if (className) element.className = className;
  if (text !== undefined) element.textContent = text;
  return element;
}

function renderTex(target, latex, { display = true } = {}) {
  if (!katex) {
    target.textContent = latex;
    return false;
  }
  try {
    katex.render(latex, target, {
      displayMode: display,
      throwOnError: true,
      strict: "ignore",
      trust: false,
      maxExpand: 5000,
    });
    return true;
  } catch (error) {
    target.textContent = latex;
    target.classList.add("tex-failed");
    target.title = String(error.message ?? error);
    return false;
  }
}

// --- renderização de blocos textuais / LaTeX ---------------------------------

function addOutput(parent, kind, text) {
  const pre = document.createElement("pre");
  pre.className = `out ${kind}`;
  pre.textContent = text.replace(/\n$/, "");

  const copy = document.createElement("button");
  copy.type = "button";
  copy.className = "copy";
  copy.textContent = "copiar";
  copy.addEventListener("click", async () => {
    copy.textContent = (await copyText(text)) ? "copiado" : "falhou";
    setTimeout(() => (copy.textContent = "copiar"), 1200);
  });

  pre.append(copy);
  parent.append(pre);
}

function mathBlock(text, web, tex) {
  const box = node("div", "block math");
  const bar = node("div", "bar");
  const rendered = node("div", "rendered");
  const alt = node("pre", "alt");
  alt.hidden = true;
  renderTex(rendered, web);

  const views = { texto: text.replace(/\n+$/, ""), LaTeX: tex };
  const toggles = Object.keys(views).map((name) => {
    const button = node("button", "", name);
    button.type = "button";
    button.setAttribute("aria-pressed", "false");
    button.addEventListener("click", () => {
      const open = button.getAttribute("aria-pressed") !== "true";
      toggles.forEach((other) => other.setAttribute("aria-pressed", "false"));
      button.setAttribute("aria-pressed", String(open));
      rendered.hidden = open;
      alt.hidden = !open;
      alt.textContent = open ? views[name] : "";
    });
    return button;
  });

  const copy = node("button", "", "copiar LaTeX");
  copy.type = "button";
  copy.title = "LaTeX para pdflatex (mathpartir)";
  copy.addEventListener("click", async () => {
    copy.textContent = (await copyText(tex)) ? "copiado" : "falhou";
    setTimeout(() => (copy.textContent = "copiar LaTeX"), 1200);
  });

  bar.append(...toggles, copy);
  box.append(bar, rendered, alt);
  return box;
}

function buildRawContainer(kind, text, blocks) {
  const container = node("div", "raw-blocks");
  if (blocks.length > 0) {
    for (const block of blocks) {
      if (block.kind === "heading") container.append(node("h3", "block-heading", block.text));
      else if (block.kind === "math") container.append(mathBlock(block.text, block.web, block.tex));
      else addOutput(container, block.kind === "error" ? "error" : "output", block.text);
    }
  } else if (text) {
    addOutput(container, kind, text);
  }
  return container;
}

// --- inspetor dedicado & console compacto ------------------------------------

function focusInInspector(entryData, entryNode = null) {
  if (activeEntryNode) activeEntryNode.classList.remove("selected");
  if (entryNode) {
    entryNode.classList.add("selected");
    activeEntryNode = entryNode;
  }

  if (entryData.analysis?.tokens) {
    el.inspectorTerm.replaceChildren(colorize(entryData.analysis.source, entryData.analysis.tokens));
  } else {
    el.inspectorTerm.textContent = entryData.input ?? "Sessão";
  }
  el.inspectorBody.replaceChildren();

  const rawContainer = buildRawContainer(entryData.kind, entryData.text, entryData.blocks);

  if (entryData.analysis) {
    const view = node("div", "report");
    renderReport(view, entryData.analysis, {
      tab: TAB_FOR_MODE[playground.mode()],
      rawElement: rawContainer,
      onRuleClick: (ruleName) => jumpToRule(ruleName),
      onSwitchNotation: (targetLang) => reportExtras?.onSwitchNotation?.(targetLang),
      onIncreaseFuel: (delta) => {
        const nextFuel = playground.setFuel(playground.fuel() + delta);
        el.fuel.value = nextFuel;
        if (entryData.input) execute(entryData.input);
      },
    });
    el.inspectorBody.append(view);
  } else {
    el.inspectorBody.append(rawContainer);
  }
}

function summarizeReply(kind, text, blocks, analysis = null) {
  if (kind === "error") return text.split("\n")[0];
  if (analysis) {
    if (analysis.type && analysis.type.ok === false) {
      return analysis.type.error.split("\n")[0];
    }
    const parts = [];
    if (analysis.type?.ok) parts.push(`: ${analysis.type.type.text}`);
    if (analysis.small) parts.push(`→ ${analysis.small.outcome}`);
    else if (analysis.big?.ok) parts.push(`⇓ ${analysis.big.value.text}`);
    if (parts.length > 0) return parts.join("  ");
  }
  if (text) return text.trim().split("\n")[0];
  const meaningful = [...blocks]
    .reverse()
    .find((b) => b && b.kind !== "heading" && b.text && !b.text.trim().startsWith("> "));
  return meaningful ? meaningful.text.trim().split("\n")[0] : "ok";
}

function addEntry(input, kind, text, blocks = [], analysis = null) {
  const entry = node("div", `entry ${kind}`);
  const entryData = { input, kind, text, blocks, analysis };

  if (input !== null) {
    const row = node("div", "in");
    // eco colorido quando há análise (o relatório traz os tokens do Rust)
    const echo = analysis?.tokens ? colorize(analysis.source, analysis.tokens) : document.createTextNode(input);
    row.append(node("span", "prompt", "❯"), echo);
    entry.append(row);
  }

  const summary = node("div", `summary ${kind}`, summarizeReply(kind, text, blocks, analysis));
  entry.append(summary);

  entry.addEventListener("click", () => focusInInspector(entryData, entry));

  el.log.append(entry);
  while (el.log.children.length > MAX_LOG_ENTRIES) {
    el.log.firstElementChild.remove();
  }
  el.log.scrollTop = el.log.scrollHeight;

  focusInInspector(entryData, entry);
  const challengeReport = entryData.analysis ?? {
    ok: kind !== "error",
    language: playground?.language?.(),
    source: line ?? "",
  };
  reportExtras?.updateChallenges?.(challengeReport);
  if (entryData.analysis) reportExtras?.updateChallenges?.(entryData.analysis);
}

function clearLog() {
  el.log.replaceChildren();
  activeEntryNode = null;
  el.inspectorTerm.textContent = "Nenhuma entrada selecionada";
  el.inspectorBody.replaceChildren(
    node("p", "empty-state", "Histórico limpo. Execute um termo para inspecionar."),
  );
}

// --- painel lateral (Contexto, Sintaxe e Regras com busca cruzada) -----------

function selectSideTab(tabName) {
  activeSideTab = tabName;
  el.sideTabs.forEach((btn) =>
    btn.setAttribute("aria-selected", String(btn.dataset.sideTab === tabName)),
  );

  const isContext = tabName === "context";
  el.sideContext.hidden = !isContext;
  el.sideReference.hidden = isContext;

  if (!isContext) {
    renderReference(tabName);
  }
}

function jumpToRule(ruleName) {
  selectSideTab("rules");
  const normalized = ruleName.trim();
  const cards = [...el.reference.querySelectorAll(".rule-card")];
  cards.forEach((c) => c.classList.remove("highlight-rule"));

  const target = cards.find((card) => card.dataset.ruleName === normalized);
  if (target) {
    target.classList.add("highlight-rule");
    target.scrollIntoView({ behavior: "smooth", block: "center" });
  }
}

function renderReference(tabName) {
  const blocks = tabName === "syntax" ? playground.syntax() : playground.rules();
  el.reference.replaceChildren();

  if (blocks.length === 0) {
    el.reference.append(node("p", "judgment", "Esta linguagem não declara esta referência."));
    return;
  }

  if (tabName === "syntax") {
    for (const block of blocks) {
      if (block.kind !== "math") continue;
      const holder = node("div", "syntax-table");
      renderTex(holder, block.web);
      el.reference.append(holder);
    }
    return;
  }

  let group = null;
  let cards = null;
  let expectJudgment = false;

  for (const block of blocks) {
    if (block.kind === "heading") {
      group = node("section", "rule-group");
      group.append(node("h3", "", block.text));
      el.reference.append(group);
      expectJudgment = true;
    } else if (block.kind === "math" && group) {
      if (expectJudgment) {
        const line = node("p", "judgment", "Julgamento: ");
        const formula = node("span");
        renderTex(formula, block.web, { display: false });
        line.append(formula);
        group.append(line);
        cards = node("div", "cards");
        group.append(cards);
        expectJudgment = false;
      } else {
        const card = node("div", "rule-card");
        const match = block.text.match(/\[?([A-Za-z0-9_-]+)\]?/);
        if (match) card.dataset.ruleName = match[1];
        renderTex(card, block.web);
        cards.append(card);
      }
    }
  }
}

el.sideTabs.forEach((btn) =>
  btn.addEventListener("click", () => selectSideTab(btn.dataset.sideTab)),
);

function syncControls() {
  fill(el.mode, playground.availableModes());
  el.mode.value = playground.mode();
  el.fuel.value = playground.fuel();
  el.prompt.textContent = `${playground.mode()} ❯`;
}

function renderExamples() {
  const examples = playground.examples();
  el.examples.replaceChildren();

  for (const ex of examples) {
    const item = node("li", "example");

    const head = node("div", "title");
    const label = node("span", "", ex.title);
    const run = node("button", "", "▶");
    run.type = "button";
    run.title = "Executar agora";
    run.addEventListener("click", (ev) => {
      ev.preventDefault();
      ev.stopPropagation();
      if (el.line) {
        el.line.value = ex.source;
        autosize();
      }
      execute(ex.source);
    });
    head.append(label, run);

    const code = node("code", "", ex.source);
    code.title = "Carregar no editor";
    code.addEventListener("click", () => {
      el.line.value = ex.source;
      if (ex.source.includes("\n") || ex.source.includes(";;")) {
        setInputMode("buffer");
      }
      autosize();
      el.line.focus();
    });

    item.append(head, code);
    el.examples.append(item);
  }
}

function renderDefinitions() {
  const supported = playground.supportsDefinitions();
  el.definitionsPanel.hidden = !supported;
  if (!supported) return;

  const defs = playground.definitions();
  el.definitions.replaceChildren();

  if (defs.length === 0) {
    el.definitions.append(node("li", "definition muted", "nenhuma — digite nome = termo"));
    return;
  }

  for (const def of defs) {
    const item = node("li", "definition");
    const code = node("code", "", `${def.name} = ${def.term}`);
    code.title = "Inserir nome no cursor";
    code.addEventListener("click", () => insertAtCaret(def.name));
    item.append(code);
    el.definitions.append(item);
  }
}

function insertAtCaret(text) {
  const { selectionStart: start, selectionEnd: end, value } = el.line;
  el.line.value = value.slice(0, start) + text + value.slice(end);
  el.line.setSelectionRange(start + text.length, start + text.length);
  autosize();
  el.line.focus();
}

// --- execução e modos de entrada ---------------------------------------------

function setInputMode(mode) {
  inputMode = mode;
  const isBuffer = mode === "buffer";
  el.tabRepl.setAttribute("aria-selected", String(!isBuffer));
  el.tabBuffer.setAttribute("aria-selected", String(isBuffer));
  el.form.classList.toggle("is-buffer", isBuffer);
  el.submitBtn.textContent = isBuffer ? "Executar Buffer" : "Executar";
  el.inputHint.textContent = isBuffer
    ? "Ctrl+Enter executa · o texto permanece no editor"
    : "Enter executa · Shift+Enter quebra linha";
  el.line.placeholder = isBuffer
    ? "Escreva várias definições separadas por ;; (ex: id = λx:A. x ;; id)"
    : "Digite um termo, definição (x = t) ou :help...";
  autosize();
  el.line.focus();
}

el.tabRepl.addEventListener("click", () => setInputMode("repl"));
el.tabBuffer.addEventListener("click", () => setInputMode("buffer"));

function execute(line) {
  line = line.trim();
  if (!line) return;

  remember(line);

  let kind;
  let text;
  let blocks = [];
  try {
    const reply = playground.submit(line);
    kind = reply.kind;
    text = reply.text;
    blocks = reply.blocks ?? [];
  } catch (error) {
    kind = "error";
    text =
      `erro interno: ${error}\n` +
      "A sessão foi reiniciada; se o problema persistir, recarregue a página.";
    openLanguage(playground.language(), {}, { quiet: true });
  }

  addEntry(line, kind, text, blocks, kind === "error" ? null : analysisFor(line));
  syncControls();
  renderDefinitions();

  if (!line.startsWith(":")) lastTerm = line;
}

function openLanguage(name, params = {}, { quiet = false } = {}) {
  playground?.free();
  playground = new Playground(name);

  el.language.value = name;
  el.description.textContent = playground.description();

  if (params.mode) {
    try {
      playground.setMode(params.mode);
    } catch { /* modo inválido no hash */ }
  }
  const fuel = Number(params.fuel);
  if (Number.isFinite(fuel) && fuel > 0) playground.setFuel(fuel);

  syncControls();
  renderExamples();
  renderDefinitions();
  if (activeSideTab !== "context") renderReference(activeSideTab);

  if (!quiet) {
    clearLog();
    inputHistory.length = 0;
    cursor = 0;
    lastTerm = "";
    addEntry(null, "info", `${name}: ${playground.description()}\nDigite um termo, ou :help.`);
  }
}

// --- eventos de formulário e teclado -----------------------------------------

function autosize() {
  el.line.style.height = "auto";
  const minHeight = inputMode === "buffer" ? 110 : 34;
  el.line.style.height = `${Math.max(minHeight, el.line.scrollHeight)}px`;
}

function submitLine() {
  const text = el.line.value;
  if (inputMode === "repl") {
    el.line.value = "";
    autosize();
  }
  execute(text);
}

el.form.addEventListener("submit", (event) => {
  event.preventDefault();
  submitLine();
});

el.line.addEventListener("input", () => {
  autosize();
  if (el.line.value.includes("\\")) {
    const caret = el.line.selectionStart;
    el.line.value = el.line.value.replaceAll("\\", "λ");
    el.line.setSelectionRange(caret, caret);
  }
});

el.line.addEventListener("keydown", (event) => {
  const { value, selectionStart, selectionEnd } = el.line;

  if (event.key === "Enter" && !event.isComposing) {
    const force = event.ctrlKey || event.metaKey;
    if (force) {
      event.preventDefault();
      submitLine();
      return;
    }
    if (inputMode === "repl" && !event.shiftKey && !playground.needsMore(value)) {
      event.preventDefault();
      submitLine();
      return;
    }
  } else if (inputMode === "repl" && event.key === "ArrowUp" && !value.slice(0, selectionStart).includes("\n")) {
    if (cursor === inputHistory.length) draft = value;
    if (cursor > 0) el.line.value = inputHistory[--cursor];
    autosize();
    event.preventDefault();
  } else if (inputMode === "repl" && event.key === "ArrowDown" && !value.slice(selectionEnd).includes("\n")) {
    if (cursor < inputHistory.length) {
      cursor++;
      el.line.value = cursor === inputHistory.length ? draft : inputHistory[cursor];
      autosize();
    }
    event.preventDefault();
  } else if (event.ctrlKey && event.key.toLowerCase() === "l") {
    clearLog();
    event.preventDefault();
  }
});

el.insertLambda.addEventListener("click", () => insertAtCaret("λ"));
el.language.addEventListener("change", () => openLanguage(el.language.value));

el.mode.addEventListener("change", () => {
  playground.setMode(el.mode.value);
  syncControls();
});

el.fuel.addEventListener("change", () => {
  el.fuel.value = playground.setFuel(Number(el.fuel.value) || 0);
});

el.clear.addEventListener("click", () => {
  clearLog();
  el.line.focus();
});

el.share.addEventListener("click", async () => {
  const url = shareUrl();
  window.history.replaceState(null, "", url);
  const ok = await copyText(url);
  addEntry(null, "info", ok ? "link copiado para a área de transferência" : `link: ${url}`);
});

// --- inicialização -----------------------------------------------------------

function fatal(error) {
  const box = node("div", "fatal");
  box.append(
    node("h2", "", "Não foi possível carregar o WebAssembly"),
    Object.assign(node("p"), {
      innerHTML: "Compile o módulo e sirva a pasta por HTTP: <code>wasm-pack build web --target web --out-dir www/pkg --release</code>",
    }),
    node("pre", "", String(error)),
  );
  document.body.replaceChildren(box);
}

let reportExtras = null;

async function main() {
  applySavedTheme();
  try {
    await init();
  } catch (error) {
    fatal(error);
    return;
  }

  const extrasBar = document.getElementById("rv-extras-bar");
  const challengesPanel = document.getElementById("rv-challenges-panel");
  if (extrasBar) {
    const drawerBtn = document.createElement("button");
    drawerBtn.type = "button";
    drawerBtn.className = "rv-drawer-toggle";
    drawerBtn.textContent = "Menu";
    drawerBtn.addEventListener("click", () => {
      document.body.classList.toggle("rv-drawer-open");
    });
    extrasBar.append(drawerBtn, createThemeButton());
  }
  reportExtras = bindReportExtras({
    getCurrentLanguage: () => playground?.language?.(),
    getCurrentSource: () => (el.line?.value?.trim() || lastTerm || ""),
    setLanguageAndSource(lang, sample) {
      if (!lang) return;
      if (playground?.language?.() !== lang) {
        openLanguage(lang);
      }
      if (typeof sample === "string" && el.line) {
        el.line.value = sample;
        if (sample.includes("\n") || sample.includes(";;")) {
          setInputMode("buffer");
        }
        autosize();
        execute(sample);
      }
    },
    challengesContainer: challengesPanel,
  });

  reportExtras?.updateChallenges?.(null);
  const names = languages();
  fill(el.language, names);
  fill(el.mode, modes());

  const params = readHash();
  openLanguage(names.includes(params.lang) ? params.lang : names[0], params);

  if (params.q) execute(params.q);
  el.line.focus();
}

main();
