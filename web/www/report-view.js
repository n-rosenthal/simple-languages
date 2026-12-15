// Visualização do relatório JSON (`report(language, source)` do wasm).
// Só apresenta: toda a semântica vem do Rust. Uso em main.js:
//
//   import { report } from "./pkg/simple_languages_web.js";
//   import { renderReport } from "./report-view.js";
//   renderReport(container, JSON.parse(report(lang, src)), { tab: "small" });
//
// Small-step: `redex_span` marca, no texto do estado, o redex exato do
// próximo passo e `result_span` o contractum no estado seguinte. `focus` (diff
// de texto) só é usado por linguagens sem AST.

const katex = window.katex;

function el(tag, attrs = {}, ...children) {
  const node = document.createElement(tag);
  for (const [k, v] of Object.entries(attrs)) {
    if (k === "class") node.className = v;
    else if (k.startsWith("on")) node.addEventListener(k.slice(2), v);
    else node.setAttribute(k, v);
  }
  for (const c of children) node.append(c);
  return node;
}

function math(target, m) {
  if (katex) {
    try {
      katex.render(m.latex, target, { throwOnError: false, displayMode: false });
      return target;
    } catch (_) { /* cai no texto */ }
  }
  target.textContent = m.text;
  return target;
}

const slice = (text, range) => (range ? [...text].slice(range.start, range.end).join("") : "");

/** Texto com o trecho [start,end) (em chars) destacado. */
export function highlighted(text, range, cls = "rv-mark") {
  const chars = [...text];
  const span = el("code", { class: "rv-term" });
  if (!range) { span.textContent = text; return span; }
  span.append(
    chars.slice(0, range.start).join(""),
    el("mark", { class: cls }, chars.slice(range.start, range.end).join("")),
    chars.slice(range.end).join(""),
  );
  return span;
}

/** O AST como lista aninhada; o nó marcado `redex` é o redex exato do passo. */
export function astTree(node) {
  const label = el("span", { class: node.redex ? "rv-ast-node rv-redex" : "rv-ast-node" }, node.label);
  if (node.span) label.dataset.span = `${node.span.start}-${node.span.end}`;
  if (node.redex) label.setAttribute("aria-label", `${node.label} (redex)`);
  if (!node.children.length) return el("li", {}, label);
  return el("li", {}, label, el("ul", {}, ...node.children.map(astTree)));
}

/** Árvore de derivação; clicar numa conclusão recolhe/expande suas premissas. */
function tree(node) {
  const premises = el("div", { class: "rv-premises" }, ...node.premises.map(tree));
  const line = el("div", { class: "rv-conclusion" });
  math(line, node.conclusion);
  line.append(el("span", { class: "rv-rule" }, ` ${node.rule}`));
  const box = el("div", { class: "rv-deriv" }, premises, line);
  if (node.premises.length) {
    line.classList.add("rv-collapsible");
    line.title = "clique para recolher ou expandir as premissas";
    line.addEventListener("click", () => {
      const hidden = box.classList.toggle("rv-collapsed");
      line.setAttribute("aria-expanded", String(!hidden));
    });
  }
  return box;
}

// -----------------------------------------------------------------------------
// Small-step
// -----------------------------------------------------------------------------

function stepper(small) {
  let i = 0;
  const total = small.steps.length;
  const view = el("div", { class: "rv-stepper", tabindex: "0" });

  const go = (n) => { i = Math.max(0, Math.min(total, n)); draw(); };
  view.addEventListener("keydown", (e) => {
    if (e.key === "ArrowRight") { go(i + 1); e.preventDefault(); }
    else if (e.key === "ArrowLeft") { go(i - 1); e.preventDefault(); }
    else if (e.key === "Home") { go(0); e.preventDefault(); }
    else if (e.key === "End") { go(total); e.preventDefault(); }
  });

  function draw() {
    const state = i === 0 ? small.start : small.steps[i - 1].to;
    const next = i < total ? small.steps[i] : null;
    const prev = i > 0 ? small.steps[i - 1] : null;

    const slider = el("input", { type: "range", min: "0", max: String(total), value: String(i), "aria-label": "passo" });
    slider.addEventListener("input", () => go(Number(slider.value)));

    view.replaceChildren(
      el("div", { class: "rv-controls" },
        el("button", { type: "button", title: "início", onclick: () => go(0) }, "⏮"),
        el("button", { type: "button", title: "passo anterior (←)", onclick: () => go(i - 1) }, "◀"),
        slider,
        el("button", { type: "button", title: "próximo passo (→)", onclick: () => go(i + 1) }, "▶"),
        el("button", { type: "button", title: "fim", onclick: () => go(total) }, "⏭"),
        el("span", { class: "rv-count" }, `${i} / ${total}${small.truncated ? "+" : ""}`),
      ),
    );

    // o estado como texto, com o redex exato do PRÓXIMO passo marcado
    const range = next ? (next.redex_span ?? next.focus) : null;
    view.append(el("div", { class: "rv-state-text" }, highlighted(state.text, range)));
    view.append(math(el("div", { class: "rv-state" }), state));

    if (prev) {
      const before = slice(prev.from.text, prev.redex_span ?? prev.focus);
      const after = slice(prev.to.text, prev.result_span ?? prev.focus_after);
      view.append(el("div", { class: "rv-applied" },
        "aplicada: ", el("strong", {}, prev.rule),
        before && after ? el("span", {}, " ", el("code", {}, before), " → ", el("code", {}, after)) : ""));
    }
    if (next) {
      const rule = el("strong", {}, next.rule);
      view.append(el("div", { class: "rv-next" }, "próxima regra: ", rule,
        next.redex ? el("span", { class: "rv-muted" }, ` (redex em ${next.redex.length ? "[" + next.redex.join(", ") + "]" : "raiz"})`) : ""));
      if (next.ast) view.append(el("ul", { class: "rv-ast" }, astTree(next.ast)));
    } else {
      view.append(el("div", { class: "rv-outcome" }, `resultado: ${small.outcome}`));
    }
  }
  draw();
  return view;
}

// -----------------------------------------------------------------------------
// Máquina
// -----------------------------------------------------------------------------

function machineTable(m) {
  const list = (items) => items.join(", ");
  const row = (n, rule, instr, cfg, cls = "") => el("tr", { class: cls },
    el("td", { class: "rv-num" }, n),
    el("td", {}, rule),
    el("td", {}, el("code", {}, instr)),
    el("td", {}, el("code", {}, `[${list(cfg.stack)}]`)),
    el("td", {}, el("code", {}, `[${list(cfg.env)}]`)),
    el("td", { class: "rv-num" }, String(cfg.frames)),
  );

  const body = el("tbody", {}, row("", "início", m.start.next, m.start, "rv-start"));
  m.rows.forEach((r, k) => body.append(row(String(k + 1), r.rule, r.instr, r.config)));

  return el("div", {},
    el("p", {}, `${m.outcome}, ${m.steps} passos, valor: `, el("code", {}, m.value ?? "—")),
    el("div", { class: "rv-scroll" },
      el("table", { class: "rv-machine" },
        el("thead", {}, el("tr", {},
          ...["#", "regra", "instrução", "pilha (topo à direita)", "ambiente (mais recente primeiro)", "quadros"]
            .map((h) => el("th", {}, h)))),
        body)),
    m.truncated ? el("p", { class: "rv-muted" }, `… (mostrando os ${m.rows.length} primeiros passos de ${m.steps})`) : "",
  );
}

// -----------------------------------------------------------------------------
// Abas
// -----------------------------------------------------------------------------

const TABS = [
  ["term", "Termo", (r) => el("div", {}, math(el("div"), r.term),
    r.ast ? el("ul", { class: "rv-ast" }, astTree(r.ast)) : "")],
  ["type", "Tipo", (r) => r.type.ok
    ? el("div", {}, math(el("div"), r.type.type), tree(r.type.tree))
    // `rendered` mostra o trecho do fonte com ^ sob o subtermo culpado
    : el("pre", { class: "rv-error" }, r.type.rendered ?? r.type.error)],
  ["small", "Small-step", (r) => stepper(r.small)],
  ["big", "Big-step", (r) => r.big.ok
    ? el("div", {}, math(el("div"), r.big.value), tree(r.big.tree))
    : el("pre", { class: "rv-error" }, r.big.rendered ?? r.big.error)],
  ["program", "Programa", (r) => r.program.ok
    ? el("pre", {}, r.program.text)
    : el("pre", { class: "rv-error" }, r.program.rendered ?? r.program.error)],
  ["machine", "Máquina", (r) => r.machine.ok
    ? machineTable(r.machine)
    : el("pre", { class: "rv-error" }, r.machine.rendered ?? r.machine.error)],
  ["laws", "Leis", (r) => el("p", {}, r.laws.violated.length
    ? `violadas: ${r.laws.violated.join(", ")}`
    : `${r.laws.applicable} leis aplicáveis, nenhuma violada`)],
];

/** A aba a abrir primeiro: a pedida, senão o erro de tipo, senão a execução. */
function initialTab(report, wanted) {
  const has = (k) => k === "laws" || report[k] !== undefined;
  if (wanted && has(wanted)) return wanted;
  if (report.type && report.type.ok === false) return "type";
  return has("small") ? "small" : "term";
}

export function renderReport(container, report, { tab } = {}) {
  container.replaceChildren();
  if (!report.ok) {
    const d = report.diagnostic;
    container.append(el("pre", { class: "rv-error" }, d.rendered ?? d.message));
    return;
  }
  const body = el("div", { class: "rv-tab-body" });
  const bar = el("div", { class: "rv-tabs", role: "tablist" });
  const show = (key) => {
    const entry = TABS.find((t) => t[0] === key);
    body.replaceChildren(entry[2](report));
    for (const b of bar.children) b.setAttribute("aria-selected", String(b.dataset.key === key));
  };
  for (const [key, label] of TABS) {
    if (report[key] === undefined && key !== "laws") continue;
    const b = el("button", { type: "button", role: "tab", onclick: () => show(key) }, label);
    b.dataset.key = key;
    bar.append(b);
  }
  container.append(bar, body);
  show(initialTab(report, tab));
}
