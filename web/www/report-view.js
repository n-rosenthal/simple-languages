// Visualização do relatório JSON (`report(language, source)` do wasm).
// Só apresenta: toda a semântica vem do Rust. Uso em main.js:
//
//   import { report } from "./pkg/tapl_web.js";
//   import { renderReport } from "./report-view.js";
//   renderReport(document.getElementById("report"), JSON.parse(report(lang, src)));
//
// O redex de cada passo é exato (`step.redex` / `step.ast`); `focus` é só a
// aproximação por diff de texto, usada se a linguagem não tem AST.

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

/** Texto com o trecho [start,end) (em chars) destacado. */
export function highlighted(text, range) {
  const chars = [...text];
  const span = el("code", { class: "rv-term" });
  if (!range) { span.textContent = text; return span; }
  span.append(
    chars.slice(0, range.start).join(""),
    el("mark", {}, chars.slice(range.start, range.end).join("")),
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

function tree(node) {
  const premises = el("div", { class: "rv-premises" }, ...node.premises.map(tree));
  const line = el("div", { class: "rv-conclusion" });
  math(line, node.conclusion);
  line.append(el("span", { class: "rv-rule" }, ` ${node.rule}`));
  return el("div", { class: "rv-deriv" }, premises, line);
}

function stepper(small) {
  let i = 0;
  const view = el("div", { class: "rv-stepper" });
  const total = small.steps.length;
  const draw = () => {
    view.replaceChildren();
    const state = i === 0 ? small.start : small.steps[i - 1].to;
    const info = i === 0 ? null : small.steps[i - 1];
    view.append(
      el("div", { class: "rv-controls" },
        el("button", { onclick: () => { i = 0; draw(); } }, "⏮"),
        el("button", { onclick: () => { i = Math.max(0, i - 1); draw(); } }, "◀"),
        el("span", {}, ` ${i} / ${total}${small.truncated ? "+" : ""} `),
        el("button", { onclick: () => { i = Math.min(total, i + 1); draw(); } }, "▶"),
        el("button", { onclick: () => { i = total; draw(); } }, "⏭"),
      ),
      math(el("div", { class: "rv-state" }), state),
      // o redex exato do PRÓXIMO passo, no AST do estado atual
      i < total && small.steps[i].ast
        ? el("ul", { class: "rv-ast" }, astTree(small.steps[i].ast))
        : "",
      i < total ? el("div", { class: "rv-next" }, "próxima regra: ", el("strong", {}, small.steps[i].rule)) : "",
      info ? el("div", { class: "rv-applied" }, "regra: ", el("strong", {}, info.rule)) : "",
      i === total ? el("div", { class: "rv-outcome" }, `resultado: ${small.outcome}`) : "",
    );
  };
  draw();
  return view;
}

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
    : el("pre", { class: "rv-error" }, r.big.error)],
  ["program", "Programa", (r) => el("pre", {}, r.program.ok ? r.program.text : r.program.error)],
  ["machine", "Máquina", (r) => r.machine.ok
    ? el("div", {}, el("p", {}, `${r.machine.outcome}, ${r.machine.steps} passos, valor: ${r.machine.value ?? "—"}`),
        el("pre", {}, r.machine.trace))
    : el("pre", { class: "rv-error" }, r.machine.error)],
  ["laws", "Leis", (r) => el("p", {}, r.laws.violated.length
    ? `violadas: ${r.laws.violated.join(", ")}`
    : `${r.laws.applicable} leis aplicáveis, nenhuma violada`)],
];

export function renderReport(container, report) {
  container.replaceChildren();
  if (!report.ok) {
    const d = report.diagnostic;
    container.append(el("pre", { class: "rv-error" }, d.rendered ?? d.message));
    return;
  }
  const body = el("div", { class: "rv-tab-body" });
  const bar = el("div", { class: "rv-tabs", role: "tablist" });
  const show = (key) => {
    const tab = TABS.find((t) => t[0] === key);
    body.replaceChildren(tab[2](report));
    for (const b of bar.children) b.setAttribute("aria-selected", String(b.dataset.key === key));
  };
  for (const [key, label] of TABS) {
    if (report[key] === undefined && key !== "laws") continue;
    const b = el("button", { role: "tab", onclick: () => show(key) }, label);
    b.dataset.key = key;
    bar.append(b);
  }
  container.append(bar, body);
  show(bar.firstChild.dataset.key);
}
