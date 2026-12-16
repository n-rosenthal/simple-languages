// Visualização do relatório JSON (`report(language, source)` do wasm).
// Inclui: Sincronização bidirecional Texto <-> AST, subárvores retráteis com
// toolbar, Stepper, Árvores de Derivação com links para Regras e boost de `fuel`.

const katex = window.katex;

function el(tag, attrs = {}, ...children) {
  const node = document.createElement(tag);
  for (const [k, v] of Object.entries(attrs)) {
    if (k === "class") node.className = v;
    else if (k.startsWith("on")) node.addEventListener(k.slice(2), v);
    else node.setAttribute(k, v);
  }
  for (const c of children) if (c !== null && c !== undefined) node.append(c);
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

/** Pedaços do texto: cada token (com a sua classe) e os vazios entre eles. */
function pieces(length, tokens) {
  const out = [];
  let pos = 0;
  for (const [s, e, k] of tokens ?? []) {
    if (s > pos) out.push({ s: pos, e: s, k: null });
    out.push({ s, e, k });
    pos = e;
  }
  if (pos < length) out.push({ s: pos, e: length, k: null });
  return out;
}

/** Parte os pedaços que atravessam a posição `at`. */
const cut = (list, at) =>
  list.flatMap((p) => (p.s < at && at < p.e ? [{ ...p, e: at }, { ...p, s: at }] : [p]));

/** Destaca no texto os tokens dentro de `span` (nó da AST sob o mouse). */
function setHoverSpan(termContainer, span) {
  if (!termContainer) return;
  for (const tk of termContainer.querySelectorAll(".tk")) {
    const active = span && Number(tk.dataset.s) >= span.start && Number(tk.dataset.e) <= span.end;
    tk.classList.toggle("rv-hover-span", Boolean(active));
  }
}

/** Destaca na AST o menor nó que contém [s, e) e, com `scroll`, expande os ancestrais. */
function highlightAstNodeAt(astRoot, s, e, { scroll = false } = {}) {
  if (!astRoot) return;
  for (const n of astRoot.querySelectorAll(".rv-ast-hover")) n.classList.remove("rv-ast-hover");
  if (s === null || s === undefined) return;

  let bestNode = null;
  let bestLen = Infinity;
  for (const label of astRoot.querySelectorAll(".rv-ast-node[data-start]")) {
    const start = Number(label.dataset.start);
    const end = Number(label.dataset.end);
    if (start <= s && e <= end && end - start <= bestLen) {
      bestLen = end - start;
      bestNode = label;
    }
  }
  if (!bestNode) return;

  bestNode.classList.add("rv-ast-hover");
  if (scroll) {
    let parentLi = bestNode.closest("li");
    while (parentLi) {
      if (parentLi.classList.contains("rv-ast-collapsed")) {
        parentLi.classList.remove("rv-ast-collapsed");
        const toggle = parentLi.querySelector(":scope > .rv-ast-row > .rv-ast-toggle");
        if (toggle) {
          toggle.textContent = "▾";
          toggle.setAttribute("aria-expanded", "true");
        }
      }
      parentLi = parentLi.parentElement?.closest("li");
    }
    bestNode.scrollIntoView({ behavior: "smooth", block: "nearest" });
  }
}

/**
 * O termo como texto colorido. `tokens` é `[[início, fim, classe], ...]` do
 * relatório (ou `null`: texto simples); `range` marca um trecho (o redex do
 * passo). Cada token vira `span.tk.tk-<classe>`; com `getAstRoot`, passar o
 * mouse num token destaca o menor nó da AST que o contém, e clicar o revela.
 */
export function colorize(text, tokens, range = null, { cls = "rv-mark", getAstRoot = null } = {}) {
  const chars = [...text];
  let list = pieces(chars.length, tokens);
  if (range) list = cut(cut(list, range.start), range.end);

  const render = (p) => {
    const str = chars.slice(p.s, p.e).join("");
    if (!p.k) return document.createTextNode(str);
    const node = el("span", { class: `tk tk-${p.k}` }, str);
    node.dataset.s = String(p.s);
    node.dataset.e = String(p.e);
    if (getAstRoot) {
      node.addEventListener("mouseenter", () => highlightAstNodeAt(getAstRoot(), p.s, p.e));
      node.addEventListener("mouseleave", () => highlightAstNodeAt(getAstRoot(), null));
      node.addEventListener("click", () => highlightAstNodeAt(getAstRoot(), p.s, p.e, { scroll: true }));
      node.title = "Clique para localizar na AST";
    }
    return node;
  };

  const code = el("code", { class: "rv-term" });
  const inside = (p) => range && p.s >= range.start && p.e <= range.end;
  const mark = range ? el("mark", { class: cls }) : null;
  let placed = false;
  for (const p of list) {
    if (inside(p)) {
      mark.append(render(p));
      if (!placed) { code.append(mark); placed = true; }
    } else code.append(render(p));
  }
  return code;
}

/** Compatível com a versão sem cores. */
export const highlighted = (text, range, opts) => colorize(text, null, range, opts);

/** Nó recursivo da AST com distinção operador/folha e contração de subárvores. */
export function astTree(node, termContainer = null) {
  const hasChildren = node.children && node.children.length > 0;
  const kindCls = hasChildren ? "rv-ast-op" : "rv-ast-val";

  const label = el("span", {
    class: `rv-ast-node ${kindCls}${node.redex ? " rv-redex" : ""}`,
  }, node.label);

  if (node.span) {
    label.dataset.start = String(node.span.start);
    label.dataset.end = String(node.span.end);
    label.addEventListener("mouseenter", () => setHoverSpan(termContainer, node.span));
    label.addEventListener("mouseleave", () => setHoverSpan(termContainer, null));
  }
  if (node.redex) label.setAttribute("aria-label", `${node.label} (redex)`);

  if (!hasChildren) {
    return el("li", { class: "rv-ast-item rv-ast-leaf" },
      el("span", { class: "rv-ast-row" }, label));
  }

  const count = node.children.length;
  const li = el("li", { class: "rv-ast-item rv-ast-branch" });
  const badge = el("span", { class: "rv-ast-badge" }, `${count} ${count === 1 ? "ramo" : "ramos"}`);
  const toggle = el("button", {
    type: "button",
    class: "rv-ast-toggle",
    title: "Recolher ou expandir subárvore",
    "aria-expanded": "true",
  }, "▾");

  const setCollapsed = (collapsed) => {
    li.classList.toggle("rv-ast-collapsed", collapsed);
    toggle.textContent = collapsed ? "▸" : "▾";
    toggle.setAttribute("aria-expanded", String(!collapsed));
  };

  const toggleSubtree = (e) => {
    e.stopPropagation();
    setCollapsed(!li.classList.contains("rv-ast-collapsed"));
  };

  toggle.addEventListener("click", toggleSubtree);
  label.addEventListener("dblclick", toggleSubtree);
  badge.addEventListener("click", toggleSubtree);

  const row = el("span", { class: "rv-ast-row" }, toggle, label, badge);
  const childrenList = el("ul", {}, ...node.children.map((c) => astTree(c, termContainer)));

  li.append(row, childrenList);
  return li;
}

/** Envolve a árvore AST em um painel com controles de expandir/recolher em lote. */
function renderAstPanel(rootNode, termContainer) {
  const treeUl = el("ul", { class: "rv-ast" }, astTree(rootNode, termContainer));
  const hasBranches = rootNode.children && rootNode.children.length > 0;

  if (!hasBranches) {
    return { box: el("div", { class: "rv-ast-box" }, treeUl), treeUl };
  }

  const setAll = (collapsed, { skipRoot = false } = {}) => {
    const branches = [...treeUl.querySelectorAll(".rv-ast-branch")];
    branches.forEach((li, idx) => {
      if (skipRoot && idx === 0) {
        li.classList.remove("rv-ast-collapsed");
        const t = li.querySelector(":scope > .rv-ast-row > .rv-ast-toggle");
        if (t) { t.textContent = "▾"; t.setAttribute("aria-expanded", "true"); }
        return;
      }
      li.classList.toggle("rv-ast-collapsed", collapsed);
      const t = li.querySelector(":scope > .rv-ast-row > .rv-ast-toggle");
      if (t) {
        t.textContent = collapsed ? "▸" : "▾";
        t.setAttribute("aria-expanded", String(!collapsed));
      }
    });
  };

  const toolbar = el("div", { class: "rv-ast-toolbar" },
    el("span", {}, "Árvore Sintática (AST)"),
    el("div", { class: "rv-ast-toolbar-actions" },
      el("button", { type: "button", onclick: () => setAll(false) }, "Expandir tudo"),
      el("button", { type: "button", onclick: () => setAll(true, { skipRoot: true }) }, "Recolher ramos"),
    ),
  );

  return { box: el("div", { class: "rv-ast-box" }, toolbar, treeUl), treeUl };
}

function ruleLink(ruleName, onRuleClick) {
  if (!ruleName) return null;
  return el("button", {
    type: "button",
    class: "rv-rule-link",
    title: `Ver definição formal de ${ruleName}`,
    onclick: (e) => {
      e.stopPropagation();
      onRuleClick?.(ruleName);
    },
  }, ruleName);
}

function tree(node, onRuleClick) {
  const premises = el("div", { class: "rv-premises" }, ...node.premises.map((p) => tree(p, onRuleClick)));
  const line = el("div", { class: "rv-conclusion" });
  math(line, node.conclusion);
  line.append(" ", ruleLink(node.rule, onRuleClick));

  const box = el("div", { class: "rv-deriv" }, premises, line);
  if (node.premises.length) {
    line.classList.add("rv-collapsible");
    line.title = "Clique para recolher ou expandir as premissas";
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

function stepper(small, { onRuleClick, onIncreaseFuel } = {}) {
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
        el("button", { type: "button", title: "Início (Home)", onclick: () => go(0) }, "⏮"),
        el("button", { type: "button", title: "Passo anterior (←)", onclick: () => go(i - 1) }, "◀"),
        slider,
        el("button", { type: "button", title: "Próximo passo (→)", onclick: () => go(i + 1) }, "▶"),
        el("button", { type: "button", title: "Fim (End)", onclick: () => go(total) }, "⏭"),
        el("span", { class: "rv-count" }, `${i} / ${total}${small.truncated ? "+" : ""}`),
      ),
    );

    let astRootEl = null;
    const range = next ? (next.redex_span ?? next.focus) : null;
    const tokens = i === 0 ? small.start_tokens : small.steps[i - 1].to_tokens;
    const termCode = colorize(state.text, tokens, range, { getAstRoot: () => astRootEl });

    view.append(el("div", { class: "rv-state-text" }, termCode));
    view.append(math(el("div", { class: "rv-state" }), state));

    if (prev) {
      const before = slice(prev.from.text, prev.redex_span ?? prev.focus);
      const after = slice(prev.to.text, prev.result_span ?? prev.focus_after);
      view.append(el("div", { class: "rv-applied" },
        "aplicada: ", ruleLink(prev.rule, onRuleClick),
        before && after ? el("span", {}, " ", el("code", {}, before), " → ", el("code", {}, after)) : ""));
    }

    if (next) {
      view.append(el("div", { class: "rv-next" },
        "próxima regra: ", ruleLink(next.rule, onRuleClick),
        next.redex ? el("span", { class: "rv-muted" }, ` (redex em ${next.redex.length ? "[" + next.redex.join(", ") + "]" : "raiz"})`) : ""));
      if (next.ast) {
        const panel = renderAstPanel(next.ast, termCode);
        astRootEl = panel.treeUl;
        view.append(panel.box);
      }
    } else {
      const outcomeRow = el("div", { class: "rv-outcome" }, `resultado: ${small.outcome}`);
      if (small.truncated && onIncreaseFuel) {
        outcomeRow.append(" ", el("button", {
          type: "button",
          class: "rv-fuel-boost",
          onclick: () => onIncreaseFuel(500),
        }, "+500 passos e reexecutar"));
      }
      view.append(outcomeRow);
    }
  }
  draw();
  return view;
}

// -----------------------------------------------------------------------------
// Máquina
// -----------------------------------------------------------------------------

function machineTable(m, { onRuleClick, onIncreaseFuel } = {}) {
  const list = (items) => items.join(", ");
  const row = (n, rule, instr, cfg, cls = "") => el("tr", { class: cls },
    el("td", { class: "rv-num" }, n),
    el("td", {}, rule === "início" ? rule : ruleLink(rule, onRuleClick)),
    el("td", {}, el("code", {}, instr)),
    el("td", {}, el("code", {}, `[${list(cfg.stack)}]`)),
    el("td", {}, el("code", {}, `[${list(cfg.env)}]`)),
    el("td", { class: "rv-num" }, String(cfg.frames)),
  );

  const body = el("tbody", {}, row("", "início", m.start.next, m.start, "rv-start"));
  m.rows.forEach((r, k) => body.append(row(String(k + 1), r.rule, r.instr, r.config)));

  const summary = el("p", {}, `${m.outcome}, ${m.steps} passos, valor: `, el("code", {}, m.value ?? "—"));
  if (m.truncated && onIncreaseFuel) {
    summary.append(" ", el("button", {
      type: "button",
      class: "rv-fuel-boost",
      onclick: () => onIncreaseFuel(500),
    }, "+500 passos e reexecutar"));
  }

  return el("div", {},
    summary,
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
  ["small", "Small-step", (r, ctx) => stepper(r.small, ctx)],
  ["type", "Tipo", (r, ctx) => r.type.ok
    ? el("div", {}, math(el("div"), r.type.type), tree(r.type.tree, ctx.onRuleClick))
    : el("pre", { class: "rv-error" }, r.type.rendered ?? r.type.error)],
  ["big", "Big-step", (r, ctx) => r.big.ok
    ? el("div", {}, math(el("div"), r.big.value), tree(r.big.tree, ctx.onRuleClick))
    : el("pre", { class: "rv-error" }, r.big.rendered ?? r.big.error)],
  ["machine", "Máquina", (r, ctx) => r.machine.ok
    ? machineTable(r.machine, ctx)
    : el("pre", { class: "rv-error" }, r.machine.rendered ?? r.machine.error)],
  ["term", "Termo", (r) => {
    let astRootEl = null;
    const termCode = colorize(r.source, r.tokens, null, { getAstRoot: () => astRootEl });
    let astPanelBox = "";
    if (r.ast) {
      const panel = renderAstPanel(r.ast, termCode);
      astRootEl = panel.treeUl;
      astPanelBox = panel.box;
    }
    return el("div", {},
      el("div", { class: "rv-state-text" }, termCode),
      math(el("div"), r.term),
      astPanelBox,
    );
  }],
  ["program", "Programa", (r) => r.program.ok
    ? el("pre", {}, r.program.text)
    : el("pre", { class: "rv-error" }, r.program.rendered ?? r.program.error)],
  ["laws", "Leis", (r) => el("p", {}, r.laws.violated.length
    ? `violadas: ${r.laws.violated.join(", ")}`
    : `${r.laws.applicable} leis aplicáveis, nenhuma violada`)],
];

function initialTab(report, wanted) {
  const has = (k) => k === "laws" || report[k] !== undefined;
  if (wanted && has(wanted)) return wanted;
  if (report.type && report.type.ok === false) return "type";
  return has("small") ? "small" : "term";
}

export function renderReport(container, report, { tab, onRuleClick, onIncreaseFuel, rawElement } = {}) {
  container.replaceChildren();
  if (!report.ok) {
    const d = report.diagnostic;
    container.append(el("pre", { class: "rv-error" }, d.rendered ?? d.message));
    return;
  }

  const ctx = { onRuleClick, onIncreaseFuel };
  const body = el("div", { class: "rv-tab-body" });
  const bar = el("div", { class: "rv-tabs", role: "tablist" });

  const show = (key) => {
    if (key === "__raw__" && rawElement) {
      body.replaceChildren(rawElement);
    } else {
      const entry = TABS.find((t) => t[0] === key);
      if (entry) body.replaceChildren(entry[2](report, ctx));
    }
    for (const b of bar.children) b.setAttribute("aria-selected", String(b.dataset.key === key));
  };

  for (const [key, label] of TABS) {
    if (report[key] === undefined && key !== "laws") continue;
    const b = el("button", { type: "button", role: "tab", onclick: () => show(key) }, label);
    b.dataset.key = key;
    bar.append(b);
  }

  if (rawElement) {
    const rawBtn = el("button", { type: "button", role: "tab", onclick: () => show("__raw__") }, "Texto / LaTeX");
    rawBtn.dataset.key = "__raw__";
    bar.append(rawBtn);
  }

  container.append(bar, body);
  show(initialTab(report, tab));
}
