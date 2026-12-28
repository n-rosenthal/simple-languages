// Visualização do relatório JSON (`report(language, source)` do wasm).
// Inclui: Stepper com sincronização AST <-> Texto, Árvores de Derivação,
// setas/vínculos de binding, alternância nomes <-> De Bruijn, visão da máquina
// em blocos de pilha e quadros de ambiente, e ação de aumento de `fuel`.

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
  if (!m) return target;
  if (katex && m.latex) {
    try {
      katex.render(m.latex, target, { throwOnError: false, displayMode: false });
      return target;
    } catch (_) { /* fallback para texto */ }
  }
  target.textContent = m.text ?? "";
  return target;
}

const slice = (text, range) => (range ? [...text].slice(range.start, range.end).join("") : "");

function pathKey(path) {
  return Array.isArray(path) ? path.join(".") : "";
}

function buildBindingMaps(bindings) {
  const byNode = new Map();
  const pairs = [];
  if (!Array.isArray(bindings)) return { byNode, pairs };

  bindings.forEach((pair, idx) => {
    const bKey = pathKey(pair.binder);
    const oKey = pathKey(pair.occurrence);
    if (!bKey || !oKey) return;
    pairs.push({ idx: idx + 1, binder: pair.binder, occurrence: pair.occurrence, bKey, oKey });

    if (!byNode.has(bKey)) byNode.set(bKey, []);
    byNode.get(bKey).push({ kind: "binder", target: oKey, pairIdx: idx + 1 });

    if (!byNode.has(oKey)) byNode.set(oKey, []);
    byNode.get(oKey).push({ kind: "occurrence", target: bKey, pairIdx: idx + 1 });
  });
  return { byNode, pairs };
}

/** Texto com destaque de redex/hover e classificação de tokens (parâmetro vs variável). */
export function highlighted(text, range, cls = "rv-mark", tokens = null) {
  const chars = [...text];
  const container = el("code", { class: "rv-term" });

  const tokenAt = (idx) => {
    if (!Array.isArray(tokens)) return null;
    for (const tok of tokens) {
      if (Array.isArray(tok) && tok.length >= 3) {
        const [start, end, kind] = tok;
        if (idx >= start && idx < end) return String(kind);
      }
    }
    return null;
  };

  chars.forEach((ch, idx) => {
    const inRedex = range && idx >= range.start && idx < range.end;
    const tokKind = tokenAt(idx);
    const classes = [inRedex ? cls : "rv-char"];
    if (tokKind === "param" || tokKind === "binder") classes.push("rv-tok-param");
    if (tokKind === "variable") classes.push("rv-tok-var");

    const span = el("span", {
      class: classes.join(" "),
      "data-idx": String(idx),
      ...(tokKind ? { "data-token": tokKind } : {}),
    }, ch);
    container.append(span);
  });

  return container;
}

function setHoverSpan(termContainer, span) {
  if (!termContainer) return;
  for (const ch of termContainer.children) {
    const idx = Number(ch.dataset.idx);
    const active = span && idx >= span.start && idx < span.end;
    ch.classList.toggle("rv-hover-span", Boolean(active));
  }
}

function highlightBindingPeer(astRoot, targetKey, active) {
  if (!astRoot || !targetKey) return;
  const peer = astRoot.querySelector(`[data-path="${CSS.escape(targetKey)}"]`);
  if (peer) peer.classList.toggle("rv-binding-peer", active);
}

/** AST como lista aninhada com destaque bidirecional no texto e setas de binding. */
export function astTree(node, termContainer = null, path = [], bindingMaps = null, astRootRef = { current: null }) {
  const curPath = pathKey(path);
  const label = el("span", {
    class: node.redex ? "rv-ast-node rv-redex" : "rv-ast-node",
    "data-path": curPath,
  }, node.label);

  if (node.span) {
    label.dataset.span = `${node.span.start}-${node.span.end}`;
    label.addEventListener("mouseenter", () => setHoverSpan(termContainer, node.span));
    label.addEventListener("mouseleave", () => setHoverSpan(termContainer, null));
  }
  if (node.redex) label.setAttribute("aria-label", `${node.label} (redex)`);

  const links = bindingMaps?.byNode?.get(curPath);
  if (links && links.length) {
    label.classList.add("rv-has-binding");
    const arrowBadges = links.map((lnk) => {
      const symbol = lnk.kind === "binder" ? `↦ ${lnk.target}` : `↖ ${lnk.target}`;
      const badge = el("button", {
        type: "button",
        class: `rv-arrow-btn rv-arrow-${lnk.kind}`,
        title: lnk.kind === "binder"
          ? `Ligador #${lnk.pairIdx} aponta para ocorrência em [${lnk.target}]`
          : `Ocorrência #${lnk.pairIdx} liga ao binder em [${lnk.target}]`,
        onclick: (e) => {
          e.stopPropagation();
          highlightBindingPeer(astRootRef.current, lnk.target, true);
          setTimeout(() => highlightBindingPeer(astRootRef.current, lnk.target, false), 900);
        },
      }, symbol);
      badge.addEventListener("mouseenter", () => highlightBindingPeer(astRootRef.current, lnk.target, true));
      badge.addEventListener("mouseleave", () => highlightBindingPeer(astRootRef.current, lnk.target, false));
      return badge;
    });
    label.append(" ", ...arrowBadges);
  }

  const children = node.children ?? [];
  if (!children.length) return el("li", {}, label);
  return el(
    "li",
    {},
    label,
    el("ul", {}, ...children.map((c, idx) => astTree(c, termContainer, [...path, idx], bindingMaps, astRootRef))),
  );
}

function bindingsPanel(bindings) {
  const { pairs } = buildBindingMaps(bindings);
  if (!pairs.length) return null;
  const items = pairs.map((p) =>
    el(
      "li",
      { class: "rv-binding-item" },
      el("span", { class: "rv-arrow-glyph" }, "↦"),
      " ",
      el("code", {}, `binder [${p.binder.join(", ")}]`),
      " → ",
      el("code", {}, `occ [${p.occurrence.join(", ")}]`),
    ),
  );
  return el("details", { class: "rv-bindings", open: true },
    el("summary", {}, `Setas de binding (${pairs.length})`),
    el("ul", {}, ...items),
  );
}

// A mesma linguagem λ, com nomes ou em índices de De Bruijn: o par vem da
// estratégia (a família "lambda" também tem o stlc, que não tem versão nameless).
const NOTATION_PAIRS = {
  lambda: "nameless",
  "lambda-name": "nameless-name",
  "lambda-normal": "nameless-normal",
};
const NOTATION_BACK = Object.fromEntries(Object.entries(NOTATION_PAIRS).map(([n, d]) => [d, n]));

function notationSwitcher(report, onSwitchNotation) {
  const lang = report?.language;
  if (!onSwitchNotation) return null;
  const named = lang in NOTATION_PAIRS;
  const targetLang = named ? NOTATION_PAIRS[lang] : NOTATION_BACK[lang];
  if (!targetLang) return null;
  const label = named ? "Ver em De Bruijn (nameless)" : "Ver com nomes (lambda)";
  return el("button", {
    type: "button",
    class: "rv-notation-toggle",
    onclick: () => onSwitchNotation(targetLang),
  }, label);
}

function familyHeader(report, onSwitchNotation) {
  const fam = report.family;
  if (!fam || !fam.id) return null;
  const parts = [`Família: ${fam.title ?? fam.id} (${fam.id})`];
  if (Array.isArray(fam.axes) && fam.axes.length) {
    parts.push(fam.axes.map((a) => `${a.axis}=${a.value}`).join(", "));
  }
  const switcher = notationSwitcher(report, onSwitchNotation);
  return el("div", { class: "rv-family-meta" },
    el("span", {}, parts.join(" · ")),
    switcher ?? "",
  );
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
  const premises = el("div", { class: "rv-premises" }, ...(node.premises ?? []).map((p) => tree(p, onRuleClick)));
  const line = el("div", { class: "rv-conclusion" });
  math(line, node.conclusion);
  line.append(" ", ruleLink(node.rule, onRuleClick));

  const box = el("div", { class: "rv-deriv" }, premises, line);
  if ((node.premises ?? []).length) {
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

function stepper(small, { onRuleClick, onIncreaseFuel, bindings, tokens } = {}) {
  let i = 0;
  const total = small.steps.length;
  const view = el("div", { class: "rv-stepper", tabindex: "0" });
  const bMaps = buildBindingMaps(bindings);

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

    const range = next ? (next.redex_span ?? next.focus) : null;
    const stepTokens = i === 0 ? (small.start_tokens ?? tokens) : tokens;
    const termCode = highlighted(state.text, range, "rv-mark", stepTokens);
    view.append(el("div", { class: "rv-state-text" }, termCode));
    view.append(math(el("div", { class: "rv-state" }), state));
    if (state.store) view.append(el("div", { class: "rv-muted" }, `μ = {${state.store}}`));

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
        const ref = { current: null };
        const ul = el("ul", { class: "rv-ast" }, astTree(next.ast, termCode, [], bMaps, ref));
        ref.current = ul;
        view.append(ul);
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

    const panel = bindingsPanel(bindings);
    if (panel) view.append(panel);
  }
  draw();
  return view;
}

// -----------------------------------------------------------------------------
// Máquina (blocos de pilha e quadros de ambiente)
// -----------------------------------------------------------------------------

function blockList(items, emptyLabel = "vazio") {
  if (!Array.isArray(items) || !items.length) {
    return el("span", { class: "rv-block-empty" }, emptyLabel);
  }
  return el("div", { class: "rv-block-row" },
    ...items.map((item, idx) => el("span", {
      class: idx === items.length - 1 ? "rv-block rv-block-top" : "rv-block",
    }, String(item))),
  );
}

function machineBlocks(m, { onRuleClick, onIncreaseFuel } = {}) {
  const summary = el("p", {}, `${m.outcome}, ${m.steps} passos, valor: `, el("code", {}, m.value ?? "—"));
  if (m.truncated && onIncreaseFuel) {
    summary.append(" ", el("button", {
      type: "button",
      class: "rv-fuel-boost",
      onclick: () => onIncreaseFuel(500),
    }, "+500 passos e reexecutar"));
  }

  const renderStateCard = (stepNum, rule, instr, cfg, isStart = false) => {
    const frames = Array.from({ length: Number(cfg.frames ?? 0) }, (_, fIdx) =>
      el("span", { class: "rv-frame-chip" }, `quadro #${fIdx + 1}`),
    );
    return el("div", { class: isStart ? "rv-machine-card rv-start" : "rv-machine-card" },
      el("div", { class: "rv-machine-card-head" },
        el("span", { class: "rv-step-badge" }, isStart ? "início" : `#${stepNum}`),
        rule === "início" ? el("span", {}, rule) : ruleLink(rule, onRuleClick),
        el("code", { class: "rv-instr-pill" }, instr ?? "—"),
        el("span", { class: "rv-frames-group" },
          frames.length ? frames : el("span", { class: "rv-block-empty" }, "0 quadros"),
        ),
      ),
      el("div", { class: "rv-machine-lanes" },
        el("div", { class: "rv-lane" },
          el("div", { class: "rv-lane-label" }, "Pilha (topo à direita)"),
          blockList(cfg.stack, "pilha vazia"),
        ),
        el("div", { class: "rv-lane" },
          el("div", { class: "rv-lane-label" }, "Ambiente (mais recente primeiro)"),
          blockList(cfg.env, "ambiente vazio"),
        ),
      ),
    );
  };

  const cards = [renderStateCard(0, "início", m.start.next, m.start, true)];
  m.rows.forEach((r, k) => cards.push(renderStateCard(k + 1, r.rule, r.instr, r.config, false)));

  return el("div", { class: "rv-machine-blocks" },
    summary,
    el("div", { class: "rv-machine-stream" }, ...cards),
    m.truncated ? el("p", { class: "rv-muted" }, `… (mostrando os ${m.rows.length} primeiros passos de ${m.steps})`) : "",
  );
}

// -----------------------------------------------------------------------------
// Abas
// -----------------------------------------------------------------------------

const TABS = [
  ["small", "Small-step", (r, ctx) => stepper(r.small, { ...ctx, bindings: r.bindings, tokens: r.tokens })],
  ["type", "Tipo", (r, ctx) => r.type.ok
    ? el("div", {}, math(el("div"), r.type.type), tree(r.type.tree, ctx.onRuleClick))
    : el("pre", { class: "rv-error" }, r.type.rendered ?? r.type.error)],
  ["big", "Big-step", (r, ctx) => r.big.ok
    ? el("div", {}, math(el("div"), r.big.value), r.big.store ? el("div", { class: "rv-muted" }, `μ = {${r.big.store}}`) : "", tree(r.big.tree, ctx.onRuleClick))
    : el("pre", { class: "rv-error" }, r.big.rendered ?? r.big.error)],
  ["machine", "Máquina", (r, ctx) => r.machine.ok
    ? machineBlocks(r.machine, ctx)
    : el("pre", { class: "rv-error" }, r.machine.rendered ?? r.machine.error)],
  ["term", "Termo / AST", (r) => {
    const termCode = highlighted(r.term.text, null, "rv-mark", r.tokens);
    const bMaps = buildBindingMaps(r.bindings);
    const ref = { current: null };
    const ul = r.ast ? el("ul", { class: "rv-ast" }, astTree(r.ast, termCode, [], bMaps, ref)) : "";
    if (ul) ref.current = ul;
    return el("div", {},
      el("div", { class: "rv-state-text" }, termCode),
      math(el("div"), r.term),
      ul,
      bindingsPanel(r.bindings) ?? "",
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

export function renderReport(container, report, { tab, onRuleClick, onIncreaseFuel, onSwitchNotation, rawElement } = {}) {
  container.replaceChildren();
  if (!report.ok) {
    const d = report.diagnostic;
    container.append(el("pre", { class: "rv-error" }, d.rendered ?? d.message));
    return;
  }

  const famHdr = familyHeader(report, onSwitchNotation);
  if (famHdr) container.append(famHdr);

  const ctx = { onRuleClick, onIncreaseFuel, onSwitchNotation };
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
export function colorize(text, tokens) {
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
