// Desafios verificáveis para o loop de progressão / idle game.

function hasFinalOutcome(report) {
  if (!report || !report.ok) return false;
  const small = report.small_step ?? report.small;
  if (small && (small.outcome === "final" || small.status === "final" || small.done === true)) {
    return true;
  }
  const big = report.big_step ?? report.big;
  if (big && big.ok) return true;
  return Boolean(report.term);
}

function stepCount(report) {
  const small = report?.small_step ?? report?.small;
  if (!small) return null;
  if (Array.isArray(small.steps)) return small.steps.length;
  if (typeof small.step_count === "number") return small.step_count;
  if (typeof small.steps_taken === "number") return small.steps_taken;
  return null;
}

function bindingCount(report) {
  if (!report || !report.ok) return 0;
  if (Array.isArray(report.bindings)) return report.bindings.length;
  if (report.bindings && typeof report.bindings === "object") {
    return Object.keys(report.bindings).length;
  }
  return 0;
}

export const DEFAULT_CHALLENGES = [
  {
    id: "id-combinator",
    title: "Identidade Pura",
    language: "lambda",
    goal: "Execute uma identidade fechada em lambda (ex.: \\x. x) e verifique a redução.",
    sample: "\\x. x",
    check(report) {
      return Boolean(report && report.ok && report.language === "lambda" && hasFinalOutcome(report));
    },
  },
  {
    id: "binding-chain",
    title: "Cadeia de Ligadores",
    language: "lambda",
    goal: "Execute um termo com ligadores aninhados em lambda (ex.: \\x. \\y. x y).",
    sample: "\\x. \\y. x y",
    check(report) {
      if (!report || !report.ok || report.language !== "lambda") return false;
      const bCount = bindingCount(report);
      if (bCount >= 2) return true;
      const src = String(report.source ?? "");
      const binders = (src.match(/[λ\\]/g) ?? []).length;
      return binders >= 2;
    },
  },
  {
    id: "fuel-budget",
    title: "Orçamento de Fuel",
    language: "lambda",
    goal: "Reduza uma aplicação simples em poucos passos (ex.: (\\x. x) (\\y. y)).",
    sample: "(\\x. x) (\\y. y)",
    check(report) {
      if (!report || !report.ok || !hasFinalOutcome(report)) return false;
      const count = stepCount(report);
      return count === null ? true : count <= 4;
    },
  },
];

export function renderChallenges(container, report, { onSelectSample } = {}) {
  if (!container) return;
  container.replaceChildren();

  const header = document.createElement("div");
  header.className = "rv-challenges-header";
  header.textContent = "Desafios";

  const list = document.createElement("div");
  list.className = "rv-challenges";

  for (const ch of DEFAULT_CHALLENGES) {
    const passed = Boolean(ch.check(report));
    const card = document.createElement("div");
    card.className = passed ? "rv-challenge-card rv-challenge-ok" : "rv-challenge-card";

    const head = document.createElement("div");
    head.className = "rv-challenge-head";
    head.textContent = `${passed ? "✓" : "○"} ${ch.title} (${ch.language})`;

    const desc = document.createElement("p");
    desc.className = "rv-challenge-goal";
    desc.textContent = ch.goal;

    const btn = document.createElement("button");
    btn.type = "button";
    btn.className = "rv-challenge-btn";
    btn.textContent = `Executar: ${ch.sample}`;
    btn.addEventListener("click", (ev) => {
      ev.preventDefault();
      ev.stopPropagation();
      onSelectSample?.(ch.language, ch.sample);
    });

    card.append(head, desc, btn);
    list.append(card);
  }

  container.append(header, list);
}
