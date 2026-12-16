// Desafios verificáveis para o loop de progressão / idle game no painel lateral.

export const DEFAULT_CHALLENGES = [
  {
    id: "id-combinator",
    title: "Identidade Pura",
    language: "lambda",
    goal: "Escreva uma função identidade fechada (ex.: \\x. x) que reduza em 0 passos.",
    sample: "\\x. x",
    check(report) {
      return Boolean(report && report.ok && report.small && report.small.outcome === "final");
    },
  },
  {
    id: "binding-chain",
    title: "Cadeia de Ligadores",
    language: "lambda",
    goal: "Escreva um termo com pelo menos 2 ligadores aninhados e ocorrências ligadas.",
    sample: "\\x. \\y. x y",
    check(report) {
      return Boolean(report && report.ok && Array.isArray(report.bindings) && report.bindings.length >= 2);
    },
  },
  {
    id: "fuel-budget",
    title: "Orçamento de Fuel",
    language: "lambda",
    goal: "Reduza uma aplicação até forma final dentro de poucos passos (ex.: (\\x. x) (\\y. y)).",
    sample: "(\\x. x) (\\y. y)",
    check(report) {
      return Boolean(
        report &&
        report.ok &&
        report.small &&
        report.small.outcome === "final" &&
        Array.isArray(report.small.steps) &&
        report.small.steps.length <= 2
      );
    },
  },
];

export function renderChallenges(container, report, { onSelectSample } = {}) {
  container.replaceChildren();
  const list = document.createElement("div");
  list.className = "rv-challenges";

  for (const ch of DEFAULT_CHALLENGES) {
    const passed = ch.check(report);
    const card = document.createElement("div");
    card.className = passed ? "rv-challenge-card rv-challenge-ok" : "rv-challenge-card";

    const head = document.createElement("div");
    head.className = "rv-challenge-head";
    head.textContent = `${passed ? "✓" : "○"} ${ch.title} (${ch.language})`;

    const desc = document.createElement("p");
    desc.textContent = ch.goal;

    const btn = document.createElement("button");
    btn.type = "button";
    btn.textContent = `Carregar exemplo: ${ch.sample}`;
    btn.addEventListener("click", () => onSelectSample?.(ch.language, ch.sample));

    card.append(head, desc, btn);
    list.append(card);
  }

  container.append(list);
}
