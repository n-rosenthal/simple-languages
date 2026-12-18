import init, { languages } from "./pkg/simple_languages_web.js";
import { bindThemeButton } from "./shell-extras.js";

const FAMILY_META = {
  arith: {
    title: "Aritmética e Booleanos",
    desc: "Expressões aritméticas e condicionais (TAPL caps. 3 e 8), com variantes de inteiros, naturais de Peano, extensões e ordens de avaliação.",
    sample: "if 1 < 2 then 10 else 20",
  },
  lambda: {
    title: "Cálculo Lambda Não Tipado",
    desc: "Funções puras, substituição sem captura, numerais/booleanos de Church e múltiplas estratégias de redução (CBV, CBN, normal).",
    sample: "(\\x. x) (\\y. y)",
  },
  nameless_terms: {
    title: "Termos Sem Nomes (De Bruijn)",
    desc: "Representação por índices de De Bruijn (TAPL cap. 6), com conversão bidirecional nomes ↔ De Bruijn.",
    sample: "λ. 0",
  },
  stlc: {
    title: "Cálculo Lambda Simplesmente Tipado",
    desc: "Sistema de tipos com Bool e funções (TAPL caps. 9–10), verificação estática e extensões (let, unit, pares, registros, variantes, ref e try/catch).",
    sample: "(\\b:Bool. if b then false else true) true",
  },
};

function familyOf(langName) {
  if (langName.startsWith("arith")) return "arith";
  if (langName.startsWith("lambda")) return "lambda";
  if (langName.startsWith("nameless")) return "nameless_terms";
  if (langName.startsWith("stlc")) return "stlc";
  return langName;
}

function renderFamilies(langs) {
  const grid = document.getElementById("families-grid");
  if (!grid) return;
  grid.replaceChildren();

  const grouped = new Map();
  for (const name of langs) {
    const fam = familyOf(name);
    if (!grouped.has(fam)) grouped.set(fam, []);
    grouped.get(fam).push(name);
  }

  for (const [famId, variants] of grouped.entries()) {
    const meta = FAMILY_META[famId] || {
      title: famId,
      desc: "Variante registrada no motor Rust/WebAssembly.",
      sample: "",
    };

    const card = document.createElement("article");
    card.className = "family-card";

    const h3 = document.createElement("h3");
    h3.textContent = meta.title;

    const p = document.createElement("p");
    p.textContent = meta.desc;

    const links = document.createElement("div");
    links.className = "variant-links";
    for (const v of variants) {
      const a = document.createElement("a");
      a.className = "variant-chip";
      const params = new URLSearchParams({ lang: v });
      if (meta.sample && (v === famId || v === variants[0])) {
        params.set("q", meta.sample);
      }
      a.href = `./playground.html?${params.toString()}`;
      a.textContent = v;
      links.append(a);
    }

    card.append(h3, p, links);
    grid.append(card);
  }
}

async function boot() {
  bindThemeButton(document.getElementById("theme-toggle"));
  try {
    await init();
    renderFamilies(languages());
  } catch (err) {
    const grid = document.getElementById("families-grid");
    if (grid) {
      grid.textContent = `Não foi possível carregar o módulo Wasm: ${err}`;
    }
  }
}

boot();
