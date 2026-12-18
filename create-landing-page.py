#!/usr/bin/env python3
from pathlib import Path
import shutil

WWW = Path("web/www")
INDEX = WWW / "index.html"
PLAYGROUND = WWW / "playground.html"

# 1. Move o index.html atual para playground.html (sem sobrescrever se já foi movido)
if INDEX.exists() and not PLAYGROUND.exists():
    shutil.copy2(INDEX, PLAYGROUND)
    print(f"copied {INDEX} -> {PLAYGROUND}")

# 2. Cria web/www/landing.css reusando variáveis de tema de style.css
LANDING_CSS = r"""
.landing-body {
  margin: 0;
  min-height: 100vh;
  display: flex;
  flex-direction: column;
  background: var(--bg, #f6f8fa);
  color: var(--text, #1f2328);
  font-family: system-ui, -apple-system, BlinkMacSystemFont, "Segoe UI", sans-serif;
}

.landing-nav {
  display: flex;
  align-items: center;
  justify-content: space-between;
  padding: 0.9rem clamp(1rem, 4vw, 3rem);
  border-bottom: 1px solid var(--border, #d0d7de);
  background: var(--panel, #ffffff);
  position: sticky;
  top: 0;
  z-index: 10;
}

.landing-brand {
  font-weight: 700;
  font-size: 1.05rem;
  letter-spacing: -0.01em;
}

.landing-brand span {
  font-weight: 400;
  color: var(--muted, #57606a);
}

.landing-nav-actions {
  display: flex;
  align-items: center;
  gap: 0.6rem;
}

.landing-main {
  width: min(1080px, 92vw);
  margin: 0 auto;
  padding: clamp(2.5rem, 6vw, 4.5rem) 0 4rem;
  flex: 1;
}

.hero {
  max-width: 720px;
  margin-bottom: 3.5rem;
}

.hero-kicker {
  display: inline-block;
  font-size: 0.78rem;
  font-weight: 600;
  text-transform: uppercase;
  letter-spacing: 0.06em;
  color: var(--accent, #0969da);
  background: var(--accent-soft, rgba(9, 105, 218, 0.1));
  padding: 0.25rem 0.6rem;
  border-radius: 999px;
  margin-bottom: 1rem;
}

.hero h1 {
  margin: 0 0 0.85rem;
  font-size: clamp(2rem, 5vw, 3.1rem);
  line-height: 1.12;
  letter-spacing: -0.025em;
}

.hero p {
  margin: 0 0 1.6rem;
  font-size: clamp(1rem, 2vw, 1.18rem);
  line-height: 1.55;
  color: var(--muted, #57606a);
}

.hero-actions {
  display: flex;
  flex-wrap: wrap;
  gap: 0.75rem;
}

.btn-link {
  display: inline-flex;
  align-items: center;
  justify-content: center;
  padding: 0.65rem 1.2rem;
  border-radius: 7px;
  font-weight: 600;
  font-size: 0.95rem;
  text-decoration: none;
  border: 1px solid var(--border, #d0d7de);
  color: var(--text, #1f2328);
  background: var(--panel, #ffffff);
  transition: border-color 0.12s, background 0.12s;
}

.btn-link:hover {
  border-color: var(--accent, #0969da);
}

.btn-link.primary {
  background: var(--accent, #0969da);
  border-color: var(--accent, #0969da);
  color: #ffffff;
}

.btn-link.primary:hover {
  filter: brightness(1.06);
}

.section-title {
  margin: 0 0 0.4rem;
  font-size: 1.35rem;
  letter-spacing: -0.015em;
}

.section-subtitle {
  margin: 0 0 1.4rem;
  color: var(--muted, #57606a);
}

.features-grid {
  display: grid;
  grid-template-columns: repeat(auto-fit, minmax(240px, 1fr));
  gap: 1rem;
  margin-bottom: 3.5rem;
}

.feature-card,
.family-card {
  border: 1px solid var(--border, #d0d7de);
  border-radius: 10px;
  padding: 1.15rem 1.25rem;
  background: var(--panel, #ffffff);
}

.feature-card h3,
.family-card h3 {
  margin: 0 0 0.45rem;
  font-size: 1.05rem;
}

.feature-card p,
.family-card p {
  margin: 0;
  font-size: 0.92rem;
  line-height: 1.5;
  color: var(--muted, #57606a);
}

.families-grid {
  display: grid;
  grid-template-columns: repeat(auto-fit, minmax(280px, 1fr));
  gap: 1rem;
}

.family-card {
  display: flex;
  flex-direction: column;
  gap: 0.75rem;
}

.variant-links {
  display: flex;
  flex-wrap: wrap;
  gap: 0.4rem;
  margin-top: auto;
}

.variant-chip {
  font: 12.5px/1.3 ui-monospace, "SFMono-Regular", Menlo, Consolas, monospace;
  text-decoration: none;
  padding: 0.25rem 0.55rem;
  border-radius: 6px;
  border: 1px solid var(--border, #d0d7de);
  background: var(--code, #f0f3f6);
  color: var(--text, #1f2328);
}

.variant-chip:hover {
  border-color: var(--accent, #0969da);
  color: var(--accent, #0969da);
  background: var(--accent-soft, rgba(9, 105, 218, 0.1));
}

.landing-footer {
  border-top: 1px solid var(--border, #d0d7de);
  padding: 1.25rem clamp(1rem, 4vw, 3rem);
  font-size: 0.85rem;
  color: var(--muted, #57606a);
  display: flex;
  justify-content: space-between;
  flex-wrap: wrap;
  gap: 0.5rem;
}
"""
(WWW / "landing.css").write_text(LANDING_CSS.lstrip(), encoding="utf-8")
print("wrote web/www/landing.css")

# 3. Cria web/www/landing.js que lê languages() do Wasm e agrupa por família
LANDING_JS = r"""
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
"""
(WWW / "landing.js").write_text(LANDING_JS.lstrip(), encoding="utf-8")
print("wrote web/www/landing.js")

# 4. Escreve a nova front-page em web/www/index.html
LANDING_HTML = r"""
<!doctype html>
<html lang="pt-BR">
<head>
  <meta charset="utf-8">
  <meta name="viewport" content="width=device-width, initial-scale=1">
  <title>simple-languages — Laboratório Interativo de Linguagens Formais</title>
  <link rel="stylesheet" href="./style.css">
  <link rel="stylesheet" href="./landing.css">
</head>
<body class="landing-body">
  <nav class="landing-nav" aria-label="Navegação principal">
    <div class="landing-brand">simple-languages <span>TAPL</span></div>
    <div class="landing-nav-actions">
      <button id="theme-toggle" type="button">Tema: auto</button>
      <a class="btn-link primary" href="./playground.html">Abrir Playground</a>
    </div>
  </nav>

  <main class="landing-main">
    <section class="hero">
      <span class="hero-kicker">Rust · WebAssembly · Offline-first</span>
      <h1>Explore linguagens formais, passos de redução e árvores de tipos no navegador.</h1>
      <p>
        <strong>simple-languages</strong> reúne interpretadores das linguagens de
        <em>Types and Programming Languages</em> (TAPL), compilados para WebAssembly e
        executados localmente com KaTeX embutido — sem dependências externas.
      </p>
      <div class="hero-actions">
        <a class="btn-link primary" href="./playground.html">Abrir Playground</a>
        <a class="btn-link" href="#familias">Explorar famílias</a>
      </div>
    </section>

    <section aria-labelledby="recursos-titulo">
      <h2 id="recursos-titulo" class="section-title">O que você pode inspecionar</h2>
      <p class="section-subtitle">
        Cada expressão produz uma análise estruturada com visualização sincronizada entre texto, AST e regras formais.
      </p>
      <div class="features-grid">
        <article class="feature-card">
          <h3>Stepper passo a passo</h3>
          <p>Avance e retroceda pela semântica small-step vendo o redex destacado no termo e na árvore sintática.</p>
        </article>
        <article class="feature-card">
          <h3>Derivações e LaTeX</h3>
          <p>Inspecione árvores de tipagem e avaliação big-step renderizadas com KaTeX local e prontas para copiar em LaTeX.</p>
        </article>
        <article class="feature-card">
          <h3>Múltiplas notações e variantes</h3>
          <p>Compare estratégias de avaliação, ordens de redução e notações com nomes vs. índices de De Bruijn.</p>
        </article>
      </div>
    </section>

    <section id="familias" aria-labelledby="familias-titulo">
      <h2 id="familias-titulo" class="section-title">Famílias de linguagens</h2>
      <p class="section-subtitle">
        Escolha uma variante para abrir diretamente no playground com um exemplo carregado.
      </p>
      <div id="families-grid" class="families-grid" aria-live="polite">
        <p class="muted">Carregando linguagens do módulo WebAssembly…</p>
      </div>
    </section>
  </main>

  <footer class="landing-footer">
    <span>simple-languages — Rust + WebAssembly + ES Modules</span>
    <span><a href="./playground.html">Ir direto para o playground</a></span>
  </footer>

  <script type="module" src="./landing.js"></script>
</body>
</html>
"""
INDEX.write_text(LANDING_HTML.lstrip(), encoding="utf-8")
print("wrote web/www/index.html (front-page)")
