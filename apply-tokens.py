#!/usr/bin/env python3
"""Uma edição pequena no SEU src/common/language.rs (idempotente).

    python3 apply-tokens.py /caminho/do/projeto [--dry]

Acrescenta ao trait `Language` o gancho `highlights` (padrão: None), depois de `spans`.
Se a âncora não existir, imprime MANUAL e o texto a acrescentar.
"""
import sys
from pathlib import Path

REL = "src/common/language.rs"
ANCHOR = """    fn spans(_source: &str) -> Option<crate::common::outline::SpanTree> {
        None
    }
"""
TEXT = """
    /// Os trechos de `source` com o seu papel (palavra-chave, operador,
    /// variável...), para a página colorir o texto. O padrão não colore.
    fn highlights(_source: &str) -> Option<Vec<crate::common::outline::Highlight>> {
        None
    }
"""


def main():
    args = [a for a in sys.argv[1:] if not a.startswith("--")]
    dry = "--dry" in sys.argv
    if len(args) != 1:
        sys.exit(__doc__)
    path = Path(args[0]) / REL
    if not path.exists():
        sys.exit(f"FALTA     {REL}")
    src = path.read_text(encoding="utf-8")
    if "fn highlights(" in src:
        print(f"já feita  {REL}")
    elif src.count(ANCHOR) != 1:
        print(f"MANUAL    {REL}: âncora não encontrada ({src.count(ANCHOR)}x). Acrescente ao trait Language:\n{TEXT}")
        sys.exit(1)
    else:
        if not dry:
            path.write_text(src.replace(ANCHOR, ANCHOR + TEXT), encoding="utf-8")
        print(f"{'faria    ' if dry else 'aplicada '} {REL}")


main()
