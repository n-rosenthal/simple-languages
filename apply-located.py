#!/usr/bin/env python3
"""Duas edições pequenas nos SEUS arquivos de common/ (idempotentes).

    python3 apply-located.py /caminho/do/projeto [--dry]

Acrescenta o gancho `error_path` (padrão: None) aos traits `BigStep` e `Compile`.
Se a âncora não existir no seu arquivo, imprime MANUAL e o texto a acrescentar.
"""
import sys
from pathlib import Path

EDITS = [
    (
        "src/common/semantics/big_step.rs",
        "    /// Só o valor, descartando a derivação.\n    fn value_of(",
        """    /// Onde (caminho de filhos, como em `Outline`) está o subtermo culpado
    /// pelo erro de avaliação de `term`; `None` se a linguagem não localiza
    /// erros ou se avaliar tem sucesso. Quando a falha acontece dentro de um
    /// corpo já instanciado (que não existe no texto), o culpado é a
    /// aplicação que o instanciou.
    fn error_path(_term: &Self::Term) -> Option<Vec<usize>> {
        None
    }

""",
        "before",
    ),
    (
        "src/common/machine/machine_language.rs",
        "    fn compile(term: &Self::Source) -> Result<Program, Self::Error>;\n",
        """
    /// Onde (caminho de filhos, como em `Outline`) está o subtermo culpado
    /// pelo erro de compilação de `term`; `None` se a linguagem não localiza
    /// erros ou se compilar tem sucesso.
    fn error_path(_term: &Self::Source) -> Option<Vec<usize>> {
        None
    }
""",
        "after",
    ),
]


def main():
    args = [a for a in sys.argv[1:] if not a.startswith("--")]
    dry = "--dry" in sys.argv
    if len(args) != 1:
        sys.exit(__doc__)
    root = Path(args[0])
    status = 0
    for rel, anchor, text, where in EDITS:
        path = root / rel
        if not path.exists():
            print(f"FALTA     {rel}")
            status = 1
            continue
        src = path.read_text(encoding="utf-8")
        if "fn error_path(" in src:
            print(f"já feita  {rel}")
        elif src.count(anchor) != 1:
            print(f"MANUAL    {rel}: âncora não encontrada ({src.count(anchor)}x). Acrescente ao trait:\n{text}")
            status = 1
        else:
            new = (text + anchor) if where == "before" else (anchor + text)
            if not dry:
                path.write_text(src.replace(anchor, new), encoding="utf-8")
            print(f"{'faria    ' if dry else 'aplicada '} {rel}")
    sys.exit(status)


main()
