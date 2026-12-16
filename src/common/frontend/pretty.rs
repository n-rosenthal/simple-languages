//! Pretty-printer genérico baseado em documentos com quebra por largura máxima
//! (algoritmo de Wadler / Lindig).

use std::fmt;

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Doc {
    Nil,
    Text(String),
    Line { alt: &'static str },
    Nest(usize, Box<Doc>),
    Concat(Box<Doc>, Box<Doc>),
    Group(Box<Doc>),
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum Mode {
    Flat,
    Break,
}

pub fn nil() -> Doc {
    Doc::Nil
}

pub fn text(s: impl Into<String>) -> Doc {
    let s = s.into();
    if s.is_empty() {
        Doc::Nil
    } else {
        Doc::Text(s)
    }
}

/// Quebra suave: espaço simples em modo compacto (`Flat`) ou nova linha em modo quebrado (`Break`).
pub fn line() -> Doc {
    Doc::Line { alt: " " }
}

/// Quebra opcional: vazio em modo compacto (`Flat`) ou nova linha em modo quebrado (`Break`).
pub fn softline() -> Doc {
    Doc::Line { alt: "" }
}

/// Quebra de linha obrigatória, mesmo dentro de `group`.
pub fn hardline() -> Doc {
    Doc::Line { alt: "\n" }
}

pub fn concat(docs: impl IntoIterator<Item = Doc>) -> Doc {
    docs.into_iter().fold(Doc::Nil, |acc, d| acc.append(d))
}

pub fn join(sep: Doc, docs: impl IntoIterator<Item = Doc>) -> Doc {
    let mut iter = docs.into_iter();
    let Some(first) = iter.next() else {
        return Doc::Nil;
    };
    iter.fold(first, |acc, d| acc.append(sep.clone()).append(d))
}

pub fn parens(doc: Doc) -> Doc {
    text("(").append(doc).append(text(")"))
}

pub fn brackets(doc: Doc) -> Doc {
    text("[").append(doc).append(text("]"))
}

impl Doc {
    pub fn append(self, other: Doc) -> Doc {
        match (self, other) {
            (Doc::Nil, d) | (d, Doc::Nil) => d,
            (a, b) => Doc::Concat(Box::new(a), Box::new(b)),
        }
    }

    pub fn nest(self, indent: usize) -> Doc {
        match self {
            Doc::Nil => Doc::Nil,
            d => Doc::Nest(indent, Box::new(d)),
        }
    }

    pub fn group(self) -> Doc {
        match self {
            Doc::Nil | Doc::Text(_) => self,
            d => Doc::Group(Box::new(d)),
        }
    }

    /// Renderiza o documento respeitando a largura máxima em colunas (caracteres).
    pub fn render(&self, max_width: usize) -> String {
        let mut out = String::new();
        let mut col = 0usize;
        let mut stack: Vec<(usize, Mode, &Doc)> = vec![(0, Mode::Break, self)];

        while let Some((indent, mode, doc)) = stack.pop() {
            match doc {
                Doc::Nil => {}
                Doc::Text(s) => {
                    out.push_str(s);
                    col += s.chars().count();
                }
                Doc::Line { alt } => {
                    if mode == Mode::Flat && *alt != "\n" {
                        out.push_str(alt);
                        col += alt.chars().count();
                    } else {
                        out.push('\n');
                        for _ in 0..indent {
                            out.push(' ');
                        }
                        col = indent;
                    }
                }
                Doc::Nest(n, inner) => {
                    stack.push((indent + n, mode, inner));
                }
                Doc::Concat(a, b) => {
                    stack.push((indent, mode, b));
                    stack.push((indent, mode, a));
                }
                Doc::Group(inner) => {
                    let rem = max_width.saturating_sub(col);
                    let next_mode = if fits(rem, &stack, indent, inner) {
                        Mode::Flat
                    } else {
                        Mode::Break
                    };
                    stack.push((indent, next_mode, inner));
                }
            }
        }

        out
    }
}

fn fits(mut rem: usize, rest: &[(usize, Mode, &Doc)], indent: usize, doc: &Doc) -> bool {
    let mut probe: Vec<(usize, Mode, &Doc)> = vec![(indent, Mode::Flat, doc)];
    let mut rest_idx = rest.len();

    while let Some((ind, mode, d)) = probe.pop().or_else(|| {
        if rest_idx > 0 {
            rest_idx -= 1;
            Some(rest[rest_idx])
        } else {
            None
        }
    }) {
        match d {
            Doc::Nil => {}
            Doc::Text(s) => {
                let len = s.chars().count();
                if len > rem {
                    return false;
                }
                rem -= len;
            }
            Doc::Line { alt } => {
                if mode == Mode::Flat && *alt != "\n" {
                    let len = alt.chars().count();
                    if len > rem {
                        return false;
                    }
                    rem -= len;
                } else {
                    return true;
                }
            }
            Doc::Nest(n, inner) => probe.push((ind + n, mode, inner)),
            Doc::Concat(a, b) => {
                probe.push((ind, mode, b));
                probe.push((ind, mode, a));
            }
            Doc::Group(inner) => probe.push((ind, Mode::Flat, inner)),
        }
    }

    true
}

impl fmt::Display for Doc {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str(&self.render(80))
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn group_stays_flat_when_it_fits() {
        let doc = text("if")
            .append(line())
            .append(text("true"))
            .append(line())
            .append(text("then 0 else 1"))
            .group();
        assert_eq!(doc.render(40), "if true then 0 else 1");
    }

    #[test]
    fn group_breaks_and_indents_when_exceeding_width() {
        let doc = text("if true")
            .append(line().append(text("then 0")).nest(2))
            .append(line().append(text("else 1")).nest(2))
            .group();
        assert_eq!(doc.render(12), "if true\n  then 0\n  else 1");
    }
}
