#[derive(Debug, Clone, PartialEq)]
pub enum Tok {
    Ident(String),
    Str(String),
    Sym(String),
}

#[derive(Debug, Clone)]
pub struct Token {
    pub tok: Tok,
    pub line: usize,
}

impl Tok {
    pub fn text(&self) -> &str {
        match self {
            Tok::Ident(s) | Tok::Str(s) | Tok::Sym(s) => s,
        }
    }
    pub fn is_sym(&self, s: &str) -> bool {
        matches!(self, Tok::Sym(x) if x == s)
    }
    pub fn is_ident(&self, s: &str) -> bool {
        matches!(self, Tok::Ident(x) if x == s)
    }
}

pub fn lex(src: &str) -> Result<Vec<Token>, String> {
    let cs: Vec<char> = src.chars().collect();
    let (mut i, mut line) = (0usize, 1usize);
    let mut out = Vec::new();
    while i < cs.len() {
        let c = cs[i];
        if c == '\n' {
            line += 1;
            i += 1;
        } else if c.is_whitespace() {
            i += 1;
        } else if c == '/' && cs.get(i + 1) == Some(&'/') {
            while i < cs.len() && cs[i] != '\n' {
                i += 1;
            }
        } else if c.is_alphanumeric() || c == '_' {
            let s = i;
            while i < cs.len() && (cs[i].is_alphanumeric() || cs[i] == '_' || cs[i] == '\'') {
                i += 1;
            }
            out.push(Token { tok: Tok::Ident(cs[s..i].iter().collect()), line });
        } else if c == '"' {
            i += 1;
            let s = i;
            while i < cs.len() && cs[i] != '"' {
                if cs[i] == '\n' {
                    line += 1;
                }
                i += 1;
            }
            if i >= cs.len() {
                return Err(format!("line {line}: unterminated string"));
            }
            out.push(Token { tok: Tok::Str(cs[s..i].iter().collect()), line });
            i += 1;
        } else {
            let rest: String = cs[i..cs.len().min(i + 3)].iter().collect();
            let multi = ["::=", "|-", "->", "=>", "=="].into_iter().find(|s| rest.starts_with(s));
            if let Some(s) = multi {
                out.push(Token { tok: Tok::Sym(s.to_string()), line });
                i += s.chars().count();
            } else if "{}()[]:;,=|-".contains(c) {
                out.push(Token { tok: Tok::Sym(c.to_string()), line });
                i += 1;
            } else {
                return Err(format!("line {line}: unexpected character `{c}`"));
            }
        }
    }
    Ok(out)
}
