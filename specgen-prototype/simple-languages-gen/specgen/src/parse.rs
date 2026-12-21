use crate::ast::*;
use crate::lexer::{lex, Tok, Token};

struct P<'a> {
    toks: Vec<Token>,
    i: usize,
    loader: &'a dyn Fn(&str) -> Option<String>,
}

type R<T> = Result<T, String>;

pub fn parse_fragment(src: &str) -> R<Fragment> {
    parse_fragment_with(src, &|_| None)
}

/// `loader` resolves `requires Name;` to the source of `Name.spec`.
pub fn parse_fragment_with(src: &str, loader: &dyn Fn(&str) -> Option<String>) -> R<Fragment> {
    let toks = lex(src)?;
    let mut p = P { toks, i: 0, loader };
    p.fragment()
}

/// Joins tokens as written: `right`,`-`,`open` -> "right-open"; `level`,`0` -> "level 0".
fn join_words(toks: &[Token]) -> String {
    let mut s = String::new();
    for (k, t) in toks.iter().enumerate() {
        let txt = t.tok.text();
        let glue = txt == "-" || (k > 0 && toks[k - 1].tok.is_sym("-"));
        if k > 0 && !glue {
            s.push(' ');
        }
        s.push_str(txt);
    }
    s
}

fn split_top(toks: &[Token], sep: &str) -> Vec<Vec<Token>> {
    let (mut out, mut cur, mut depth) = (Vec::new(), Vec::new(), 0i32);
    for t in toks {
        if t.tok.is_sym("(") || t.tok.is_sym("[") {
            depth += 1;
        }
        if t.tok.is_sym(")") || t.tok.is_sym("]") {
            depth -= 1;
        }
        if depth == 0 && t.tok.is_sym(sep) {
            out.push(std::mem::take(&mut cur));
        } else {
            cur.push(t.clone());
        }
    }
    if !cur.is_empty() {
        out.push(cur);
    }
    out
}

impl<'a> P<'a> {
    fn line(&self) -> usize {
        self.toks.get(self.i).or(self.toks.last()).map(|t| t.line).unwrap_or(0)
    }
    fn err<T>(&self, msg: impl AsRef<str>) -> R<T> {
        Err(format!("line {}: {}", self.line(), msg.as_ref()))
    }
    fn peek(&self) -> Option<&Tok> {
        self.toks.get(self.i).map(|t| &t.tok)
    }
    fn next(&mut self) -> R<Tok> {
        match self.toks.get(self.i) {
            Some(t) => {
                self.i += 1;
                Ok(t.tok.clone())
            }
            None => Err("unexpected end of file".into()),
        }
    }
    fn ident(&mut self) -> R<String> {
        match self.next()? {
            Tok::Ident(s) => Ok(s),
            t => {
                self.i -= 1;
                self.err(format!("expected identifier, found `{}`", t.text()))
            }
        }
    }
    fn string(&mut self) -> R<String> {
        match self.next()? {
            Tok::Str(s) => Ok(s),
            t => {
                self.i -= 1;
                self.err(format!("expected string, found `{}`", t.text()))
            }
        }
    }
    fn sym(&mut self, s: &str) -> R<()> {
        let t = self.next()?;
        if t.is_sym(s) {
            Ok(())
        } else {
            self.i -= 1;
            self.err(format!("expected `{s}`, found `{}`", t.text()))
        }
    }
    fn kw(&mut self, s: &str) -> R<()> {
        let t = self.next()?;
        if t.is_ident(s) {
            Ok(())
        } else {
            self.i -= 1;
            self.err(format!("expected `{s}`, found `{}`", t.text()))
        }
    }
    fn eat_sym(&mut self, s: &str) -> bool {
        if self.peek().map_or(false, |t| t.is_sym(s)) {
            self.i += 1;
            true
        } else {
            false
        }
    }
    /// Tokens up to (not including) the next top-level `;`; consumes the `;`.
    fn until_semi(&mut self) -> R<Vec<Token>> {
        let mut out = Vec::new();
        loop {
            match self.toks.get(self.i) {
                None => return self.err("missing `;`"),
                Some(t) if t.tok.is_sym(";") => {
                    self.i += 1;
                    return Ok(out);
                }
                Some(t) => {
                    out.push(t.clone());
                    self.i += 1;
                }
            }
        }
    }
    fn sort(&self, name: &str) -> R<Sort> {
        match name {
            "Term" => Ok(Sort::Term),
            "Type" => Ok(Sort::Type),
            _ => self.err(format!("unknown sort `{name}`")),
        }
    }

    fn fragment(&mut self) -> R<Fragment> {
        let mut f = Fragment::default();
        self.kw("fragment")?;
        f.name = self.ident()?;
        self.kw("over")?;
        f.over = self.ident()?;
        if self.eat_sym("[") {
            let mut body = Vec::new();
            while !self.peek().map_or(true, |t| t.is_sym("]")) {
                body.push(self.toks[self.i].clone());
                self.i += 1;
            }
            self.sym("]")?;
            for part in split_top(&body, ",") {
                let key = part[0].tok.text().to_string();
                f.attrs.push((key, join_words(&part[1..])));
            }
        }
        self.kw("is")?;
        loop {
            let head = self.ident()?;
            match head.as_str() {
                "end" => break,
                "requires" => {
                    let name = self.ident()?;
                    self.sym(";")?;
                    let src = (self.loader)(&name).ok_or(format!("line {}: cannot find fragment `{name}`", self.line()))?;
                    let imported = parse_fragment_with(&src, self.loader)?;
                    f.imports.push(imported);
                }
                "class" => self.class_decl(&mut f)?,
                "extends" => {
                    for t in self.until_semi()? {
                        f.extends.push(t.tok.text().to_string());
                    }
                }
                "keyword" => {
                    for t in self.until_semi()? {
                        f.keywords.push(t.tok.text().to_string());
                    }
                }
                "var" => self.var_decl(&mut f)?,
                "syntax" => self.syntax_block(&mut f)?,
                "judgment" => self.judgment(&mut f)?,
                "rule" => self.rule(&mut f)?,
                "hook" => self.hook(&mut f)?,
                "example" => self.example(&mut f)?,
                "law" => {
                    f.laws.push(self.ident()?);
                    self.sym(";")?;
                }
                other => return self.err(format!("unexpected `{other}`")),
            }
        }
        Ok(f)
    }

    fn var_decl(&mut self, f: &mut Fragment) -> R<()> {
        let mut names = vec![self.ident()?];
        while self.eat_sym(",") {
            names.push(self.ident()?);
        }
        self.sym(":")?;
        let s = self.ident()?;
        let sort = self.sort(&s)?;
        let (mut value, mut class) = (false, None);
        if self.eat_sym("[") {
            match self.ident()?.as_str() {
                "value" => value = true,
                "class" => class = Some(self.ident()?),
                other => return self.err(format!("unknown variable attribute `{other}`")),
            }
            self.sym("]")?;
        }
        self.sym(";")?;
        f.vars.push(VarDecl { names, sort, value, class });
        Ok(())
    }

    fn class_decl(&mut self, f: &mut Fragment) -> R<()> {
        let name = self.ident()?;
        self.sym("::=")?;
        let mut members = Vec::new();
        loop {
            let ctor = self.ident()?;
            let mut arg = None;
            if self.eat_sym("(") {
                arg = Some(self.ident()?);
                self.sym(")")?;
            }
            members.push((ctor, arg));
            if !self.eat_sym("|") {
                break;
            }
        }
        let mut value = false;
        if self.eat_sym("[") {
            self.kw("value")?;
            self.sym("]")?;
            value = true;
        }
        self.sym(";")?;
        f.classes.push(Class { name, members, value });
        Ok(())
    }

    fn syntax_block(&mut self, f: &mut Fragment) -> R<()> {
        let s = self.ident()?;
        let sort = self.sort(&s)?;
        self.sym("{")?;
        while !self.eat_sym("}") {
            let line = self.line();
            let ctor = self.ident()?;
            let mut params = Vec::new();
            if self.eat_sym("(") {
                params.push(self.ident()?);
                while self.eat_sym(",") {
                    params.push(self.ident()?);
                }
                self.sym(")")?;
            }
            self.sym("::=")?;
            let mut items = Vec::new();
            loop {
                match self.peek() {
                    Some(Tok::Str(_)) => items.push(Item::Tok(self.string()?)),
                    Some(Tok::Ident(_)) => {
                        let h = self.ident()?;
                        if !params.contains(&h) {
                            return self.err(format!("`{h}` is not a parameter of `{ctor}`"));
                        }
                        items.push(Item::Hole(h));
                    }
                    _ => break,
                }
            }
            let mut attrs = Vec::new();
            if self.eat_sym("[") {
                let mut body = Vec::new();
                while !self.peek().map_or(true, |t| t.is_sym("]")) {
                    body.push(self.toks[self.i].clone());
                    self.i += 1;
                }
                self.sym("]")?;
                attrs = split_top(&body, ",").iter().map(|a| join_words(a)).collect();
            }
            self.sym(";")?;
            let holes = items.iter().filter(|i| matches!(i, Item::Hole(_))).count();
            if holes != params.len() {
                return Err(format!("line {line}: `{ctor}` must use each parameter exactly once"));
            }
            f.prods.push(Production { sort, ctor, params, items, attrs, line });
        }
        Ok(())
    }

    fn judgment(&mut self, f: &mut Fragment) -> R<()> {
        let name = self.ident()?;
        self.sym(":")?;
        let mut shape = Vec::new();
        while !self.peek().map_or(true, |t| t.is_ident("render")) {
            shape.push(self.toks[self.i].clone());
            self.i += 1;
        }
        self.kw("render")?;
        let render = self.string()?;
        self.sym(";")?;
        let kind = if shape.iter().any(|t| t.tok.is_sym("->")) {
            JKind::Step
        } else if shape.iter().any(|t| t.tok.is_sym("=>")) {
            JKind::Eval
        } else if shape.iter().any(|t| t.tok.is_sym("|-")) {
            JKind::Typing
        } else {
            return self.err("judgment shape needs `->`, `=>` or `|-`");
        };
        let placeholders = shape
            .iter()
            .filter_map(|t| if let Tok::Ident(s) = &t.tok { Some(s.clone()) } else { None })
            .collect();
        f.judgments.push(Judgment { name, kind, placeholders, render });
        Ok(())
    }

    fn rule(&mut self, f: &mut Fragment) -> R<()> {
        let line = self.line();
        let mut name = self.ident()?;
        while self.eat_sym("-") {
            name.push('-');
            name.push_str(&self.ident()?);
        }
        self.sym(":")?;
        let body = self.until_semi()?;
        let pos = |kw: &str| body.iter().position(|t| t.tok.is_ident(kw));
        let infer = pos("infer").ok_or(format!("line {line}: rule `{name}` has no `infer`"))?;
        let from = pos("from");
        let wher = pos("where");
        let mut premises = Vec::new();
        if let Some(fi) = from {
            let end = wher.unwrap_or(infer);
            for part in split_top(&body[fi + 1..end], ",") {
                premises.push(self.premise(f, &part, line)?);
            }
        }
        let mut wheres = Vec::new();
        if let Some(wi) = wher {
            for part in split_top(&body[wi + 1..infer], ",") {
                // VAR = hook ( a , b )
                let id = |k: usize| part.get(k).map(|t| t.tok.text().to_string());
                if part.len() < 5 || !part[1].tok.is_sym("=") || !part[3].tok.is_sym("(") {
                    return Err(format!("line {line}: malformed `where` in `{name}`"));
                }
                let args = split_top(&part[4..part.len() - 1], ",")
                    .iter()
                    .map(|a| a[0].tok.text().to_string())
                    .collect();
                wheres.push(Where { var: id(0).unwrap(), hook: id(2).unwrap(), args });
            }
        }
        let conclusion = self.premise(f, &body[infer + 1..], line)?;
        f.rules.push(Rule { name, premises, wheres, conclusion, line });
        Ok(())
    }

    fn premise(&self, f: &Fragment, toks: &[Token], line: usize) -> R<Premise> {
        let e = |m: String| format!("line {line}: {m}");
        let op = toks
            .iter()
            .position(|t| t.tok.is_sym("->") || t.tok.is_sym("=>") || t.tok.is_sym("|-"))
            .ok_or(e("premise has no judgment operator".into()))?;
        let kind = match toks[op].tok.text() {
            "->" => JKind::Step,
            "=>" => JKind::Eval,
            _ => JKind::Typing,
        };
        if f.judgment(kind).is_none() {
            return Err(e("judgment of this kind is not declared".into()));
        }
        let (lhs, rhs) = if kind == JKind::Typing {
            // G |- term : Type
            let ctx = f.judgment(kind).unwrap().placeholders[0].clone();
            if op != 1 || !toks[0].tok.is_ident(&ctx) {
                return Err(e(format!("typing premises must start with the context `{ctx}`")));
            }
            let colon = toks.iter().position(|t| t.tok.is_sym(":")).ok_or(e("typing premise needs `:`".into()))?;
            (&toks[op + 1..colon], &toks[colon + 1..])
        } else {
            (&toks[..op], &toks[op + 1..])
        };
        let rhs_sort = if kind == JKind::Typing { Sort::Type } else { Sort::Term };
        Ok(Premise {
            kind,
            lhs: parse_pat_all(f, Sort::Term, lhs, line)?,
            rhs: parse_pat_all(f, rhs_sort, rhs, line)?,
        })
    }

    fn hook(&mut self, f: &mut Fragment) -> R<()> {
        let name = self.ident()?;
        self.sym("(")?;
        let mut params = Vec::new();
        loop {
            let n = self.ident()?;
            self.sym(":")?;
            let s = self.ident()?;
            params.push((n, s));
            if !self.eat_sym(",") {
                break;
            }
        }
        self.sym(")")?;
        while !self.peek().map_or(true, |t| t.is_ident("default")) {
            self.i += 1;
        }
        self.kw("default")?;
        let default = self.ident()?;
        self.sym(";")?;
        f.hooks.push(Hook { name, params, default });
        Ok(())
    }

    fn example(&mut self, f: &mut Fragment) -> R<()> {
        let src = self.string()?;
        let k = self.ident()?;
        let (kind, expect) = match k.as_str() {
            "step" => {
                self.sym("=>")?;
                (ExKind::Step, self.string()?)
            }
            "eval" => {
                if self.eat_sym("-") {
                    self.kw("error")?;
                    (ExKind::EvalError, String::new())
                } else {
                    self.sym("=>")?;
                    (ExKind::Eval, self.string()?)
                }
            }
            "typing" => {
                if self.eat_sym("-") {
                    self.kw("error")?;
                    (ExKind::TypingError, String::new())
                } else {
                    self.sym(":")?;
                    (ExKind::Typing, self.string()?)
                }
            }
            "stuck" => (ExKind::Stuck, String::new()),
            "parse" => {
                self.sym("-")?;
                self.kw("error")?;
                (ExKind::ParseError, String::new())
            }
            other => return self.err(format!("unknown example kind `{other}`")),
        };
        self.sym(";")?;
        f.examples.push(Example { src, kind, expect });
        Ok(())
    }
}

fn parse_pat_all(f: &Fragment, sort: Sort, toks: &[Token], line: usize) -> R<Pat> {
    let mut i = 0;
    let p = parse_pat(f, sort, toks, &mut i, line)?;
    if i != toks.len() {
        return Err(format!("line {line}: unexpected `{}` in pattern", toks[i].tok.text()));
    }
    Ok(p)
}

fn parse_pat(f: &Fragment, sort: Sort, toks: &[Token], i: &mut usize, line: usize) -> R<Pat> {
    let name = match toks.get(*i).map(|t| &t.tok) {
        Some(Tok::Ident(n)) => n.clone(),
        Some(t) => return Err(format!("line {line}: unexpected `{}` in pattern", t.text())),
        None => return Err(format!("line {line}: pattern ends too early")),
    };
    if let Some((_, vsort)) = f.var(&name) {
        if vsort != sort {
            return Err(format!("line {line}: variable `{name}` has the wrong sort here"));
        }
        *i += 1;
        return Ok(Pat::Var(name));
    }
    let prod = f
        .scope_prods(sort)
        .into_iter()
        .find(|p| matches!(p.items.first(), Some(Item::Tok(s)) if *s == name))
        .ok_or(format!("line {line}: unknown construct or undeclared variable `{name}`"))?;
    let mut args = Vec::new();
    for item in &prod.items {
        match item {
            Item::Tok(s) => match toks.get(*i).map(|t| &t.tok) {
                Some(Tok::Ident(n)) if n == s => *i += 1,
                _ => return Err(format!("line {line}: expected `{s}` in `{}` pattern", prod.ctor)),
            },
            Item::Hole(_) => args.push(parse_pat(f, sort, toks, i, line)?),
        }
    }
    Ok(Pat::Con(prod.ctor.clone(), args))
}
