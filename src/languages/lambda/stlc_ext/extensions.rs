use std::collections::{BTreeMap, BTreeSet};

use crate::backbone::runtime::language::Example;

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum ExtType {
    Unit,
    Bool,
    Top,
    Bot,
    Arr(Box<ExtType>, Box<ExtType>),
    Prod(Box<ExtType>, Box<ExtType>),
    Record(BTreeMap<String, ExtType>),
    Variant(BTreeMap<String, ExtType>),
    Ref(Box<ExtType>),
}

impl ExtType {
    pub fn is_subtype_of(&self, other: &Self) -> bool {
        if self == other {
            return true;
        }
        match (self, other) {
            (ExtType::Bot, _) => true,
            (_, ExtType::Top) => true,
            (ExtType::Arr(s1, s2), ExtType::Arr(t1, t2)) => {
                t1.is_subtype_of(s1) && s2.is_subtype_of(t2)
            }
            (ExtType::Prod(s1, s2), ExtType::Prod(t1, t2)) => {
                s1.is_subtype_of(t1) && s2.is_subtype_of(t2)
            }
            (ExtType::Record(s_fields), ExtType::Record(t_fields)) => {
                t_fields.iter().all(|(k, t_ty)| {
                    s_fields
                        .get(k)
                        .map(|s_ty| s_ty.is_subtype_of(t_ty))
                        .unwrap_or(false)
                })
            }
            (ExtType::Variant(s_alts), ExtType::Variant(t_alts)) => {
                s_alts.iter().all(|(k, s_ty)| {
                    t_alts
                        .get(k)
                        .map(|t_ty| s_ty.is_subtype_of(t_ty))
                        .unwrap_or(false)
                })
            }
            _ => false,
        }
    }
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum ExtTerm {
    Unit,
    Loc(usize),
    Var(String),
    Let {
        binder: String,
        bound: Box<ExtTerm>,
        body: Box<ExtTerm>,
    },
    Pair(Box<ExtTerm>, Box<ExtTerm>),
    Fst(Box<ExtTerm>),
    Snd(Box<ExtTerm>),
    Record(Vec<(String, ExtTerm)>),
    Proj(Box<ExtTerm>, String),
    Variant {
        label: String,
        payload: Box<ExtTerm>,
        as_type: ExtType,
    },
    Case {
        scrutinee: Box<ExtTerm>,
        branches: Vec<(String, String, ExtTerm)>,
    },
    Ref(Box<ExtTerm>),
    Deref(Box<ExtTerm>),
    Assign(Box<ExtTerm>, Box<ExtTerm>),
    Raise(Box<ExtTerm>),
    TryCatch {
        body: Box<ExtTerm>,
        handler: Box<ExtTerm>,
    },
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct TypeErrorPath {
    pub path: Vec<String>,
    pub message: String,
}

impl TypeErrorPath {
    pub fn new(path: Vec<String>, message: impl Into<String>) -> Self {
        Self {
            path,
            message: message.into(),
        }
    }

    pub fn formatted(&self) -> String {
        if self.path.is_empty() {
            self.message.clone()
        } else {
            format!("[{}] {}", self.path.join("."), self.message)
        }
    }
}

fn push_step(path: &mut Vec<String>, step: impl Into<String>) -> Vec<String> {
    let mut next = path.clone();
    next.push(step.into());
    next
}

pub fn type_check_ext(
    term: &ExtTerm,
    ctx: &BTreeMap<String, ExtType>,
    mut path: Vec<String>,
) -> Result<ExtType, TypeErrorPath> {
    match term {
        ExtTerm::Unit => Ok(ExtType::Unit),
        ExtTerm::Loc(_) => Ok(ExtType::Ref(Box::new(ExtType::Top))),
        ExtTerm::Var(name) => ctx.get(name).cloned().ok_or_else(|| {
            TypeErrorPath::new(
                push_step(&mut path, format!("var({name})")),
                format!("variável livre ou não tipada `{name}`"),
            )
        }),
        ExtTerm::Let { binder, bound, body } => {
            let bound_ty = type_check_ext(bound, ctx, push_step(&mut path, "let.bound"))?;
            let mut next_ctx = ctx.clone();
            next_ctx.insert(binder.clone(), bound_ty);
            type_check_ext(
                body,
                &next_ctx,
                push_step(&mut path, format!("let.body({binder})")),
            )
        }
        ExtTerm::Pair(a, b) => {
            let ta = type_check_ext(a, ctx, push_step(&mut path, "pair.fst"))?;
            let tb = type_check_ext(b, ctx, push_step(&mut path, "pair.snd"))?;
            Ok(ExtType::Prod(Box::new(ta), Box::new(tb)))
        }
        ExtTerm::Fst(inner) => {
            let p = push_step(&mut path, "fst");
            let ty = type_check_ext(inner, ctx, p.clone())?;
            match ty {
                ExtType::Prod(a, _) => Ok(*a),
                ExtType::Bot => Ok(ExtType::Bot),
                other => Err(TypeErrorPath::new(
                    p,
                    format!("`fst` espera par produto, encontrado `{other:?}`"),
                )),
            }
        }
        ExtTerm::Snd(inner) => {
            let p = push_step(&mut path, "snd");
            let ty = type_check_ext(inner, ctx, p.clone())?;
            match ty {
                ExtType::Prod(_, b) => Ok(*b),
                ExtType::Bot => Ok(ExtType::Bot),
                other => Err(TypeErrorPath::new(
                    p,
                    format!("`snd` espera par produto, encontrado `{other:?}`"),
                )),
            }
        }
        ExtTerm::Record(fields) => {
            let mut seen = BTreeSet::new();
            let mut map = BTreeMap::new();
            for (label, expr) in fields {
                if !seen.insert(label.clone()) {
                    return Err(TypeErrorPath::new(
                        push_step(&mut path, format!("record.{label}")),
                        format!("campo duplicado `{label}` em registro"),
                    ));
                }
                let f_ty = type_check_ext(expr, ctx, push_step(&mut path, format!("record.{label}")))?;
                map.insert(label.clone(), f_ty);
            }
            Ok(ExtType::Record(map))
        }
        ExtTerm::Proj(inner, label) => {
            let p = push_step(&mut path, format!("proj.{label}"));
            let ty = type_check_ext(inner, ctx, p.clone())?;
            match ty {
                ExtType::Record(map) => map.get(label).cloned().ok_or_else(|| {
                    TypeErrorPath::new(
                        p,
                        format!("campo `{label}` ausente no tipo de registro"),
                    )
                }),
                ExtType::Bot => Ok(ExtType::Bot),
                other => Err(TypeErrorPath::new(
                    p,
                    format!("projeção `.{label}` exige registro, encontrado `{other:?}`"),
                )),
            }
        }
        ExtTerm::Variant {
            label,
            payload,
            as_type,
        } => {
            let p = push_step(&mut path, format!("variant.{label}"));
            let payload_ty = type_check_ext(payload, ctx, p.clone())?;
            match as_type {
                ExtType::Variant(alts) => match alts.get(label) {
                    Some(expected) if payload_ty.is_subtype_of(expected) => Ok(as_type.clone()),
                    Some(expected) => Err(TypeErrorPath::new(
                        p,
                        format!(
                            "payload de variante `{label}` tem tipo `{payload_ty:?}`, esperado `{expected:?}`"
                        ),
                    )),
                    None => Err(TypeErrorPath::new(
                        p,
                        format!("rótulo `{label}` ausente no tipo variante"),
                    )),
                },
                other => Err(TypeErrorPath::new(
                    p,
                    format!("anotação `as` em variante exige `ExtType::Variant`, encontrado `{other:?}`"),
                )),
            }
        }
        ExtTerm::Case { scrutinee, branches } => {
            let scr_p = push_step(&mut path, "case.scrutinee");
            let scr_ty = type_check_ext(scrutinee, ctx, scr_p.clone())?;
            let alts = match scr_ty {
                ExtType::Variant(m) => m,
                ExtType::Bot => BTreeMap::new(),
                other => {
                    return Err(TypeErrorPath::new(
                        scr_p,
                        format!("`case` exige tipo variante, encontrado `{other:?}`"),
                    ));
                }
            };
            if branches.is_empty() {
                return Err(TypeErrorPath::new(
                    push_step(&mut path, "case.branches"),
                    "`case` não pode ter lista vazia de ramos",
                ));
            }
            let mut result_ty: Option<ExtType> = None;
            for (lbl, binder, arm) in branches {
                let arm_p = push_step(&mut path, format!("case.arm({lbl})"));
                let mut arm_ctx = ctx.clone();
                if let Some(arm_ty) = alts.get(lbl) {
                    arm_ctx.insert(binder.clone(), arm_ty.clone());
                } else {
                    arm_ctx.insert(binder.clone(), ExtType::Bot);
                }
                let ty = type_check_ext(arm, &arm_ctx, arm_p.clone())?;
                result_ty = match result_ty {
                    None => Some(ty),
                    Some(prev) if prev.is_subtype_of(&ty) => Some(ty),
                    Some(prev) if ty.is_subtype_of(&prev) => Some(prev),
                    Some(prev) => {
                        return Err(TypeErrorPath::new(
                            arm_p,
                            format!("ramos incompatíveis em `case`: `{prev:?}` vs `{ty:?}`"),
                        ));
                    }
                };
            }
            Ok(result_ty.unwrap_or(ExtType::Bot))
        }
        ExtTerm::Ref(inner) => {
            let inner_ty = type_check_ext(inner, ctx, push_step(&mut path, "ref"))?;
            Ok(ExtType::Ref(Box::new(inner_ty)))
        }
        ExtTerm::Deref(inner) => {
            let p = push_step(&mut path, "deref");
            let ty = type_check_ext(inner, ctx, p.clone())?;
            match ty {
                ExtType::Ref(inner_ty) => Ok(*inner_ty),
                ExtType::Bot => Ok(ExtType::Bot),
                other => Err(TypeErrorPath::new(
                    p,
                    format!("desreferência `!` exige `Ref`, encontrado `{other:?}`"),
                )),
            }
        }
        ExtTerm::Assign(lhs, rhs) => {
            let lhs_p = push_step(&mut path, "assign.lhs");
            let lhs_ty = type_check_ext(lhs, ctx, lhs_p.clone())?;
            let rhs_p = push_step(&mut path, "assign.rhs");
            let rhs_ty = type_check_ext(rhs, ctx, rhs_p.clone())?;
            match lhs_ty {
                ExtType::Ref(cell_ty) => {
                    if rhs_ty.is_subtype_of(&cell_ty) {
                        Ok(ExtType::Unit)
                    } else {
                        Err(TypeErrorPath::new(
                            rhs_p,
                            format!("atribuição incompatível: esperado `{cell_ty:?}`, encontrado `{rhs_ty:?}`"),
                        ))
                    }
                }
                ExtType::Bot => Ok(ExtType::Unit),
                other => Err(TypeErrorPath::new(
                    lhs_p,
                    format!("atribuição exige `Ref`, encontrado `{other:?}`"),
                )),
            }
        }
        ExtTerm::Raise(payload) => {
            let _ = type_check_ext(payload, ctx, push_step(&mut path, "raise"))?;
            Ok(ExtType::Bot)
        }
        ExtTerm::TryCatch { body, handler } => {
            let body_ty = type_check_ext(body, ctx, push_step(&mut path, "try.body"))?;
            let handler_ty = type_check_ext(handler, ctx, push_step(&mut path, "try.handler"))?;
            if body_ty.is_subtype_of(&handler_ty) {
                Ok(handler_ty)
            } else if handler_ty.is_subtype_of(&body_ty) {
                Ok(body_ty)
            } else {
                Err(TypeErrorPath::new(
                    push_step(&mut path, "try.catch"),
                    format!("tipos incompatíveis em try/catch: `{body_ty:?}` vs `{handler_ty:?}`"),
                ))
            }
        }
    }
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum ExtEvalResult {
    Value(ExtTerm),
    Raised(ExtTerm),
    Stuck(String),
    OutOfFuel,
}

#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct ExtStore {
    cells: Vec<ExtTerm>,
}

impl ExtStore {
    pub fn new() -> Self {
        Self { cells: Vec::new() }
    }

    pub fn alloc(&mut self, val: ExtTerm) -> usize {
        let loc = self.cells.len();
        self.cells.push(val);
        loc
    }

    pub fn read(&self, loc: usize) -> Option<&ExtTerm> {
        self.cells.get(loc)
    }

    pub fn write(&mut self, loc: usize, val: ExtTerm) -> Result<(), usize> {
        match self.cells.get_mut(loc) {
            Some(slot) => {
                *slot = val;
                Ok(())
            }
            None => Err(loc),
        }
    }
}

pub fn is_ext_value(term: &ExtTerm) -> bool {
    match term {
        ExtTerm::Unit | ExtTerm::Loc(_) => true,
        ExtTerm::Pair(a, b) => is_ext_value(a) && is_ext_value(b),
        ExtTerm::Record(fields) => fields.iter().all(|(_, t)| is_ext_value(t)),
        ExtTerm::Variant { payload, .. } => is_ext_value(payload),
        _ => false,
    }
}

fn subst_ext(body: &ExtTerm, binder: &str, replacement: &ExtTerm) -> ExtTerm {
    match body {
        ExtTerm::Unit => ExtTerm::Unit,
        ExtTerm::Loc(l) => ExtTerm::Loc(*l),
        ExtTerm::Var(name) => {
            if name == binder {
                replacement.clone()
            } else {
                ExtTerm::Var(name.clone())
            }
        }
        ExtTerm::Let {
            binder: b,
            bound,
            body: inner,
        } => {
            let new_bound = Box::new(subst_ext(bound, binder, replacement));
            let new_body = if b == binder {
                inner.clone()
            } else {
                Box::new(subst_ext(inner, binder, replacement))
            };
            ExtTerm::Let {
                binder: b.clone(),
                bound: new_bound,
                body: new_body,
            }
        }
        ExtTerm::Pair(a, b) => ExtTerm::Pair(
            Box::new(subst_ext(a, binder, replacement)),
            Box::new(subst_ext(b, binder, replacement)),
        ),
        ExtTerm::Fst(t) => ExtTerm::Fst(Box::new(subst_ext(t, binder, replacement))),
        ExtTerm::Snd(t) => ExtTerm::Snd(Box::new(subst_ext(t, binder, replacement))),
        ExtTerm::Record(fields) => ExtTerm::Record(
            fields
                .iter()
                .map(|(k, v)| (k.clone(), subst_ext(v, binder, replacement)))
                .collect(),
        ),
        ExtTerm::Proj(t, label) => {
            ExtTerm::Proj(Box::new(subst_ext(t, binder, replacement)), label.clone())
        }
        ExtTerm::Variant {
            label,
            payload,
            as_type,
        } => ExtTerm::Variant {
            label: label.clone(),
            payload: Box::new(subst_ext(payload, binder, replacement)),
            as_type: as_type.clone(),
        },
        ExtTerm::Case {
            scrutinee,
            branches,
        } => ExtTerm::Case {
            scrutinee: Box::new(subst_ext(scrutinee, binder, replacement)),
            branches: branches
                .iter()
                .map(|(lbl, var, arm)| {
                    let next_arm = if var == binder {
                        arm.clone()
                    } else {
                        subst_ext(arm, binder, replacement)
                    };
                    (lbl.clone(), var.clone(), next_arm)
                })
                .collect(),
        },
        ExtTerm::Ref(t) => ExtTerm::Ref(Box::new(subst_ext(t, binder, replacement))),
        ExtTerm::Deref(t) => ExtTerm::Deref(Box::new(subst_ext(t, binder, replacement))),
        ExtTerm::Assign(lhs, rhs) => ExtTerm::Assign(
            Box::new(subst_ext(lhs, binder, replacement)),
            Box::new(subst_ext(rhs, binder, replacement)),
        ),
        ExtTerm::TryCatch { body: b, handler } => ExtTerm::TryCatch {
            body: Box::new(subst_ext(b, binder, replacement)),
            handler: Box::new(subst_ext(handler, binder, replacement)),
        },
        ExtTerm::Raise(t) => ExtTerm::Raise(Box::new(subst_ext(t, binder, replacement))),
    }
}

fn step_ext(cur: ExtTerm, store: &mut ExtStore) -> Result<Option<ExtTerm>, ExtEvalResult> {
    if is_ext_value(&cur) {
        return Ok(None);
    }
    match cur {
        ExtTerm::Unit | ExtTerm::Loc(_) => Ok(None),
        ExtTerm::Var(name) => Err(ExtEvalResult::Stuck(format!("variável livre `{name}`"))),
        ExtTerm::Let { binder, bound, body } => {
            if is_ext_value(&bound) {
                Ok(Some(subst_ext(&body, &binder, &bound)))
            } else if let Some(next_b) = step_ext(*bound, store)? {
                Ok(Some(ExtTerm::Let {
                    binder,
                    bound: Box::new(next_b),
                    body,
                }))
            } else {
                Err(ExtEvalResult::Stuck("let: expressão vinculada não reduzível".into()))
            }
        }
        ExtTerm::Pair(left, right) => {
            if !is_ext_value(&left) {
                if let Some(next_l) = step_ext(*left, store)? {
                    Ok(Some(ExtTerm::Pair(Box::new(next_l), right)))
                } else {
                    Err(ExtEvalResult::Stuck("par: primeiro elemento não reduzível".into()))
                }
            } else if !is_ext_value(&right) {
                if let Some(next_r) = step_ext(*right, store)? {
                    Ok(Some(ExtTerm::Pair(left, Box::new(next_r))))
                } else {
                    Err(ExtEvalResult::Stuck("par: segundo elemento não reduzível".into()))
                }
            } else {
                Ok(None)
            }
        }
        ExtTerm::Fst(inner) => match *inner {
            ExtTerm::Pair(a, b) if is_ext_value(&a) && is_ext_value(&b) => Ok(Some(*a)),
            other => {
                if let Some(next_o) = step_ext(other, store)? {
                    Ok(Some(ExtTerm::Fst(Box::new(next_o))))
                } else {
                    Err(ExtEvalResult::Stuck("fst: operando não reduzível".into()))
                }
            }
        },
        ExtTerm::Snd(inner) => match *inner {
            ExtTerm::Pair(a, b) if is_ext_value(&a) && is_ext_value(&b) => Ok(Some(*b)),
            other => {
                if let Some(next_o) = step_ext(other, store)? {
                    Ok(Some(ExtTerm::Snd(Box::new(next_o))))
                } else {
                    Err(ExtEvalResult::Stuck("snd: operando não reduzível".into()))
                }
            }
        },
        ExtTerm::Record(fields) => {
            let all_vals = fields.iter().all(|(_, t)| is_ext_value(t));
            if all_vals {
                return Ok(None);
            }
            let mut next_fields = Vec::with_capacity(fields.len());
            let mut stepped = false;
            for (k, v) in fields {
                if !stepped && !is_ext_value(&v) {
                    if let Some(nv) = step_ext(v, store)? {
                        next_fields.push((k, nv));
                        stepped = true;
                    } else {
                        return Err(ExtEvalResult::Stuck(format!(
                            "registro: campo `{k}` não reduzível"
                        )));
                    }
                } else {
                    next_fields.push((k, v));
                }
            }
            Ok(Some(ExtTerm::Record(next_fields)))
        }
        ExtTerm::Proj(inner, label) => {
            if is_ext_value(&inner) {
                match *inner {
                    ExtTerm::Record(fields) => match fields.into_iter().find(|(k, _)| *k == label) {
                        Some((_, v)) => Ok(Some(v)),
                        None => Err(ExtEvalResult::Stuck(format!("campo `{label}` inexistente"))),
                    },
                    other => Err(ExtEvalResult::Stuck(format!(
                        "projeção `.{label}` em não-registro `{other:?}`"
                    ))),
                }
            } else if let Some(next_i) = step_ext(*inner, store)? {
                Ok(Some(ExtTerm::Proj(Box::new(next_i), label)))
            } else {
                Err(ExtEvalResult::Stuck(format!(
                    "projeção `.{label}`: operando não reduzível"
                )))
            }
        }
        ExtTerm::Variant {
            label,
            payload,
            as_type,
        } => {
            if is_ext_value(&payload) {
                Ok(None)
            } else if let Some(next_p) = step_ext(*payload, store)? {
                Ok(Some(ExtTerm::Variant {
                    label,
                    payload: Box::new(next_p),
                    as_type,
                }))
            } else {
                Err(ExtEvalResult::Stuck("variante: payload não reduzível".into()))
            }
        }
        ExtTerm::Case { scrutinee, branches } => match *scrutinee {
            ExtTerm::Variant { label, payload, .. } if is_ext_value(&payload) => {
                match branches.into_iter().find(|(lbl, _, _)| *lbl == label) {
                    Some((_, binder, arm)) => Ok(Some(subst_ext(&arm, &binder, &payload))),
                    None => Err(ExtEvalResult::Stuck(format!(
                        "ramo `{label}` ausente em case"
                    ))),
                }
            }
            other => {
                if let Some(next_s) = step_ext(other, store)? {
                    Ok(Some(ExtTerm::Case {
                        scrutinee: Box::new(next_s),
                        branches,
                    }))
                } else {
                    Err(ExtEvalResult::Stuck("case: escrutínio não reduzível".into()))
                }
            }
        },
        ExtTerm::Raise(payload) => {
            if is_ext_value(&payload) {
                Err(ExtEvalResult::Raised(*payload))
            } else if let Some(next_p) = step_ext(*payload, store)? {
                Ok(Some(ExtTerm::Raise(Box::new(next_p))))
            } else {
                Err(ExtEvalResult::Stuck("raise: payload não reduzível".into()))
            }
        }
        ExtTerm::TryCatch { body, handler } => {
            let body_val = *body;
            if is_ext_value(&body_val) {
                return Ok(Some(body_val));
            }
            match step_ext(body_val, store) {
                Ok(Some(next_b)) => Ok(Some(ExtTerm::TryCatch {
                    body: Box::new(next_b),
                    handler,
                })),
                Ok(None) => Ok(None),
                Err(ExtEvalResult::Raised(_)) => Ok(Some(*handler)),
                Err(other) => Err(other),
            }
        },
        ExtTerm::Ref(inner) => {
            if is_ext_value(&inner) {
                let loc = store.alloc(*inner);
                Ok(Some(ExtTerm::Loc(loc)))
            } else if let Some(next_i) = step_ext(*inner, store)? {
                Ok(Some(ExtTerm::Ref(Box::new(next_i))))
            } else {
                Err(ExtEvalResult::Stuck("ref: operando não reduzível".into()))
            }
        }
        ExtTerm::Deref(inner) => match *inner {
            ExtTerm::Loc(loc) => match store.read(loc) {
                Some(v) => Ok(Some(v.clone())),
                None => Err(ExtEvalResult::Stuck(format!(
                    "localização inválida `{loc}` em deref"
                ))),
            },
            other => {
                if let Some(next_o) = step_ext(other, store)? {
                    Ok(Some(ExtTerm::Deref(Box::new(next_o))))
                } else {
                    Err(ExtEvalResult::Stuck(
                        "desreferência exige localização/valor de referência".into(),
                    ))
                }
            }
        },
        ExtTerm::Assign(lhs, rhs) => match (*lhs, *rhs) {
            (ExtTerm::Loc(loc), val) if is_ext_value(&val) => match store.write(loc, val) {
                Ok(()) => Ok(Some(ExtTerm::Unit)),
                Err(bad) => Err(ExtEvalResult::Stuck(format!(
                    "localização inválida `{bad}` em assign"
                ))),
            },
            (ExtTerm::Loc(loc), rhs_term) => {
                if let Some(next_rhs) = step_ext(rhs_term, store)? {
                    Ok(Some(ExtTerm::Assign(
                        Box::new(ExtTerm::Loc(loc)),
                        Box::new(next_rhs),
                    )))
                } else {
                    Err(ExtEvalResult::Stuck("assign: lado direito não reduzível".into()))
                }
            }
            (lhs_term, rhs_term) => {
                if let Some(next_lhs) = step_ext(lhs_term, store)? {
                    Ok(Some(ExtTerm::Assign(Box::new(next_lhs), Box::new(rhs_term))))
                } else {
                    Err(ExtEvalResult::Stuck(
                        "atribuição exige localização/valor de referência".into(),
                    ))
                }
            }
        },
    }
}

pub fn eval_ext_with_fuel(term: &ExtTerm, store: &mut ExtStore, mut fuel: usize) -> ExtEvalResult {
    let mut cur = term.clone();
    while fuel > 0 {
        if is_ext_value(&cur) {
            return ExtEvalResult::Value(cur);
        }
        fuel -= 1;
        match step_ext(cur.clone(), store) {
            Ok(Some(next)) => cur = next,
            Ok(None) => return ExtEvalResult::Value(cur),
            Err(res) => return res,
        }
    }
    if is_ext_value(&cur) {
        ExtEvalResult::Value(cur)
    } else {
        ExtEvalResult::OutOfFuel
    }
}

pub fn ext_let_from_binder(binder: &str, bound: ExtTerm, body: ExtTerm) -> ExtTerm {
    ExtTerm::Let {
        binder: binder.to_string(),
        bound: Box::new(bound),
        body: Box::new(body),
    }
}

pub const EXT_EXAMPLES: &[Example] = &[
    Example {
        title: "Unit e sequência com let",
        source: "let _ = unit in unit",
    },
    Example {
        title: "Let com sombreamento de ligador",
        source: "let x = {a = unit, b = (unit, unit)} in let x = x.b in x.1",
    },
    Example {
        title: "Pares e projeções (.1 / .2)",
        source: "let p = (unit, (unit, unit)) in (p.2).1",
    },
    Example {
        title: "Registros e projeção por rótulo",
        source: "let r = {ok = unit, flag = unit} in r.ok",
    },
    Example {
        title: "Variantes e casamento de padrões (case)",
        source: "case <ok = unit> as <ok: Unit, err: Unit> of <ok = x> => x | <err = e> => raise e",
    },
    Example {
        title: "Referências: alocação, atribuição e leitura",
        source: "let r = ref unit in let _ = (r := unit) in !r",
    },
    Example {
        title: "Exceções: raise e recuperação com try/catch",
        source: "try (raise unit) catch unit",
    },
    Example {
        title: "Erro de tipo com caminho estrutural",
        source: "let r = {a = unit} in r.inexistente",
    },
];
