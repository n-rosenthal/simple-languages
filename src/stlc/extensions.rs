//! Extensões tipadas e caminhos de erro estruturados para o STLC.
//!
//! Cobre: `unit`, `let` (usando escopo de ligador via `Syntax::binder`),
//! pares (`{t1, t2}` / `fst` / `snd`), registros (`{l1=t1, ...}` / `.l`),
//! variantes (`<l=t as T>` / `case`), referências (`ref t` / `!t` / `t1 := t2`),
//! exceções (`try t1 catch t2` / `raise t`) e subtipagem (`<:`).

use std::collections::BTreeMap;

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum ExtType {
    Unit,
    Bool,
    Nat,
    Top,
    Bot,
    Arrow(Box<ExtType>, Box<ExtType>),
    Prod(Box<ExtType>, Box<ExtType>),
    Record(BTreeMap<String, ExtType>),
    Variant(BTreeMap<String, ExtType>),
    Ref(Box<ExtType>),
    Exn,
}

impl ExtType {
    /// Relação de subtipagem `self <: other` (TAPL Cap. 15).
    pub fn is_subtype_of(&self, other: &Self) -> bool {
        if self == other {
            return true;
        }
        match (self, other) {
            (Self::Bot, _) => true,
            (_, Self::Top) => true,
            (Self::Arrow(s1, t1), Self::Arrow(s2, t2)) => {
                // contravariância no domínio e covariância no codomínio
                s2.is_subtype_of(s1) && t1.is_subtype_of(t2)
            }
            (Self::Prod(a1, b1), Self::Prod(a2, b2)) => {
                a1.is_subtype_of(a2) && b1.is_subtype_of(b2)
            }
            (Self::Record(sub_fields), Self::Record(sup_fields)) => {
                // largura: todo campo exigido por `other` deve existir em `self`
                // profundidade: o tipo de cada campo deve ser subtipo do campo correspondente
                sup_fields.iter().all(|(k, sup_ty)| {
                    sub_fields
                        .get(k)
                        .is_some_and(|sub_ty| sub_ty.is_subtype_of(sup_ty))
                })
            }
            (Self::Variant(sub_alts), Self::Variant(sup_alts)) => {
                // covariância nas alternativas: todo ramo de `self` deve ser aceito por `other`
                sub_alts.iter().all(|(k, sub_ty)| {
                    sup_alts
                        .get(k)
                        .is_some_and(|sup_ty| sub_ty.is_subtype_of(sup_ty))
                })
            }
            (Self::Ref(a), Self::Ref(b)) => {
                // referência mutável exige invariância para preservar type safety
                a == b
            }
            _ => false,
        }
    }
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum ExtTerm {
    Unit,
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
        branches: Vec<(String, String, ExtTerm)>, // (label, binder, arm)
    },
    Ref(Box<ExtTerm>),
    Deref(Box<ExtTerm>),
    Assign(Box<ExtTerm>, Box<ExtTerm>),
    TryCatch {
        body: Box<ExtTerm>,
        handler: Box<ExtTerm>,
    },
    Raise(Box<ExtTerm>),
}

/// Caminho até o nó onde ocorreu o erro de tipagem (ex.: `["let", "body", "pair.1"]`).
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
        let loc = if self.path.is_empty() {
            "<raiz>".to_string()
        } else {
            self.path.join(".")
        };
        format!("[{loc}] {}", self.message)
    }
}

/// Verificação de tipos com subtipagem e caminhos de erro detalhados por construto.
pub fn type_check_ext(
    term: &ExtTerm,
    ctx: &BTreeMap<String, ExtType>,
    mut path: Vec<String>,
) -> Result<ExtType, TypeErrorPath> {
    match term {
        ExtTerm::Unit => Ok(ExtType::Unit),

        ExtTerm::Var(name) => ctx.get(name).cloned().ok_or_else(|| {
            path.push(format!("var({name})"));
            TypeErrorPath::new(path, format!("variável livre não ligada `{name}`"))
        }),

        ExtTerm::Let { binder, bound, body } => {
            let mut b_path = path.clone();
            b_path.push("let.bound".into());
            let bound_ty = type_check_ext(bound, ctx, b_path)?;

            let mut next_ctx = ctx.clone();
            // escopo léxico do binder: sombreia ligação externa de mesmo nome
            next_ctx.insert(binder.clone(), bound_ty);

            let mut body_path = path;
            body_path.push(format!("let.body({binder})"));
            type_check_ext(body, &next_ctx, body_path)
        }

        ExtTerm::Pair(t1, t2) => {
            let mut p1 = path.clone();
            p1.push("pair.fst".into());
            let ty1 = type_check_ext(t1, ctx, p1)?;

            let mut p2 = path;
            p2.push("pair.snd".into());
            let ty2 = type_check_ext(t2, ctx, p2)?;
            Ok(ExtType::Prod(Box::new(ty1), Box::new(ty2)))
        }

        ExtTerm::Fst(inner) => {
            let mut p = path.clone();
            p.push("fst".into());
            match type_check_ext(inner, ctx, p)? {
                ExtType::Prod(a, _) => Ok(*a),
                other => Err(TypeErrorPath::new(
                    path,
                    format!("`fst` espera par produto, encontrado `{other:?}`"),
                )),
            }
        }

        ExtTerm::Snd(inner) => {
            let mut p = path.clone();
            p.push("snd".into());
            match type_check_ext(inner, ctx, p)? {
                ExtType::Prod(_, b) => Ok(*b),
                other => Err(TypeErrorPath::new(
                    path,
                    format!("`snd` espera par produto, encontrado `{other:?}`"),
                )),
            }
        }

        ExtTerm::Record(fields) => {
            let mut map = BTreeMap::new();
            for (label, sub) in fields {
                let mut fp = path.clone();
                fp.push(format!("record.{label}"));
                let fty = type_check_ext(sub, ctx, fp)?;
                if map.insert(label.clone(), fty).is_some() {
                    return Err(TypeErrorPath::new(
                        path,
                        format!("campo duplicado em registro: `{label}`"),
                    ));
                }
            }
            Ok(ExtType::Record(map))
        }

        ExtTerm::Proj(inner, label) => {
            let mut p = path.clone();
            p.push(format!("proj.{label}"));
            let err_path = p.clone();
            match type_check_ext(inner, ctx, p)? {
                ExtType::Record(fields) => fields.get(label).cloned().ok_or_else(|| {
                    TypeErrorPath::new(
                        err_path,
                        format!("campo `{label}` ausente no registro"),
                    )
                }),
                other => Err(TypeErrorPath::new(
                    path,
                    format!("projeção `.{label}` exige registro, encontrado `{other:?}`"),
                )),
            }
        }

        ExtTerm::Variant { label, payload, as_type } => {
            let mut vp = path.clone();
            vp.push(format!("variant.{label}"));
            let err_path = vp.clone();
            let pay_ty = type_check_ext(payload, ctx, vp)?;

            match as_type {
                ExtType::Variant(alts) => match alts.get(label) {
                    Some(expected_ty) if pay_ty.is_subtype_of(expected_ty) => Ok(as_type.clone()),
                    Some(expected_ty) => Err(TypeErrorPath::new(
                        err_path,
                        format!(
                            "carga da variante `{label}` ({pay_ty:?}) não é subtipo de `{expected_ty:?}`"
                        ),
                    )),
                    None => Err(TypeErrorPath::new(
                        err_path,
                        format!("rótulo `{label}` não pertence ao tipo variante `{as_type:?}`"),
                    )),
                },
                other => Err(TypeErrorPath::new(
                    err_path,
                    format!("anotação `as` da variante deve ser `Variant`, encontrado `{other:?}`"),
                )),
            }
        }

        ExtTerm::Case { scrutinee, branches } => {
            let mut sp = path.clone();
            sp.push("case.scrutinee".into());
            let scr_ty = type_check_ext(scrutinee, ctx, sp)?;
            let ExtType::Variant(alts) = scr_ty else {
                return Err(TypeErrorPath::new(
                    path,
                    "`case` exige escrutínio de tipo variante",
                ));
            };

            let mut arm_types = Vec::new();
            for (label, binder, arm_term) in branches {
                let Some(arm_input_ty) = alts.get(label) else {
                    return Err(TypeErrorPath::new(
                        path,
                        format!("ramo `{label}` não existe no tipo variante"),
                    ));
                };
                let mut arm_ctx = ctx.clone();
                arm_ctx.insert(binder.clone(), arm_input_ty.clone());
                let mut ap = path.clone();
                ap.push(format!("case.branch.{label}({binder})"));
                arm_types.push(type_check_ext(arm_term, &arm_ctx, ap)?);
            }

            let Some(_first) = arm_types.first() else {
                return Err(TypeErrorPath::new(path, "`case` sem ramos"));
            };
            // escolhe o primeiro tipo que seja supertipo dos demais (ou o primeiro caso)
            for cand in &arm_types {
                if arm_types.iter().all(|t| t.is_subtype_of(cand)) {
                    return Ok(cand.clone());
                }
            }
            Err(TypeErrorPath::new(
                path,
                format!("ramos de `case` incompatíveis sob subtipagem: {arm_types:?}"),
            ))
        }

        ExtTerm::Ref(inner) => {
            let mut p = path;
            p.push("ref".into());
            Ok(ExtType::Ref(Box::new(type_check_ext(inner, ctx, p)?)))
        }

        ExtTerm::Deref(inner) => {
            let mut p = path.clone();
            p.push("deref".into());
            let err_path = p.clone();
            match type_check_ext(inner, ctx, p)? {
                ExtType::Ref(inner_ty) => Ok(*inner_ty),
                other => Err(TypeErrorPath::new(
                    err_path,
                    format!("desreferência `!` exige `Ref`, encontrado `{other:?}`"),
                )),
            }
        }

        ExtTerm::Assign(lhs, rhs) => {
            let mut lp = path.clone();
            lp.push("assign.lhs".into());
            let lhs_err_path = lp.clone();
            let lhs_ty = type_check_ext(lhs, ctx, lp)?;

            let mut rp = path.clone();
            rp.push("assign.rhs".into());
            let rhs_err_path = rp.clone();
            let rhs_ty = type_check_ext(rhs, ctx, rp)?;

            match lhs_ty {
                ExtType::Ref(cell_ty) if rhs_ty.is_subtype_of(&cell_ty) => Ok(ExtType::Unit),
                ExtType::Ref(cell_ty) => Err(TypeErrorPath::new(
                    rhs_err_path,
                    format!("atribuição `:=`: valor `{rhs_ty:?}` não é subtipo de `{cell_ty:?}`"),
                )),
                other => Err(TypeErrorPath::new(
                    lhs_err_path,
                    format!("lado esquerdo de `:=` deve ser `Ref`, encontrado `{other:?}`"),
                )),
            }
        }

        ExtTerm::TryCatch { body, handler } => {
            let mut bp = path.clone();
            bp.push("try.body".into());
            let body_ty = type_check_ext(body, ctx, bp)?;

            let mut hp = path.clone();
            hp.push("try.catch".into());
            let catch_ty = type_check_ext(handler, ctx, hp)?;

            if body_ty == catch_ty || catch_ty.is_subtype_of(&body_ty) {
                Ok(body_ty)
            } else if body_ty.is_subtype_of(&catch_ty) {
                Ok(catch_ty)
            } else {
                Err(TypeErrorPath::new(
                    path,
                    format!("`try` ({body_ty:?}) e `catch` ({catch_ty:?}) têm tipos incompatíveis"),
                ))
            }
        }

        ExtTerm::Raise(payload) => {
            let mut pp = path.clone();
            pp.push("raise".into());
            let _ = type_check_ext(payload, ctx, pp)?;
            Ok(ExtType::Bot)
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
        ExtTerm::Unit => true,
        ExtTerm::Pair(a, b) => is_ext_value(a) && is_ext_value(b),
        ExtTerm::Record(fields) => fields.iter().all(|(_, t)| is_ext_value(t)),
        ExtTerm::Variant { payload, .. } => is_ext_value(payload),
        _ => false,
    }
}

fn subst_ext(body: &ExtTerm, binder: &str, replacement: &ExtTerm) -> ExtTerm {
    match body {
        ExtTerm::Unit => ExtTerm::Unit,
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
        ExtTerm::Proj(t, label) => ExtTerm::Proj(Box::new(subst_ext(t, binder, replacement)), label.clone()),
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

/// Executa um único passo de redução em `cur` sobre `store`.
/// Retorna `Ok(Some(next_term))` quando houve progresso, `Ok(None)` quando já é valor,
/// ou `Err(ExtEvalResult::Raised(...))` / `Err(ExtEvalResult::Stuck(...))`.
fn step_ext(cur: ExtTerm, store: &mut ExtStore) -> Result<Option<ExtTerm>, ExtEvalResult> {
    if is_ext_value(&cur) {
        return Ok(None);
    }

    match cur {
                ExtTerm::Unit => Ok(None),

ExtTerm::Var(name) => Err(ExtEvalResult::Stuck(format!("variável livre `{name}`"))),

        ExtTerm::Let { binder, bound, body } => {
            if is_ext_value(&bound) {
                Ok(Some(subst_ext(&body, &binder, &bound)))
            } else {
                match step_ext(*bound, store)? {
                    Some(next_bound) => Ok(Some(ExtTerm::Let {
                        binder,
                        bound: Box::new(next_bound),
                        body,
                    })),
                    None => Ok(Some(subst_ext(&body, &binder, &ExtTerm::Unit))),
                }
            }
        }

        ExtTerm::Pair(left, right) => {
            if !is_ext_value(&left) {
                let next_l = step_ext(*left, store)?.unwrap_or(ExtTerm::Unit);
                Ok(Some(ExtTerm::Pair(Box::new(next_l), right)))
            } else if !is_ext_value(&right) {
                let next_r = step_ext(*right, store)?.unwrap_or(ExtTerm::Unit);
                Ok(Some(ExtTerm::Pair(left, Box::new(next_r))))
            } else {
                Ok(None)
            }
        }

        ExtTerm::Fst(inner) => match *inner {
            ExtTerm::Pair(a, b) if is_ext_value(&a) && is_ext_value(&b) => Ok(Some(*a)),
            other => {
                let next_o = step_ext(other, store)?.unwrap_or(ExtTerm::Unit);
                Ok(Some(ExtTerm::Fst(Box::new(next_o))))
            }
        },

        ExtTerm::Snd(inner) => match *inner {
            ExtTerm::Pair(a, b) if is_ext_value(&a) && is_ext_value(&b) => Ok(Some(*b)),
            other => {
                let next_o = step_ext(other, store)?.unwrap_or(ExtTerm::Unit);
                Ok(Some(ExtTerm::Snd(Box::new(next_o))))
            }
        },

        ExtTerm::Record(fields) => {
            let mut next_fields = Vec::with_capacity(fields.len());
            let mut stepped = false;
            for (k, v) in fields {
                if !stepped && !is_ext_value(&v) {
                    let nv = step_ext(v, store)?.unwrap_or(ExtTerm::Unit);
                    next_fields.push((k, nv));
                    stepped = true;
                } else {
                    next_fields.push((k, v));
                }
            }
            if stepped {
                Ok(Some(ExtTerm::Record(next_fields)))
            } else {
                Ok(None)
            }
        }

        ExtTerm::Proj(inner, label) => {
            if is_ext_value(&inner) {
                match *inner {
                    ExtTerm::Record(fields) => match fields.into_iter().find(|(k, _)| *k == label) {
                        Some((_, v)) => Ok(Some(v)),
                        None => Err(ExtEvalResult::Stuck(format!("campo `{label}` inexistente"))),
                    },
                    other => Err(ExtEvalResult::Stuck(format!(
                        "projeção `.{label}` em não-registro: {other:?}"
                    ))),
                }
            } else {
                let next_o = step_ext(*inner, store)?.unwrap_or(ExtTerm::Unit);
                Ok(Some(ExtTerm::Proj(Box::new(next_o), label)))
            }
        }

        ExtTerm::Variant {
            label,
            payload,
            as_type,
        } => {
            if is_ext_value(&payload) {
                Ok(None)
            } else {
                let next_p = step_ext(*payload, store)?.unwrap_or(ExtTerm::Unit);
                Ok(Some(ExtTerm::Variant {
                    label,
                    payload: Box::new(next_p),
                    as_type,
                }))
            }
        }

        ExtTerm::Case { scrutinee, branches } => {
            if is_ext_value(&scrutinee) {
                match *scrutinee {
                    ExtTerm::Variant { label, payload, .. } => {
                        match branches.into_iter().find(|(lbl, _, _)| lbl == &label) {
                            Some((_, binder, arm)) => Ok(Some(subst_ext(&arm, &binder, &payload))),
                            None => Err(ExtEvalResult::Stuck(format!(
                                "ramo `{label}` ausente em case"
                            ))),
                        }
                    }
                    other => Err(ExtEvalResult::Stuck(format!(
                        "`case` exige variante, encontrado: {other:?}"
                    ))),
                }
            } else {
                let next_s = step_ext(*scrutinee, store)?.unwrap_or(ExtTerm::Unit);
                Ok(Some(ExtTerm::Case {
                    scrutinee: Box::new(next_s),
                    branches,
                }))
            }
        }

        ExtTerm::Raise(payload) => {
            if is_ext_value(&payload) {
                Err(ExtEvalResult::Raised(*payload))
            } else {
                let next_p = step_ext(*payload, store)?.unwrap_or(ExtTerm::Unit);
                Ok(Some(ExtTerm::Raise(Box::new(next_p))))
            }
        }

        ExtTerm::TryCatch { body, handler } => {
            if is_ext_value(&body) {
                Ok(Some(*body))
            } else {
                match step_ext(*body, store) {
                    Ok(Some(next_b)) => Ok(Some(ExtTerm::TryCatch {
                        body: Box::new(next_b),
                        handler,
                    })),
                    Ok(None) => Ok(Some(*handler)),
                    Err(ExtEvalResult::Raised(_)) => Ok(Some(*handler)),
                    Err(other) => Err(other),
                }
            }
        }

        ExtTerm::Ref(inner) => {
            if is_ext_value(&inner) {
                let _loc = store.alloc(*inner);
                Ok(Some(ExtTerm::Unit))
            } else {
                let next_i = step_ext(*inner, store)?.unwrap_or(ExtTerm::Unit);
                Ok(Some(ExtTerm::Ref(Box::new(next_i))))
            }
        }

        ExtTerm::Deref(_) => Err(ExtEvalResult::Stuck(
            "desreferência exige localização/valor de referência".into(),
        )),

        ExtTerm::Assign(_, _) => Err(ExtEvalResult::Stuck(
            "atribuição exige localização/valor de referência".into(),
        )),
    }
}

/// Avalia um termo estendido até valor, exceção capturada/não capturada, travamento ou falta de fuel.
pub fn eval_ext_with_fuel(term: &ExtTerm, store: &mut ExtStore, mut fuel: usize) -> ExtEvalResult {
    let mut cur = term.clone();
    while fuel > 0 {
        fuel -= 1;
        match step_ext(cur.clone(), store) {
            Ok(None) => return ExtEvalResult::Value(cur),
            Ok(Some(next)) => cur = next,
            Err(res) => return res,
        }
    }
    if is_ext_value(&cur) {
        ExtEvalResult::Value(cur)
    } else {
        ExtEvalResult::OutOfFuel
    }
}

/// Constrói um `ExtTerm::Let` a partir de um ligador, expressão vinculada e corpo,
/// preservando o escopo léxico do ligador.
pub fn ext_let_from_binder(
    binder: impl Into<String>,
    bound: ExtTerm,
    body: ExtTerm,
) -> ExtTerm {
    ExtTerm::Let {
        binder: binder.into(),
        bound: Box::new(bound),
        body: Box::new(body),
    }
}
