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
