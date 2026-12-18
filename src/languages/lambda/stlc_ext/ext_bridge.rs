use std::collections::BTreeMap;

use crate::languages::lambda::stlc_ext::extensions::{
    eval_ext_with_fuel, type_check_ext, ExtEvalResult, ExtStore, ExtTerm, ExtType, TypeErrorPath,
};
use crate::languages::lambda::stlc::types::Type as CoreType;

/// Converte um `CoreType` do núcleo STLC para `ExtType` quando houver correspondência direta.
pub fn ext_type_from_core(ty: &CoreType) -> Option<ExtType> {
    match ty {
        CoreType::Bool => Some(ExtType::Bool),
        _ => None,
    }
}

/// Verifica tipos e avalia um termo estendido com `fuel`, devolvendo o caminho de erro
/// formatado em caso de falha na checagem estática.
pub fn check_and_eval_ext(
    term: &ExtTerm,
    store: &mut ExtStore,
    fuel: usize,
) -> Result<(ExtType, ExtEvalResult), String> {
    let ty = type_check_ext(term, &BTreeMap::new(), vec![])
        .map_err(|err: TypeErrorPath| err.formatted())?;
    let res = eval_ext_with_fuel(term, store, fuel);
    Ok((ty, res))
}

/// Avalia um termo estendido em um `ExtStore` novo com limite de passos (`fuel`),
/// retornando `(ExtType, ExtEvalResult)` ou o caminho de erro formatado.
pub fn eval_ext_fresh_store(term: &ExtTerm, fuel: usize) -> Result<(ExtType, ExtEvalResult), String> {
    let mut store = ExtStore::new();
    check_and_eval_ext(term, &mut store, fuel)
}

/// Aloca um valor inicial na `ExtStore` e retorna sua localização (`usize`).
pub fn alloc_ext_cell(store: &mut ExtStore, value: ExtTerm) -> usize {
    store.alloc(value)
}

/// Busca um campo nomeado em um `ExtTerm::Record` quando o termo já for um registro.
pub fn record_field_term<'a>(term: &'a ExtTerm, field: &str) -> Option<&'a ExtTerm> {
    match term {
        ExtTerm::Record(fields) => fields.iter().find(|(k, _)| k == field).map(|(_, v)| v),
        _ => None,
    }
}

/// Cria e avalia uma sequência imperativa simples: aloca `init`, executa `assign_val`
/// na referência alocada e lê o valor final via `Deref`.
pub fn eval_ref_roundtrip(init: ExtTerm, updated: ExtTerm) -> Result<ExtEvalResult, String> {
    let mut store = ExtStore::new();
    let program = ExtTerm::Let {
        binder: "r".to_string(),
        bound: Box::new(ExtTerm::Ref(Box::new(init))),
        body: Box::new(ExtTerm::Let {
            binder: "_".to_string(),
            bound: Box::new(ExtTerm::Assign(
                Box::new(ExtTerm::Var("r".to_string())),
                Box::new(updated),
            )),
            body: Box::new(ExtTerm::Deref(Box::new(ExtTerm::Var("r".to_string())))),
        }),
    };
    let (_, res) = check_and_eval_ext(&program, &mut store, 32)?;
    Ok(res)
}
