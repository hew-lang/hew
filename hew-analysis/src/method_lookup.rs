use hew_parser::ast::Symbol;
use hew_types::check::{FnSig, SpanKey, TypeDef};
use hew_types::{method_resolution, Ty, TypeCheckOutput, TypeHead};
use std::collections::HashSet;

pub(crate) fn find_receiver_type(tc: &TypeCheckOutput, end_offset: usize) -> Option<&Ty> {
    find_receiver(tc, end_offset).map(|(_, ty)| ty)
}

/// The checked receiver expression ending at `end_offset`, with its type.
pub(crate) fn find_receiver(tc: &TypeCheckOutput, end_offset: usize) -> Option<(&SpanKey, &Ty)> {
    let mut best: Option<(&SpanKey, &Ty)> = None;
    for (span_key, ty) in &tc.expr_types {
        // Analysis requests in this crate are for the root editor buffer.
        // Imported modules can have identical byte offsets and must not
        // displace the root receiver's type according to HashMap iteration.
        if span_key.module_idx != 0 {
            continue;
        }
        if span_key.end <= end_offset && span_key.end + 1 >= end_offset {
            match best {
                Some((prev, _)) if span_key.end > prev.end => {
                    best = Some((span_key, ty));
                }
                Some((prev, _))
                    if span_key.end == prev.end
                        && (span_key.end - span_key.start) < (prev.end - prev.start) =>
                {
                    best = Some((span_key, ty));
                }
                None => {
                    best = Some((span_key, ty));
                }
                _ => {}
            }
        }
    }
    best
}

pub(crate) fn collect_method_sigs_for_receiver(
    tc: &TypeCheckOutput,
    receiver_ty: &Ty,
) -> Vec<(String, FnSig)> {
    let Ty::Named {
        head: TypeHead::Nominal(nominal),
        ..
    } = receiver_ty
    else {
        let mut methods = method_resolution::collect_method_sigs_for_receiver(
            &tc.defs,
            &tc.type_defs,
            tc.sigs(),
            receiver_ty,
        )
        .into_iter()
        .filter(|(_, sig)| method_visible_from_root(tc, sig))
        .collect::<std::collections::HashMap<_, _>>();
        if let Some(receiver) = hew_types::ResolvedTy::from_ty(receiver_ty)
            .ok()
            .and_then(|ty| ty.impl_receiver_instance())
        {
            for (name, _, _) in tc.dispatch.methods_of(receiver.head) {
                if let Some(sig) = tc.dispatched_method_sig(receiver_ty, name) {
                    if method_visible_from_root(tc, &sig) {
                        methods.insert(name.to_string(), sig);
                    }
                }
            }
        }
        return methods
            .into_iter()
            .map(|(name, sig)| (name, instantiate_receiver_projections(tc, sig)))
            .collect();
    };
    let mut declared: HashSet<String> = tc
        .dispatch
        .methods_of(TypeHead::Nominal(*nominal))
        .map(|(name, _, _)| name.to_string())
        .collect();
    if let Some(definition) = tc.type_defs.get(&nominal.id) {
        declared.extend(definition.methods.keys().cloned());
    }
    declared
        .into_iter()
        .filter_map(|name| {
            let signature = lookup_method_sig(tc, receiver_ty, &name)?;
            Some((name, signature))
        })
        .collect()
}

pub(crate) fn lookup_method_sig(
    tc: &TypeCheckOutput,
    receiver_ty: &Ty,
    method: &str,
) -> Option<FnSig> {
    if let Ty::Named {
        head: TypeHead::Nominal(nominal),
        ..
    } = receiver_ty
    {
        let declared_in_type = tc
            .type_defs
            .get(&nominal.id)
            .is_some_and(|definition| definition.methods.contains_key(method));
        let declared_in_dispatch = tc
            .dispatch
            .methods_of(TypeHead::Nominal(*nominal))
            .any(|(name, _, _)| name.as_str() == method);
        if declared_in_dispatch {
            return tc
                .dispatched_method_sig(receiver_ty, Symbol::intern(method))
                .filter(|sig| method_visible_from_root(tc, sig))
                .map(|sig| instantiate_receiver_projections(tc, sig));
        }
        if !declared_in_type {
            return None;
        }
    }
    tc.dispatched_method_sig(receiver_ty, Symbol::intern(method))
        .or_else(|| {
            method_resolution::lookup_method_sig(
                &tc.defs,
                &tc.type_defs,
                tc.sigs(),
                receiver_ty,
                method,
            )
        })
        .filter(|sig| method_visible_from_root(tc, sig))
        .map(|sig| instantiate_receiver_projections(tc, sig))
}

fn method_visible_from_root(tc: &TypeCheckOutput, sig: &FnSig) -> bool {
    sig.impl_method
        .as_ref()
        .is_none_or(|method| crate::visible_from_root(tc, method.declaration))
}

fn instantiate_receiver_projections(tc: &TypeCheckOutput, mut sig: FnSig) -> FnSig {
    let instantiate = |ty: &Ty| {
        tc.associated_type_schemas.instantiate_receiver_type(
            ty,
            &sig.receiver_obligations,
            &tc.defs,
        )
    };
    sig.params = sig
        .params
        .iter()
        .map(|param| param.map(instantiate))
        .collect();
    sig.return_type = instantiate(&sig.return_type);
    sig
}

pub(crate) fn lookup_type_def_for_receiver(
    tc: &TypeCheckOutput,
    receiver_ty: &Ty,
) -> Option<TypeDef> {
    if let Ty::Named {
        head: TypeHead::Nominal(nominal),
        ..
    } = receiver_ty
    {
        return tc.type_defs.get(&nominal.id).cloned();
    }
    method_resolution::lookup_type_def_for_receiver(&tc.defs, &tc.type_defs, receiver_ty)
}

#[cfg(test)]
mod tests {
    use std::collections::HashMap;

    use super::*;

    #[test]
    fn receiver_type_uses_the_editor_buffer_module() {
        let tc = TypeCheckOutput {
            expr_types: HashMap::from([
                (
                    SpanKey {
                        start: 12,
                        end: 13,
                        module_idx: 0,
                    },
                    Ty::I64,
                ),
                (
                    SpanKey {
                        start: 12,
                        end: 13,
                        module_idx: 1,
                    },
                    Ty::Bool,
                ),
            ]),
            ..TypeCheckOutput::default()
        };

        assert_eq!(find_receiver_type(&tc, 14), Some(&Ty::I64));
    }
}
