//! Resolve metadata constants once, before checking their uses. Declaration
//! identity selects the slot and the service codec contract checks its schema.

use super::{nominal_identity::value_path, scope::Resolution, Checker};
use crate::actor_delivery::MetaKey;
use crate::compile_time::{ConstantValue, TypedConstant};
use crate::error::TypeErrorKind;
use crate::{DefId, KnownDecl, ResolvedTy, SpanKey, Ty, TypeFactService};
use hew_parser::ast::{ConstDecl, Expr, MetaBinding, Path, Spanned};
use rustc_hash::FxHashSet as HashSet;
use sha2::{Digest, Sha256};
use std::collections::BTreeMap;

fn prefix(digest: &[u8; 32]) -> u64 {
    u64::from_be_bytes(digest[..8].try_into().expect("SHA-256 prefix"))
}

impl Checker {
    /// Use the package's module membership, including a directory module's
    /// peers. A build path or the caller's local import alias cannot travel.
    fn metadata_identity(&self, declaration: DefId) -> u64 {
        let module = self
            .defs
            .module(declaration)
            .map(|file| self.scopes.namespace_of(file));
        let owner = module
            .and_then(|module| {
                let source = self.defs.module_source(module)?;
                let anchor = self.input_provider.as_ref()?.package_anchor(source).ok()?;
                if matches!(anchor, crate::module_registry::ModuleAnchor::Loose) {
                    return None;
                }
                // The namespace already points to the module entry.
                Some(
                    crate::module_registry::module_membership(&anchor, source, &|_| Vec::new())
                        .module
                        .dotted(),
                )
            })
            .unwrap_or_else(|| {
                module.map_or_else(String::new, |id| self.defs.module_path(id).to_owned())
            });
        prefix(
            &Sha256::digest(format!(
                "hew.meta.v1:{owner}.{}",
                self.defs.name(declaration)
            ))
            .into(),
        )
    }

    fn metadata_schema(&self, value: &Ty) -> Result<u64, String> {
        let value = self.normalize_for_use(value);
        if !self.type_is_send(&value) {
            return Err(format!(
                "metadata value `{}` must implement Send",
                value.user_facing()
            ));
        }
        let value = ResolvedTy::from_ty(&value)
            .map_err(|_| "a metadata key needs a concrete value type".to_owned())?;
        let facts = TypeFactService::new(self.type_fact_context(), BTreeMap::new());
        if let Some(reason) = facts.data_error(&value, true, &|_, _| false) {
            return Err(Self::not_data_reason("metadata value", &reason));
        }
        let contract = facts.metadata_contract(&value, self.pointer_width)?;
        Ok(prefix(&Sha256::digest(contract).into()))
    }

    fn metadata_constructor(&mut self, expr: &Expr) -> bool {
        let Expr::MethodCall {
            receiver,
            method,
            args,
        } = expr
        else {
            return false;
        };
        if method.0.name.as_str() != "new" || !args.is_empty() {
            return false;
        }
        let Some(segments) = value_path(&receiver.0, &receiver.1) else {
            return false;
        };
        self.resolve_type_path_head(&Path { segments }) == Some(KnownDecl::MetaKey.head())
    }

    pub(super) fn check_metadata_constant(
        &mut self,
        decl: &ConstDecl,
        id: Option<DefId>,
        expected: &Ty,
    ) -> bool {
        let Ty::Named { head, args } = self.normalize_for_use(expected) else {
            return false;
        };
        if head != KnownDecl::MetaKey.head() {
            return false;
        }
        let (Some(id), [value]) = (id, args.as_slice()) else {
            self.report_error(
                TypeErrorKind::MetaKey,
                &decl.ty.1,
                "declare a constant with one metadata value type".to_owned(),
            );
            return true;
        };
        self.checked_constants.insert(id);
        self.source_constants.insert(id, expected.clone());
        self.record_root_value_binding(decl.name.name.as_str());
        if !self.metadata_constructor(&decl.value.0) {
            self.report_error(
                TypeErrorKind::MetaKey,
                &decl.value.1,
                "initialize a metadata constant with `MetaKey.new()`".to_owned(),
            );
            self.failed_constants.insert(id);
            return true;
        }
        match self.metadata_schema(value) {
            Ok(schema) => {
                let identity = self.metadata_identity(id);
                self.metadata_keys.insert(id, MetaKey { identity, schema });
                self.record_type(&decl.value.1, expected);
                if let Ok(ty) = ResolvedTy::from_ty(expected) {
                    self.typed_constants.insert(
                        id,
                        TypedConstant {
                            ty,
                            value: ConstantValue::Record(Vec::new()),
                        },
                    );
                }
            }
            Err(reason) => {
                if reason.starts_with(crate::service_contract::AMBIGUOUS_NAME) {
                    self.report_error_with_suggestions(
                        TypeErrorKind::MetaSchema,
                        &decl.ty.1,
                        reason,
                        vec![crate::service_contract::AMBIGUOUS_NAME_HELP.to_owned()],
                    );
                } else {
                    self.report_error(TypeErrorKind::MetaSchema, &decl.ty.1, reason);
                }
                self.failed_constants.insert(id);
            }
        }
        true
    }

    pub(super) fn metadata_key(&mut self, key: &Spanned<Expr>) -> Option<(MetaKey, Ty)> {
        let ty = self.synthesize(&key.0, &key.1);
        let occurrence = match &key.0 {
            Expr::FieldAccess { field, .. } => &field.1,
            _ => &key.1,
        };
        let resolution = self
            .scopes
            .resolutions()
            .get(&SpanKey::in_module(occurrence, self.current_module_idx));
        if let (Some(Resolution::Def(id)), Ty::Named { head, args }) =
            (resolution, self.normalize_for_use(&ty))
        {
            if let (Some(&key), [value]) = (self.metadata_keys.get(id), args.as_slice()) {
                if head == KnownDecl::MetaKey.head() {
                    return Some((key, value.clone()));
                }
            }
        }
        if ty != Ty::Error {
            self.report_error(
                TypeErrorKind::MetaKey,
                &key.1,
                "expected a `MetaKey<T>` constant".into(),
            );
        }
        None
    }

    pub(super) fn check_metadata_bindings(&mut self, bindings: &[MetaBinding]) {
        let mut seen = HashSet::default();
        for binding in bindings {
            let Some((key, value)) = self.metadata_key(&binding.key) else {
                self.synthesize(&binding.value.0, &binding.value.1);
                continue;
            };
            if !seen.insert(key.identity) {
                self.report_error(
                    TypeErrorKind::MetaDuplicate,
                    &binding.key.1,
                    "this metadata key is already bound in the same `with` expression".into(),
                );
            }
            self.check_against(&binding.value.0, &binding.value.1, &value);
        }
    }
}
