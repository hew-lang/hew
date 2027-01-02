//! Constant declaration lowering.
//!
//! Module constants are type-checked, cycle-checked, and evaluated once by
//! `hew-types` into `typed_constants`. HIR projects each checked `TypedConstant`
//! into ordinary typed HIR expressions.

use super::*;
use hew_types::compile_time::{ConstantValue as HirConstValue, TypedConstant};

impl LowerCtx<'_> {
    pub(super) fn lower_constant_value(
        &mut self,
        value: &HirConstValue,
        ty: &ResolvedTy,
        span: &Span,
        intent: IntentKind,
    ) -> HirExpr {
        let kind = match value {
            HirConstValue::Integer(value) => HirExprKind::Literal(HirLiteral::Integer(*value)),
            HirConstValue::Float(value) => HirExprKind::Literal(HirLiteral::Float(*value)),
            HirConstValue::Duration(value) => HirExprKind::Literal(HirLiteral::Duration(*value)),
            HirConstValue::Bool(value) => HirExprKind::Literal(HirLiteral::Bool(*value)),
            HirConstValue::Char(value) => HirExprKind::Literal(HirLiteral::Char(*value)),
            HirConstValue::Unit => HirExprKind::Literal(HirLiteral::Unit),
            HirConstValue::String(value) => HirExprKind::Literal(HirLiteral::String(value.clone())),
            HirConstValue::Bytes(value) => HirExprKind::Literal(HirLiteral::Bytes(value.clone())),
            HirConstValue::Tuple(elements) => HirExprKind::TupleLiteral {
                elements: elements
                    .iter()
                    .map(|element| self.lower_constant_element(element, span))
                    .collect(),
            },
            HirConstValue::Array(elements) => HirExprKind::ArrayLiteral {
                elements: elements
                    .iter()
                    .map(|element| self.lower_constant_element(element, span))
                    .collect(),
            },
            HirConstValue::Vector(elements) => {
                let elements = elements
                    .iter()
                    .map(|element| self.lower_constant_element(element, span))
                    .collect();
                self.make_sequence_literal(elements, ty, span)
            }
            HirConstValue::Set(elements) => {
                let elements = elements
                    .iter()
                    .map(|element| self.lower_constant_element(element, span))
                    .collect();
                self.make_set_literal(elements, ty, span)
            }
            HirConstValue::Map(entries) => {
                let entries = entries
                    .iter()
                    .map(|(key, value)| {
                        (
                            self.lower_constant_element(key, span),
                            self.lower_constant_element(value, span),
                        )
                    })
                    .collect();
                self.make_map_literal(entries, ty, span)
            }
            HirConstValue::Variant { index, fields } => HirExprKind::MachineVariantCtor {
                machine_name: ty.user_facing().to_string(),
                state_idx: *index,
                payload: (!fields.is_empty()).then(|| {
                    fields
                        .iter()
                        .map(|(name, field)| {
                            (name.clone(), self.lower_constant_element(field, span))
                        })
                        .collect()
                }),
            },
            HirConstValue::Record(fields) => HirExprKind::StructInit {
                name: ty.user_facing().to_string(),
                type_args: Vec::new(),
                fields: fields
                    .iter()
                    .map(|(name, field)| (name.clone(), self.lower_constant_element(field, span)))
                    .collect(),
                base: None,
            },
        };
        HirExpr {
            node: self.ids.node(),
            site: self.ids.site(),
            ty: ty.clone(),
            intent,
            span: span.clone(),
            kind,
        }
    }

    fn lower_constant_element(&mut self, element: &TypedConstant, span: &Span) -> HirExpr {
        self.lower_constant_value(&element.value, &element.ty, span, IntentKind::Read)
    }

    /// First-pass registration of a module-level `const`. Allocates a stable
    /// `ItemId` and records the checker-resolved type so const references
    /// resolve regardless of source order.
    pub(super) fn register_const_entry(&mut self, decl: &ConstDecl, span: &Span, bare: bool) {
        let Some(declaration) = self.source_declaration(span, hew_types::DeclarationKind::Const, 0)
        else {
            return;
        };
        let path = self.defs.path(declaration).to_string();
        let entry = if let Some(entry) = self.source_const_entries.get(&declaration) {
            entry.clone()
        } else {
            let ty = if let Some(constant) = self.typed_constants.get(&declaration) {
                constant.ty.clone()
            } else {
                self.lower_type(&decl.ty)
            };
            ConstEntry {
                id: self
                    .library_item_id(declaration)
                    .unwrap_or_else(|| self.ids.item()),
                ty,
            }
        };
        self.source_const_entries.insert(declaration, entry.clone());
        self.const_registry.insert(path, entry.clone());
        if bare {
            self.const_registry.insert(decl.name.to_string(), entry);
        }
    }

    /// Project a checker-evaluated module constant into ordinary typed HIR.
    pub(super) fn lower_const(
        &mut self,
        decl: &ConstDecl,
        span: std::ops::Range<usize>,
    ) -> Option<crate::node::HirConst> {
        let declaration = self.source_declaration(&span, hew_types::DeclarationKind::Const, 0)?;
        self.lower_item(
            declaration,
            |items| &items.constants,
            |ctx| ctx.build_constant(decl, span, declaration),
        )
    }

    fn build_constant(
        &mut self,
        decl: &ConstDecl,
        span: Span,
        declaration: hew_types::DefId,
    ) -> Option<crate::node::HirConst> {
        let Some(entry) = self.source_const_entries.get(&declaration) else {
            self.diagnostics.push(HirDiagnostic::new(
                HirDiagnosticKind::CheckerBoundaryViolation {
                    name: self.defs.path(declaration).to_string(),
                    reason: "constant declaration has no registered HIR item".into(),
                },
                span,
                "constant registration must preserve the checker declaration",
            ));
            return None;
        };
        let id = entry.id;
        let Some(constant) = self.typed_constants.get(&declaration).cloned() else {
            self.diagnostics.push(HirDiagnostic::new(
                HirDiagnosticKind::CheckerBoundaryViolation {
                    name: self.defs.path(declaration).to_string(),
                    reason: "constant declaration has no checker-evaluated TypedConstant".into(),
                },
                span,
                "constant evaluation must succeed in the checker before HIR lowering",
            ));
            return None;
        };

        let value = self.lower_constant_value(
            &constant.value,
            &constant.ty,
            &decl.value.1,
            IntentKind::Consume,
        );
        Some(crate::node::HirConst {
            id,
            node: self.ids.node(),
            declaration,
            name: decl.name.to_string(),
            ty: constant.ty,
            value,
            span,
        })
    }
}
