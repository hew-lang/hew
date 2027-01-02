//! The method dispatch table: which declaration a method name reaches on a
//! receiver, by the receiver's declaration and the method's owner.

use crate::LayeredMap;
use std::sync::Arc;
type Candidates = Vec<(MethodOwner, DefId)>;

use hew_parser::ast::Symbol;

use crate::{DefId, ReceiverHead, ReceiverInstance, Ty};

/// Whose method a declaration is: the receiver type's own (`impl T`, a type
/// body method) or a trait's (`impl Trait for T`, a materialized default).
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum MethodOwner {
    Inherent,
    Trait(DefId),
}

/// The outcome of selecting a dot-call method (rule R1).
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum MethodSelection {
    /// One method: the inherent one, or the only trait method of the name.
    Unique(MethodOwner, DefId, Option<Vec<Ty>>),
    /// Multiple applicable trait methods, ordered by trait and implementation.
    Ambiguous(Vec<(DefId, DefId)>),
    /// Equally specific inherent methods supplied by distinct packages.
    AmbiguousExtensions(Vec<DefId>),
    /// Only an inherent method that the caller may not see has the name.
    Hidden(DefId),
    Missing,
}

/// Inherent method lookup and a catalogue of declared trait method candidates.
///
/// Trait receiver patterns retain their arguments for inference. The checker
/// proves applicability against its impl rows.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct DispatchTable {
    by_head: LayeredMap<(ReceiverHead, Symbol), Vec<(MethodOwner, DefId)>>,
    specialized: LayeredMap<(ReceiverInstance, Symbol), Vec<(MethodOwner, DefId)>>,
}

/// Keep all providers. Which extensions are in scope depends on the caller.
fn file(entries: &mut Vec<(MethodOwner, DefId)>, owner: MethodOwner, method: DefId) {
    if !entries.contains(&(owner, method)) {
        entries.push((owner, method));
    }
}

impl DispatchTable {
    pub(super) fn freeze(&mut self, mut publish: impl FnMut(Candidates) -> Arc<Candidates>) {
        self.by_head.freeze_with(|_, entries| publish(entries));
        self.specialized.freeze_with(|_, entries| publish(entries));
    }

    pub(super) fn retain_declarations(&mut self, keep: impl Fn(DefId) -> bool) {
        let retain_entry = |entries: &mut Vec<(MethodOwner, DefId)>| {
            entries.retain(|(_, declaration)| keep(*declaration));
            !entries.is_empty()
        };
        self.by_head
            .local_mut()
            .retain(|_, entries| retain_entry(entries));
        self.specialized
            .local_mut()
            .retain(|_, entries| retain_entry(entries));
    }

    /// File a method serving every instance of `head`.
    pub fn insert_generic(
        &mut self,
        head: impl Into<ReceiverHead>,
        owner: MethodOwner,
        name: Symbol,
        method: DefId,
    ) {
        file(
            self.by_head.entry((head.into(), name)).or_default(),
            owner,
            method,
        );
    }

    /// File a method with an explicit receiver pattern or exact instance.
    pub fn insert_specialized(
        &mut self,
        instance: ReceiverInstance,
        owner: MethodOwner,
        name: Symbol,
        method: DefId,
    ) {
        file(
            self.specialized.entry((instance, name)).or_default(),
            owner,
            method,
        );
    }

    /// The traits whose blanket impls give every type a method of this name.
    pub(super) fn blanket_traits(&self, name: Symbol) -> impl Iterator<Item = DefId> + '_ {
        self.by_head
            .get(&(ReceiverHead::Any, name))
            .into_iter()
            .flatten()
            .filter_map(|(owner, _)| match owner {
                MethodOwner::Trait(trait_id) => Some(*trait_id),
                MethodOwner::Inherent => None,
            })
    }

    /// The receiver instances that supply `method`, in declaration order.
    pub(super) fn instances(
        &self,
        head: impl Into<ReceiverHead>,
        method: Symbol,
    ) -> impl Iterator<Item = &ReceiverInstance> {
        let head = head.into();
        let mut instances: Vec<_> = self
            .specialized
            .iter()
            .filter(|((instance, name), _)| instance.head == head && *name == method)
            .map(|((instance, _), entries)| (entries.iter().map(|(_, id)| *id).min(), instance))
            .collect();
        instances.sort_unstable_by_key(|(declaration, _)| *declaration);
        instances.into_iter().map(|(_, instance)| instance)
    }

    /// Find the inherent method, preferring its exact instance if one exists.
    #[must_use]
    pub fn inherent_method(
        &self,
        head: impl Into<ReceiverHead>,
        instance: Option<&ReceiverInstance>,
        name: Symbol,
    ) -> Option<DefId> {
        self.inherent_methods(head, instance, name).next()
    }

    /// Select at one specificity at a time. An exact visible implementation
    /// still wins over a generic implementation of the same method. `Err` names
    /// a method that is there but not visible to the caller.
    pub(super) fn select_inherent(
        &self,
        head: ReceiverHead,
        instance: Option<&ReceiverInstance>,
        name: Symbol,
        imported: impl Fn(DefId) -> bool,
        visible: impl Fn(DefId) -> bool,
    ) -> Result<MethodSelection, Option<DefId>> {
        let exact = instance.and_then(|instance| self.specialized.get(&(instance.clone(), name)));
        let mut hidden = None;
        for entries in [exact, self.by_head.get(&(head, name))]
            .into_iter()
            .flatten()
        {
            let mut found = None;
            let mut conflicts = Vec::new();
            for &(owner, id) in entries.iter().rev() {
                if owner != MethodOwner::Inherent || !imported(id) {
                    continue;
                }
                if !visible(id) {
                    hidden.get_or_insert(id);
                    continue;
                }
                if let Some(first) = found {
                    if conflicts.is_empty() {
                        conflicts.push(first);
                    }
                    conflicts.push(id);
                } else {
                    found = Some(id);
                }
            }
            if !conflicts.is_empty() {
                return Ok(MethodSelection::AmbiguousExtensions(conflicts));
            }
            if let Some(id) = found {
                return Ok(MethodSelection::Unique(MethodOwner::Inherent, id, None));
            }
        }
        Err(hidden)
    }

    pub(super) fn inherent_methods(
        &self,
        head: impl Into<ReceiverHead>,
        instance: Option<&ReceiverInstance>,
        name: Symbol,
    ) -> impl Iterator<Item = DefId> + '_ {
        self.candidates(head, instance, name)
            .filter_map(|(owner, method)| (owner == MethodOwner::Inherent).then_some(method))
    }

    pub(super) fn candidates(
        &self,
        head: impl Into<ReceiverHead>,
        instance: Option<&ReceiverInstance>,
        name: Symbol,
    ) -> impl Iterator<Item = (MethodOwner, DefId)> + '_ {
        let specialized =
            instance.and_then(|instance| self.specialized.get(&(instance.clone(), name)));
        specialized
            .into_iter()
            .flatten()
            .rev()
            .chain(
                self.by_head
                    .get(&(head.into(), name))
                    .into_iter()
                    .flatten()
                    .rev(),
            )
            .copied()
    }

    /// Every method filed for any instance of `head`, specializations
    /// included.
    pub fn methods_of(
        &self,
        head: impl Into<ReceiverHead>,
    ) -> impl Iterator<Item = (Symbol, MethodOwner, DefId)> + '_ {
        let head = head.into();
        let generic = self
            .by_head
            .iter()
            .filter(move |((candidate, _), _)| *candidate == head)
            .flat_map(|((_, name), entries)| {
                entries
                    .iter()
                    .map(move |(owner, method)| (*name, *owner, *method))
            });
        let specialized = self
            .specialized
            .iter()
            .filter(move |((instance, _), _)| instance.head == head)
            .flat_map(|((_, name), entries)| {
                entries
                    .iter()
                    .map(move |(owner, method)| (*name, *owner, *method))
            });
        generic.chain(specialized)
    }

    /// Every filed method across all receiver heads, specializations included.
    pub fn all_methods(&self) -> impl Iterator<Item = (Symbol, MethodOwner, DefId)> + '_ {
        let generic = self.by_head.iter().flat_map(|((_, name), entries)| {
            entries
                .iter()
                .map(move |(owner, method)| (*name, *owner, *method))
        });
        let specialized = self.specialized.iter().flat_map(|((_, name), entries)| {
            entries
                .iter()
                .map(move |(owner, method)| (*name, *owner, *method))
        });
        generic.chain(specialized)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::TypeHead;

    fn ids() -> (TypeHead, DefId, DefId, DefId, DefId) {
        (
            TypeHead::Nominal(crate::NominalHead::new(
                crate::NominalId::for_test("dispatch.T"),
                "dispatch.T",
            )),
            DefId::for_test("dispatch.Show"),
            DefId::for_test("dispatch.Label"),
            DefId::for_test("dispatch.T::show#inherent"),
            DefId::for_test("dispatch.T::show#show"),
        )
    }

    #[test]
    fn trait_declarations_do_not_displace_inherent_methods() {
        let (head, show, _, inherent, via_show) = ids();
        let name = Symbol::intern("show");
        let mut table = DispatchTable::default();
        table.insert_generic(head, MethodOwner::Trait(show), name, via_show);
        table.insert_generic(head, MethodOwner::Inherent, name, inherent);
        assert_eq!(table.inherent_method(head, None, name), Some(inherent));
        assert!(table
            .methods_of(head)
            .any(|entry| entry == (name, MethodOwner::Trait(show), via_show)));
    }

    #[test]
    fn a_specialisation_serves_only_its_instance() {
        let (head, _, _, generic, _) = ids();
        let special = DefId::for_test("dispatch.T$$i64::show");
        let name = Symbol::intern("show");
        let i64_box = ReceiverInstance {
            head: head.into(),
            args: vec![crate::ResolvedTy::I64],
        };
        let bool_box = ReceiverInstance {
            head: head.into(),
            args: vec![crate::ResolvedTy::Bool],
        };
        let mut table = DispatchTable::default();
        table.insert_generic(head, MethodOwner::Inherent, name, generic);
        table.insert_specialized(i64_box.clone(), MethodOwner::Inherent, name, special);
        assert_eq!(
            table.inherent_method(head, Some(&i64_box), name),
            Some(special)
        );
        assert_eq!(
            table.inherent_method(head, Some(&bool_box), name),
            Some(generic)
        );
    }
}
