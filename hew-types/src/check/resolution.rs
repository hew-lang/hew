use super::coerce::cast_is_valid;
#[allow(
    clippy::wildcard_imports,
    reason = "submodules mirror the legacy check namespace during the split"
)]
use super::*;
use crate::BuiltinType;

#[derive(Debug, Clone)]
pub(super) struct QualifiedProjectionCheck {
    base: Ty,
    qualifier: TraitRef,
    span: Span,
    source_module: Option<String>,
    scope_bounds: ParamBounds,
}

/// The canonical lifecycle owner an ALREADY-MINTED identity carries, paired
/// with the module binding that owner is written as
/// (`std.failure.CrashKind` → `failure`).
///
/// The two owners are enumerated, not derived: an identity the checker minted
/// is never re-parsed to recover its parts, because reading
/// `std.failure.CrashKind` as `binding.tail` finds a lexical binding named
/// `std` and rejects the checker's own canonical spelling.
fn canonical_lifecycle_owner_binding(name: &str) -> Option<&'static str> {
    let (owner, _) = crate::source_owned_lifecycle_owner(name)?;
    // Only the CANONICAL spelling is an identity the checker minted. The short
    // binding form (`failure.CrashKind`) the owner table also accepts is an
    // older internal fact, and must still go through the ordinary
    // binding-and-tail resolution below.
    name.strip_prefix(owner.canonical_path)?
        .strip_prefix('.')
        .map(|_| owner.binding)
}

/// One projection walk: the projections it is expanding, and those it has
/// finished. A doubled type names the same projection at each of its leaves.
#[derive(Default)]
struct Projecting {
    active: HashSet<Ty>,
    projected: HashMap<Ty, Ty>,
    /// How many times a projection met itself in progress.
    cuts: usize,
}

impl Checker {
    /// Return the generated discriminator only when the exact enum owner is
    /// backed by a selected canonical std source (or the equivalent recorded
    /// import/prelude authority for the current checker frame).
    pub(super) fn source_authorized_generated_enum_builtin(
        &self,
        name: &str,
    ) -> Option<BuiltinType> {
        let fact = crate::builtin_enums::monomorphic_builtin_enum(name)?;
        if fact.canonical_name != name {
            return None;
        }
        let builtin = crate::lookup_builtin_type(fact.name)?;
        if !crate::builtin_enums::has_exact_monomorphic_builtin_enum_identity(name, Some(builtin)) {
            return None;
        }
        let selected_source =
            self.canonical_std_module_sources.contains(fact.owner)
                || self.in_stdlib_registration
                || self.canonical_lifecycle_import_authority.iter().any(
                    |(importer, _, identity)| importer == &self.current_module && identity == name,
                );
        selected_source.then_some(builtin)
    }

    /// Whether the active compilation is checking a particular embedded
    /// standard-library source module.  This is source provenance, not a
    /// spelling check: it is true for the bundled module registration pass or
    /// for an explicit direct check of that shipped source, and false for user
    /// modules that happen to use a `std.*`-looking name.
    pub(super) fn checking_canonical_stdlib_source(&self, module: &str) -> bool {
        self.in_stdlib_registration
            || (self.current_module.as_deref() == Some(module)
                && self.canonical_std_module_sources.contains(module))
            || self.canonical_std_root_sources.contains(module)
    }

    /// Resolve a compiler-known nominal discriminator only after the source
    /// owner has already been selected. Qualified spellings are presentation
    /// aliases unless either the module binding points at a canonical shipped
    /// stdlib source or no source declaration exists (catalog-only carriers).
    /// This prevents `import user::stream as stream` and user modules named
    /// `std.stream` from minting Stream/Sink executable authority.
    pub(super) fn resolved_builtin_type(&self, name: &str) -> Option<BuiltinType> {
        if let Some((owner, leaf)) = name.rsplit_once('.') {
            if let Some(builtin) = BuiltinType::from_encoding_value_source(owner, leaf) {
                return self
                    .canonical_std_module_sources
                    .contains(owner)
                    .then_some(builtin);
            }
        }
        let candidate = match name {
            "std.builtins.VecIter" => Some(BuiltinType::VecIter),
            "std.builtins.HashMapIter" => Some(BuiltinType::HashMapIter),
            _ => crate::lookup_builtin_type(name),
        }?;
        let Some((surface_owner, _)) = name.rsplit_once('.') else {
            // Synthetic cursor discriminants are compiler-produced, but their
            // bare public spelling is also the annotation surface for values
            // returned by `iter()`. Admit that spelling only when the lexical
            // source has not declared its own same-named type. The shipped
            // stdlib registration and its exact canonical module remain
            // authoritative for their private cursor declarations.
            if matches!(candidate, BuiltinType::VecIter | BuiltinType::HashMapIter)
                && !self.in_stdlib_registration
                && !self.current_module.as_deref().is_some_and(|module| {
                    module == "std.builtins" && self.canonical_std_module_sources.contains(module)
                })
                && (self.local_type_defs.contains(name) || self.source_type_defs.contains(name))
            {
                return None;
            }
            return Some(candidate);
        };
        let canonical_owner = self
            .module_import_bindings
            .get(&(
                self.current_module.clone(),
                self.current_module_idx,
                surface_owner.to_string(),
            ))
            .map_or(surface_owner, String::as_str);
        let canonical_source = self.canonical_std_module_sources.contains(canonical_owner);
        let lifecycle_authorized =
            crate::lookup_source_owned_lifecycle_type(name).is_some()
                && self.canonical_lifecycle_import_authority.iter().any(
                    |(importer, _, identity)| importer == &self.current_module && identity == name,
                );
        if canonical_source || lifecycle_authorized || self.in_stdlib_registration {
            return Some(candidate);
        }
        // Catalog-only qualified carriers remain available when no source
        // declaration owns the exact identity. An exact user declaration is
        // always source-owned and cannot inherit the catalog discriminator.
        (!self.type_def_spans.contains_key(name)).then_some(candidate)
    }

    /// Canonicalize a qualified lifecycle type through the current importer's
    /// whole-module binding.  The returned binding is the lexical qualifier
    /// that must be marked used (`f` in `f.CrashNotification`); the canonical
    /// identity always retains the full std source owner
    /// (`std.failure.CrashNotification`).
    pub(super) fn canonical_source_lifecycle_type_name(
        &self,
        name: &str,
    ) -> Option<(String, String)> {
        // An ALREADY-MINTED identity is never re-parsed as `binding.tail`.
        // Once a whole-module alias has been resolved to
        // `std.failure.CrashKind`, splitting it again reads `std` as a lexical
        // module binding, finds none, and rejects the checker's own canonical
        // spelling. Credit the binding that PROVED the identity instead; with no
        // proof, name the owner leaf so the scope gate below still fails closed.
        if let Some(owner_binding) = canonical_lifecycle_owner_binding(name) {
            if crate::lookup_source_owned_lifecycle_type(name).is_some() {
                let binding = self.lexical_binding_for_lifecycle_identity(name, owner_binding);
                return Some((name.to_string(), binding));
            }
        }
        let (binding, tail) = name.split_once('.')?;
        let bare = tail.split_once("::").map_or(tail, |(ty, _)| ty);
        let owner = match self
            .module_import_bindings
            .get(&(
                self.current_module.clone(),
                self.current_module_idx,
                binding.to_string(),
            ))
            .map(String::as_str)
        {
            Some("std.failure") => "std.failure",
            Some("std.link_monitor") => "std.link_monitor",
            Some(_) => return None,
            None => match binding {
                "failure" => "std.failure",
                "link_monitor" => "std.link_monitor",
                _ => binding,
            },
        };
        let canonical = format!("{owner}.{bare}");
        crate::lookup_source_owned_lifecycle_type(&canonical)
            .map(|_| (canonical, binding.to_string()))
    }

    /// The lexical spelling that proves a canonical lifecycle identity in the
    /// module being checked — the whole-module alias or bound name recorded by
    /// the source-path-proven import authority. Deterministic when an identity
    /// was reached through more than one binding. With no proof it falls back to
    /// the owner's own module binding, which grants nothing on its own, so an
    /// unproven use stays unauthorized at the scope gate.
    fn lexical_binding_for_lifecycle_identity(
        &self,
        name: &str,
        owner_binding: &'static str,
    ) -> String {
        self.canonical_lifecycle_import_authority
            .iter()
            .filter(|(importer, _, identity)| importer == &self.current_module && identity == name)
            .map(|(_, binding, _)| binding)
            .min()
            .cloned()
            .unwrap_or_else(|| owner_binding.to_string())
    }

    /// Whether this source-owned lifecycle identity is available from the
    /// module currently being checked.  `type_defs` is intentionally not part
    /// of this proof: it is a program-global declaration table, so a sibling
    /// or transitive import must not authorize this module's qualified use.
    pub(super) fn source_lifecycle_identity_is_in_scope(&self, name: &str, binding: &str) -> bool {
        if crate::lookup_source_owned_lifecycle_type(name).is_none() {
            return false;
        }

        if let Some((owner, _)) = name.rsplit_once('.') {
            if self.checking_canonical_stdlib_source(owner) {
                return true;
            }
        }

        // This is deliberately independent of `type_visibility` and the
        // ordinary import maps. Those registries describe source spelling and
        // can legitimately contain a user-backed module named `std.failure`.
        // Only this source-path-proven authority may mint a lifecycle identity.
        self.canonical_lifecycle_import_authority.contains(&(
            self.current_module.clone(),
            binding.to_string(),
            name.to_string(),
        ))
    }

    /// Apply lifecycle import authority to a value-level record/enum path.
    ///
    /// Returns `Ok(None)` for an ordinary source path, `Ok(Some(canonical))`
    /// for an authorized lifecycle path, and `Err(())` after reporting an
    /// unauthorized lifecycle construction/reference.  Both module-qualified
    /// paths (`f.DownReason::Crashed`) and type-qualified paths
    /// (`DownReason::Crashed`) pass through this seam.
    pub(super) fn canonicalize_source_lifecycle_value_path(
        &mut self,
        path: &str,
        span: &Span,
    ) -> Result<Option<String>, ()> {
        let type_surface = path.split_once("::").map_or(path, |(ty, _)| ty);
        let suffix = path.strip_prefix(type_surface).unwrap_or_default();

        let resolved = if type_surface.contains('.') {
            self.canonical_source_lifecycle_type_name(type_surface)
        } else if !self.local_type_defs.contains(type_surface)
            && !self.source_type_defs.contains(type_surface)
            && crate::lookup_source_owned_lifecycle_type(type_surface).is_some()
        {
            let canonical = self.published_bare_type_qualified(type_surface);
            canonical.and_then(|canonical| {
                crate::lookup_source_owned_lifecycle_type(&canonical)?;
                let owner = canonical.split_once('.')?.0;
                let binding = if self.unqualified_to_module.contains_key(&(
                    self.current_module.clone(),
                    self.current_module_idx,
                    type_surface.to_string(),
                )) {
                    type_surface.to_string()
                } else {
                    owner.to_string()
                };
                Some((canonical, binding))
            })
        } else {
            None
        };

        let Some((canonical, binding)) = resolved else {
            // A bare lifecycle type-qualified path is recognizable even when
            // no import published it. Reject it here instead of allowing the
            // program-global constructor table to supply authority.
            if !type_surface.contains('.')
                && !self.local_type_defs.contains(type_surface)
                && !self.source_type_defs.contains(type_surface)
                && crate::lookup_source_owned_lifecycle_type(type_surface).is_some()
            {
                self.report_error_with_suggestions(
                    TypeErrorKind::UndefinedType,
                    span,
                    format!("unknown type `{type_surface}`"),
                    vec![format!(
                        "import the owning module before using `{type_surface}`"
                    )],
                );
                return Err(());
            }
            return Ok(None);
        };

        if !self.in_stdlib_registration
            && !self.source_lifecycle_identity_is_in_scope(&canonical, &binding)
        {
            self.report_error_with_suggestions(
                TypeErrorKind::UndefinedType,
                span,
                format!("unknown type `{type_surface}`"),
                vec![format!(
                    "import the owning module before using `{type_surface}`"
                )],
            );
            return Err(());
        }
        self.resolve_import_use(Ident::new(&binding));
        Ok(Some(format!("{canonical}{suffix}")))
    }

    /// The QUALIFIED identity (`owner.Name`) a bare TYPE reference resolves to
    /// when exactly one imported module PUBLISHED the bare binding into the
    /// current importer and a qualified def for it is registered; `None`
    /// otherwise (local name, builtin, zero/ambiguous publishers, or no
    /// qualified def).
    ///
    /// Binding a published bare reference to its owner's qualified identity is
    /// what keeps two modules' same-bare-name types from collapsing onto one
    /// last-write-wins bare key in the downstream record-layout / field-order
    /// registry. The C1 layout authority shortens the qualifier back to bare on
    /// a non-colliding lookup, so a single-module reference is unaffected.
    /// The declaration a SOURCE type spelling mints in the module being
    /// checked.
    ///
    /// One answer, used both by the scope gates that guard the mint and by the
    /// mint itself, so a gate can never be computed from a different rung than
    /// the identity it guards — the failure that let an unimported lifecycle
    /// payload past its source-authority check.
    ///
    /// The single-publisher rung comes first: a bare name exactly one imported
    /// module published binds to that owner's qualified identity, so two
    /// modules' same-bare-name types cannot collapse onto one last-write-wins
    /// key in the downstream layout registries. Everything else resolves
    /// through the shared ladder every other producer uses, which is what makes
    /// a spelling an import bound (`CrashNotification`, or `ExitNote` for an
    /// aliased opt-in) carry the same owner here as in an extern contract or a
    /// registry signature.
    pub(super) fn source_nominal_declaration(&self, name: &str) -> Option<String> {
        if let Some(published) = self.published_bare_type_qualified(name) {
            return Some(published);
        }
        // A declaration in the active source scope owns its bare spelling,
        // including a spelling that the generated prelude also publishes.
        // Resolve it before the builtin catalog so `Delivery.Idle` selects a
        // root `enum Delivery` rather than `std.builtins.Delivery`.
        if !name.contains('.') && self.local_type_defs.contains(name) {
            if let Some(module) = self.current_module_identity() {
                let local = format!("{module}.{name}");
                if self.is_registered_nominal_path(&local) || self.known_types.contains(&local) {
                    return Some(local);
                }
            }
            if !self.in_stdlib_registration {
                return Some(name.to_string());
            }
        }
        // An unqualified builtin keeps its compiler identity unless lexical
        // source authority above explicitly published a same-named type. A
        // private declaration pre-registered from another module is present in
        // the global declaration ladder for that module's own body; it is not
        // an importer binding and must not replace `Result`, `Option`, or any
        // other builtin in an unrelated module.
        if crate::lookup_builtin_type(name).is_some() || builtin_named_type(name).is_some() {
            return None;
        }
        // A directory module checks every peer body in the assembled module's
        // lexical namespace while retaining the peer file as source provenance.
        // Prefer that module-local declaration before the file-oriented nominal
        // ladder: the latter exists for ABI declarations that must retain their
        // minting file identity, whereas ordinary source types are registered
        // under the assembled module owner.
        if !name.contains('.') && self.local_type_defs.contains(name) {
            if let Some(module) = self.current_module_identity() {
                let local = format!("{module}.{name}");
                if self.is_registered_nominal_path(&local) || self.known_types.contains(&local) {
                    return Some(local);
                }
            }
        }
        let declaration = self.resolve_nominal_declaration(NominalOrigin::Lexical, name)?;
        // Compiler catalog nominals keep their own namespace. `Location`,
        // `NodeId` and the other entries the compiler declares in
        // `std.builtins` ARE their catalog discriminator; the downstream
        // value-class and layout tables know them by that bare spelling alone,
        // so qualifying one to `std.builtins.Location` renames a type nothing
        // downstream can look up. Leave it as written.
        if declaration
            .strip_prefix("std.builtins.")
            .is_some_and(|leaf| leaf == name)
        {
            return None;
        }
        Some(declaration)
    }

    pub(super) fn published_bare_type_qualified(&self, name: &str) -> Option<String> {
        if self.local_type_defs.contains(name) || self.source_type_defs.contains(name) {
            return None;
        }
        // A published source binding outranks the builtin catalog. This is
        // load-bearing for `import foo::{ Receiver }` and flattened file
        // imports: the binding names `foo.Receiver`, not the runtime channel
        // endpoint merely because its bare spelling is builtin-shaped.
        let identities = self.published_bare_type_owners.get(&(
            self.current_module.clone(),
            self.current_module_idx,
            name.to_string(),
        ))?;
        if identities.len() != 1 {
            return None;
        }
        // The stored value IS the owner-qualified SOURCE identity
        // (`owner.OriginalName`). For an aliased opt-in (`import m::{ T as U }`)
        // the binding `U` records `m.T`, so a bare `U` binds to `m.T` — never a
        // reconstructed `m.U` that would name the wrong (or a non-existent) type.
        let qualified = identities.iter().next()?;
        self.is_registered_nominal_path(qualified)
            .then(|| qualified.clone())
    }

    /// Check a module-qualified spelling against the declarations of that
    /// namespace. Machine event types are members of their machine.
    pub(super) fn is_registered_nominal_path(&self, path: &str) -> bool {
        self.nominal_at_path(path)
            .is_some_and(|id| self.type_defs.contains_key(&id))
    }

    /// Resolve an owner-qualified spelling in the inventoried module namespace.
    /// A bare path names an item of the root unit.
    pub(super) fn nominal_at_path(&self, path: &str) -> Option<crate::NominalId> {
        let mut prefixes = path.rmatch_indices('.');
        let qualified = prefixes.find_map(|(separator, _)| {
            let module = self.defs.module_for_path(&path[..separator])?;
            Some((module, &path[separator + 1..]))
        });
        let (module, name) =
            qualified.or_else(|| self.defs.root_module().map(|root| (root, path)))?;
        if let Some(machine) = name.strip_suffix(".Event") {
            self.nominal_in_module(module, Ident::new(machine))
                .and_then(|id| self.machine_event(id))
        } else {
            self.nominal_in_module(module, Ident::new(name))
        }
    }

    /// Resolve a bare nominal in the current file, including selected imports.
    pub(super) fn nominal_in_scope(&self, name: Ident) -> Option<crate::NominalId> {
        let site = self.scope_site()?;
        match self.scopes.type_head(&self.env, site, name)? {
            scope::Resolution::Nominal(id) => Some(id),
            scope::Resolution::Builtin(builtin) => self.defs.builtin_declaration(builtin),
            _ => None,
        }
    }

    /// The owner-qualified canonical identity a `Ty::Named` NAME denotes, for
    /// nominal-equality comparison at the unification boundary — or `None` when
    /// the name is already at its canonical identity and must be left as written.
    ///
    /// This mirrors the `resolved_name` cascade in
    /// `resolve_type_expr_tracking_holes` (a root-local declaration keeps its
    /// bare identity; a single-publisher bare name qualifies to its owner; an
    /// otherwise-unambiguous `known_types` suffix match qualifies to that
    /// carrier) but is READ-ONLY: it never reports the qualified-by-default
    /// scope error, because the caller is comparing two ALREADY-resolved types,
    /// not resolving a fresh reference.
    ///
    /// Why the checker canonicalizes here instead of trusting a context-free
    /// suffix compare: a bare name and a module-qualified name
    /// sharing a final segment may name the SAME definition (a prelude stdlib
    /// type reached bare — `MonitorRef` ↔ `link_monitor.MonitorRef` — or a
    /// single-publisher import) or DIFFERENT ones (a root-local `Widget` vs an
    /// imported `widgeti8.Widget`). Only the checker's resolution tables can
    /// tell them apart; mapping both compared names to this identity before an
    /// EXACT compare accepts the former and rejects the latter.
    pub(super) fn canonical_nominal_name(&self, name: &str) -> Option<String> {
        // A qualified spelling may still use a lexical module binding or the
        // declaring module's short self-qualifier.  Resolve that surface once
        // to its full source owner before treating it as an identity.  This is
        // what makes `channel.Sender` inside `std.channel` and `net.NetError`
        // inside a module importing `std.net` equal to the corresponding full
        // identities without ever collapsing unrelated same-leaf types.
        if let Some((surface_owner, short)) = name.rsplit_once('.') {
            if let Some(canonical_owner) = self.module_import_bindings.get(&(
                self.current_module.clone(),
                self.current_module_idx,
                surface_owner.to_string(),
            )) {
                let canonical = format!("{canonical_owner}.{short}");
                if self.is_registered_nominal_path(&canonical)
                    || self.known_types.contains(&canonical)
                    || self.canonical_std_module_sources.contains(canonical_owner)
                {
                    return Some(canonical);
                }
            }
            if let Some(canonical) = self.canonical_current_module_qualified_type_name(name) {
                return Some(canonical);
            }
            // A fully-qualified spelling with no proven lexical alias is
            // already an exact nominal identity.
            return None;
        }
        // A generated monomorphic builtin enum has exactly one identity: the
        // catalog's `canonical_name`, which the resolver already stamps onto
        // every annotation, field and variant payload naming it. A bare
        // source spelling reaching here names that same declaration unless a
        // local declaration shadows it, checked next.
        if !self.local_type_defs.contains(name) {
            if let Some(canonical) =
                crate::builtin_enums::canonical_monomorphic_builtin_enum_identity(name)
            {
                return (canonical != name).then(|| canonical.to_string());
            }
        }
        // A root-local declaration keeps its bare identity: it is a DISTINCT
        // nominal type from any imported `owner.Name` sharing the bare spelling.
        // A non-root module's local declaration, however, must retain that
        // module owner at cross-module handoff.  Bodies are checked with the
        // declaration available under its bare source spelling, while HIR/MIR
        // layout registries key the same declaration as `owner.Name`.
        if self.local_type_defs.contains(name) {
            let module = self.current_module.as_deref()?;
            let qualified = format!("{module}.{name}");
            if self.is_registered_nominal_path(&qualified) || self.known_types.contains(&qualified)
            {
                return Some(qualified);
            }
            // Lexical declaration authority blocks every foreign owner, but
            // it does not manufacture a qualified registry identity. Leave
            // the spelling bare until the local declaration's exact entry
            // exists; critically, do not fall through to a unique imported
            // same-leaf owner.
            return None;
        }
        if self.source_type_defs.contains(name) {
            if let Some(module) = self.current_module.as_deref() {
                let qualified = format!("{module}.{name}");
                if self.is_registered_nominal_path(&qualified)
                    || self.known_types.contains(&qualified)
                {
                    return Some(qualified);
                }
                // Registration scopes can retain a bare source-name seed
                // while finalizing an expression authored in a sibling
                // module.  It is not authority for `{current_module}.{name}`
                // unless that exact declaration exists; continue to the
                // proven import/unique-owner paths below (for example
                // `NetError` in `std.net.tls` resolves through its `net`
                // binding to `std.net.NetError`).
            } else {
                return None;
            }
        }
        // Root expressions may carry a compiler builtin through a bare
        // source-facing declaration name. Its builtin
        // discriminator is established before lowering; qualifying that
        // presentation through the general unique-owner fallback would turn
        // it into a source nominal after the lexical authority has gone away.
        // Non-root stdlib bodies keep their owner through the branch above.
        if self.current_module.is_none() && crate::lookup_builtin_type(name).is_some() {
            return None;
        }
        // Exactly one module published this bare name → its owner-qualified
        // source identity (single-publisher user imports).
        if let Some(qualified) = self.published_bare_type_qualified(name) {
            return Some(qualified);
        }
        // Otherwise qualify to a UNIQUE registered owner: a module-qualified
        // `type_defs` / `known_types` key whose final segment matches and whose
        // module prefix is a known import. This recovers the owner of a bare
        // name that arrived from another module's frame — e.g. a callee's return
        // type `Result<Vec<Box>, _>` spelled bare in the defining module
        // `nestbox`, compared in the importer against `nestbox.Box`, or a prelude
        // stdlib type reached bare (`MonitorRef` → `link_monitor.MonitorRef`).
        // Ambiguous (>1 owner) or none → leave bare and let the exact / builtin
        // compare fail closed (a genuinely ambiguous bare reference is a
        // resolution error, not something to silently pick a winner for).
        match self.registered_type_owners(name).as_slice() {
            [only] => Some(only.clone()),
            _ => None,
        }
    }

    /// Every distinct module-qualified declaration owner registered for a bare
    /// leaf `name`, collapsed through proven owner bindings so compatibility
    /// and canonical registrations of one declaration count once.
    fn registered_type_owners(&self, name: &str) -> Vec<String> {
        let mut owners: Vec<&str> = self
            .type_defs
            .keys()
            .map(|id| self.defs.path(id.declaration()))
            .chain(self.known_types.iter().map(String::as_str))
            .filter(|qualified| {
                qualified
                    .rsplit_once('.')
                    // The declaration tables are themselves the ownership
                    // proof. `self.modules` is an import-facing subset and
                    // intentionally omits some direct stdlib roots, which
                    // made their body-local enum arms survive the output
                    // boundary bare even when there was exactly one declared
                    // owner.
                    .is_some_and(|(_, short)| short == name)
            })
            .collect();
        owners.sort_unstable();
        owners.dedup();
        // Compatibility and canonical registrations can name the same source
        // declaration (for example `net.NetError` and `std.net.NetError`).
        // Collapse them through their already-proven owner bindings before
        // deciding whether the bare leaf is ambiguous; counting those two
        // spellings separately left a branch constructor bare while its join
        // carried the canonical result owner.
        let mut canonical_owners: Vec<String> = owners
            .into_iter()
            .map(|owner| {
                self.canonical_nominal_name(owner)
                    .unwrap_or_else(|| owner.to_string())
            })
            .collect();
        canonical_owners.sort_unstable();
        canonical_owners.dedup();
        canonical_owners
    }

    /// Resolve the exact source owner written before a variant surface's final
    /// dot. Imported type aliases and a declaration's own lexical module leaf
    /// are projected to the checker-owned nominal identity here; no leaf-only
    /// scan is permitted.
    fn canonical_variant_surface_owner(&self, surface_owner: &str, expected_ty: &Ty) -> String {
        if let Some(canonical) = self.import_type_name_aliases.get(&(
            self.current_module.clone(),
            self.current_module_idx,
            surface_owner.to_string(),
        )) {
            return canonical.clone();
        }

        let dotted = surface_owner.to_string();
        if !dotted.contains('.') {
            if let Some(expected) = expected_ty.type_name() {
                if let Some(owner) = self.current_module_identity() {
                    let local = format!("{owner}.{dotted}");
                    if local == expected
                        && (self.is_registered_nominal_path(&local)
                            || self.known_types.contains(&local))
                    {
                        return local;
                    }
                }
                // A qualified enum pattern is checked against an already
                // resolved scrutinee.  That expected nominal is sufficient
                // authority for its own bare source leaf (for example a
                // `Result<_, std.encoding.value.ParseError>` arm written as
                // `ParseError::Invalid(_)` after `import std::encoding::yaml`).
                // This is not a leaf-name lookup: the returned identity is the
                // exact expected owner, and a local or explicitly published
                // bare type has already claimed the spelling above.
                if expected
                    .rsplit_once('.')
                    .is_some_and(|(_, short)| short == dotted)
                    && !self.local_type_defs.contains(&dotted)
                    && !self.source_type_defs.contains(&dotted)
                {
                    return expected.to_string();
                }
            }
        }

        if let Some(canonical) = self.canonical_nominal_name(&dotted) {
            return canonical;
        }

        dotted
    }

    /// Whether a qualified variant surface names `expected_ty`'s exact nominal
    /// owner. An unqualified variant has no owner to validate and is resolved
    /// only inside the already-selected expected definition.
    pub(super) fn variant_surface_owner_matches(
        &self,
        surface_name: &str,
        expected_ty: &Ty,
    ) -> bool {
        let Some((surface_owner, _)) = surface_name.rsplit_once("::") else {
            return true;
        };

        let expected = match expected_ty {
            Ty::Named {
                head: crate::TypeHead::Builtin(BuiltinType::Option),
                ..
            } => "Option".to_string(),
            Ty::Named {
                head: crate::TypeHead::Builtin(BuiltinType::Result),
                ..
            } => "Result".to_string(),
            // Preserve an already-resolved full source owner here.  The
            // strict comparison helper intentionally renders a declaration's
            // own full spelling as its short source spelling for collision
            // diagnostics, but variant-surface ownership compares against the
            // full key produced by `canonical_variant_surface_owner`.
            Ty::Named { head, .. } => self
                .canonical_nominal_name(head.registry_key())
                .unwrap_or_else(|| head.registry_key().to_string()),
            _ => return false,
        };
        self.canonical_variant_surface_owner(surface_owner, expected_ty) == expected
    }

    /// Whether the owner segments of an origin-preserving pattern path name
    /// `expected_ty`'s exact nominal owner. This keeps parsed segments as the
    /// lookup carrier instead of manufacturing a separator-composed key.
    pub(super) fn variant_path_owner_matches(
        &self,
        path: &hew_parser::ast::Path,
        expected_ty: &Ty,
    ) -> bool {
        let Some((_, owner_segments)) = path.segments.split_last() else {
            return false;
        };
        if owner_segments.is_empty() {
            return true;
        }

        let expected = match expected_ty {
            Ty::Named {
                head: crate::TypeHead::Builtin(BuiltinType::Option),
                ..
            } => "Option",
            Ty::Named {
                head: crate::TypeHead::Builtin(BuiltinType::Result),
                ..
            } => "Result",
            Ty::Named { head, .. } => head.registry_key(),
            _ => return false,
        };
        let expected_canonical = self
            .canonical_nominal_name(expected)
            .unwrap_or_else(|| expected.to_string());

        let surface_components_match = |surface: &str| {
            surface
                .split(['.', ':'])
                .filter(|component| !component.is_empty())
                .eq(owner_segments
                    .iter()
                    .map(|(segment, _)| segment.name.as_str()))
        };
        if self
            .import_type_name_aliases
            .iter()
            .any(|((module, file, surface), canonical)| {
                module == &self.current_module
                    && *file == self.current_module_idx
                    && surface_components_match(surface)
                    && canonical == &expected_canonical
            })
        {
            return true;
        }

        let expected_segments: Vec<&str> = expected_canonical.split('.').collect();
        if owner_segments
            .split_first()
            .is_some_and(|(module_binding, nested_owner)| {
                self.module_import_bindings
                    .get(&(
                        self.current_module.clone(),
                        self.current_module_idx,
                        module_binding.0.to_string(),
                    ))
                    .is_some_and(|canonical_module| {
                        canonical_module
                            .split('.')
                            .chain(
                                nested_owner
                                    .iter()
                                    .map(|(segment, _)| segment.name.as_str()),
                            )
                            .eq(expected_segments.iter().copied())
                    })
            })
        {
            return true;
        }

        if expected_segments.iter().copied().eq(owner_segments
            .iter()
            .map(|(segment, _)| segment.name.as_str()))
        {
            return true;
        }

        if owner_segments.len() == 1
            && expected_segments.last().copied()
                == owner_segments
                    .first()
                    .map(|(segment, _)| segment.name.as_str())
            && !self
                .local_type_defs
                .contains(owner_segments[0].0.name.as_str())
            && !self
                .source_type_defs
                .contains(owner_segments[0].0.name.as_str())
        {
            return true;
        }

        self.current_module_identity().is_some_and(|module| {
            module
                .split('.')
                .chain(
                    owner_segments
                        .iter()
                        .map(|(segment, _)| segment.name.as_str()),
                )
                .eq(expected_segments.iter().copied())
        })
    }

    /// Canonicalize a type spelling that uses the current module's *declared
    /// lexical leaf* as a qualifier.  Module graph identity is full-path, so
    /// while checking `hew.selfqualtype` the source spelling
    /// `selfqualtype.Meter` denotes `hew.selfqualtype.Meter` — not a separate
    /// owner named only `selfqualtype`.
    ///
    /// This is deliberately narrower than a final-segment comparison.  A
    /// nested module such as `left.render` does not thereby acquire an
    /// unproven `render.Box` self-alias: the exact full current-owner type must
    /// already be registered.  An explicit import binding is resolved before
    /// this helper runs, so an intentionally imported foreign `selfqualtype`
    /// binding retains that foreign owner.
    fn canonical_current_module_qualified_type_name(&self, name: &str) -> Option<String> {
        let canonical =
            crate::current_module_qualified_type_candidate(self.current_module.as_deref(), name)?;
        (self.is_registered_nominal_path(&canonical)
            || self.known_types.contains(&canonical)
            || self
                .lookup_declaration(&canonical)
                .is_some_and(|declaration| self.type_aliases.contains_key(&declaration))
            || self.type_visibility.contains_key(&canonical))
        .then_some(canonical)
    }

    /// Whether a bare TYPE reference is in scope for the current module because
    /// the module being checked declares (and exports) this type itself — a
    /// same-owner self-reference, which is not cross-module and must not route
    /// through the owner-qualified import-visibility gate. An actor field
    /// `let inner: Inner;` in the same file that declares `Inner` is always in
    /// scope; the gate exists for a reference to ANOTHER module's type a plain
    /// `import` did not publish unqualified, so gating a module against its own
    /// declaration is the over-fire. A genuinely cross-module bare reference
    /// matches this not at all and stays gated.
    fn bare_type_reference_in_own_scope(&self, owner_modules: &[&str]) -> bool {
        self.current_module
            .as_deref()
            .is_some_and(|current| owner_modules.contains(&current))
    }

    /// Fail closed on a bare TYPE reference whose qualified-by-default scope is
    /// ill-formed: more than one imported module *published* the bare name
    /// (ambiguous), or one or more modules export it but none published it (not
    /// in scope under qualified-by-default). Reports the appropriate diagnostic
    /// and returns `true`; returns `false` (no report) when the bare name is
    /// well-formed — local, a builtin, or published by exactly one module.
    ///
    /// Shared by the type-position resolver (`resolve_type_expr`) and the bare
    /// record constructor (`check_struct_init`) so `fn f(x: Gadget)` and
    /// `Gadget { … }` reject the same ill-formed cases identically rather than
    /// the constructor silently binding a last-write-wins bare def.
    #[expect(
        clippy::too_many_lines,
        reason = "one cohesive scope gate with a diagnostic branch per ill-formed case"
    )]
    pub(super) fn report_bare_type_scope_error(&mut self, name: &str, span: &Span) -> bool {
        // While registering shipped stdlib declarations, their own source
        // member signatures are being collected before normal importer-scope
        // bindings exist. That registration pass supplies the declaration
        // authority; user-written references still take the guarded path.
        if self.in_stdlib_registration {
            return false;
        }
        if self.local_type_defs.contains(name) || self.source_type_defs.contains(name) {
            return false;
        }
        // Compiler-intrinsic builtin surfaces resolve regardless of import.
        // Source-layout lifecycle payloads deliberately do not: their catalog
        // discriminator is ABI metadata, not lexical authority. They must flow
        // through the ordinary published-binding path below.
        if crate::lookup_builtin_type(name).is_some_and(|builtin| !builtin.requires_source_import())
            || builtin_named_type(name).is_some()
        {
            return false;
        }
        let mut owner_modules: Vec<&str> = self
            .module_type_exports
            .iter()
            .filter(|(_, exports)| exports.contains(name))
            .map(|(module, _)| module.as_str())
            .collect();
        owner_modules.sort_unstable();
        owner_modules.dedup();
        if self.bare_type_reference_in_own_scope(&owner_modules) {
            return false;
        }
        // Each published entry is the owner-qualified SOURCE identity
        // (`owner.OriginalName`) — the spelling that disambiguates an aliased
        // opt-in. Used directly as the candidate suggestion; no reconstruction
        // from `{owner}.{name}`, which would mis-name an alias's source type.
        let published_identities: Vec<String> = self
            .published_bare_type_owners
            .get(&(
                self.current_module.clone(),
                self.current_module_idx,
                name.to_string(),
            ))
            .map(|identities| identities.iter().cloned().collect())
            .unwrap_or_default();
        if published_identities.is_empty()
            && owner_modules.is_empty()
            && crate::lookup_source_owned_lifecycle_type(name).is_some()
        {
            let span_key = SpanKey::in_module(span, self.current_module_idx);
            if self
                .reported_undefined_named_types
                .insert((name.to_string(), span_key))
            {
                self.report_error_with_suggestions(
                    TypeErrorKind::UndefinedType,
                    span,
                    format!("unknown type `{name}`"),
                    vec![format!(
                        "import the lifecycle type explicitly, e.g. `import std.{}.{{ {name} }}`",
                        if matches!(
                            crate::lookup_source_owned_lifecycle_type(name),
                            Some(
                                crate::BuiltinType::CrashNotification
                                    | crate::BuiltinType::CrashKind
                            )
                        ) {
                            "failure"
                        } else {
                            "link_monitor"
                        }
                    )],
                );
            }
            return true;
        }
        if published_identities.len() > 1 {
            let mut candidates: Vec<String> = published_identities.clone();
            candidates.sort();
            self.report_error_with_suggestions(
                TypeErrorKind::AmbiguousType,
                span,
                format!(
                    "ambiguous type `{name}`: published bare by {} imported modules",
                    published_identities.len()
                ),
                candidates
                    .iter()
                    .map(|c| format!("qualify the reference, e.g. `{c}`"))
                    .collect(),
            );
            return true;
        }
        if published_identities.is_empty() && !owner_modules.is_empty() {
            let mut suggestions: Vec<String> = Vec::new();
            for owner in &owner_modules {
                suggestions.push(format!("qualify the reference, e.g. `{owner}.{name}`"));
                suggestions.push(format!(
                    "or opt in to the bare name: `import {owner}.{{ {name} }}`"
                ));
            }
            let detail = if owner_modules.len() == 1 {
                format!("module `{}`", owner_modules[0])
            } else {
                format!("modules {}", owner_modules.join(", "))
            };
            self.report_error_with_suggestions(
                TypeErrorKind::UndefinedType,
                span,
                format!(
                    "type `{name}` is not in scope; it is exported by {detail} \
                     but a plain `import` does not publish it unqualified"
                ),
                suggestions,
            );
            return true;
        }
        false
    }

    #[expect(
        clippy::too_many_lines,
        reason = "trait-object bound validation keeps associated-type diagnostics in one pass"
    )]
    fn resolve_trait_object_bound(
        &mut self,
        bound: &hew_parser::ast::TraitBound,
        span: &Span,
        hole_vars: &mut Vec<TypeVar>,
        context: TypeResolutionContext,
    ) -> crate::ty::TraitObjectBound {
        let args = bound.type_args.as_ref().map_or(vec![], |ta| {
            ta.iter()
                .map(|t| self.resolve_type_expr_tracking_holes_with_context(t, hole_vars, context))
                .collect()
        });
        let mut assoc_bindings = Vec::with_capacity(bound.assoc_type_bindings.len());
        let mut seen_assoc = HashSet::default();
        for binding in &bound.assoc_type_bindings {
            let ty =
                self.resolve_type_expr_tracking_holes_with_context(&binding.ty, hole_vars, context);
            if !seen_assoc.insert(binding.name.to_string()) {
                self.report_error(
                    TypeErrorKind::DynBound,
                    span,
                    format!(
                        "duplicate associated type binding `{}` in `dyn {}`. Keep only one binding",
                        binding.name, bound.path
                    ),
                );
                continue;
            }
            if ty.has_inference_var() {
                self.report_error(
                    TypeErrorKind::InferenceFailed,
                    &binding.ty.1,
                    format!(
                        "associated type binding `{}.{}` in a dyn trait object must be fully projected",
                        bound.path, binding.name
                    ),
                );
            }
            assoc_bindings.push((binding.name.to_string(), ty));
        }
        assoc_bindings.sort_by(|a, b| a.0.cmp(&b.0));

        // A compiler predicate (`Send`) has no trait declaration; its
        // identity is the sourceless predicate row the scope binds.
        let trait_id = self.resolve_trait_path(&bound.path);
        // `dyn X` names a trait; an unknown name has no vtable to build and no
        // methods to dispatch, so refuse it here rather than letting it reach a
        // coercion site as an unexplained type mismatch.
        let predicate = trait_id
            .and_then(crate::DefTable::as_predicate)
            .filter(|predicate| predicate.is_object_bound());
        if predicate.is_some() && (!args.is_empty() || !assoc_bindings.is_empty()) {
            self.report_error(
                TypeErrorKind::DynBound,
                span,
                format!("a trait-object predicate takes no type arguments or associated bindings. Write `{}` on its own", bound.path),
            );
        }
        if predicate.is_none() && trait_id.and_then(|id| self.trait_info(id)).is_none() {
            // A type annotation is resolved once per registration pass and
            // again at use, so report the span once.
            let dedup_key = (
                bound.path.to_string(),
                SpanKey::in_module(span, self.current_module_idx),
            );
            if self.reported_unknown_dyn_traits.insert(dedup_key) {
                self.report_error(
                    TypeErrorKind::UndefinedType,
                    span,
                    format!("unknown trait `{}` in `dyn` type", bound.path),
                );
            }
        }
        if let Some(required) = trait_id
            .and_then(|id| self.trait_info(id))
            .map(|info| info.type_params.len())
            .filter(|required| args.len() != *required)
        {
            let message = format!(
                "`dyn {}` requires {required} positional type argument(s); received {}",
                bound.path,
                args.len(),
            );
            // Signature registration and use can resolve one annotation
            // repeatedly. Keep one diagnostic per source annotation.
            if !self.errors.iter().any(|error| {
                error.kind == TypeErrorKind::ArityMismatch
                    && error.span == *span
                    && error.source_module == self.current_module
                    && error.message == message
            }) {
                self.report_error(TypeErrorKind::ArityMismatch, span, message);
            }
        }
        if let Some(trait_id) = trait_id {
            let mut associated_type_names: Vec<_> = self
                .trait_closure(trait_id)
                .into_iter()
                .filter_map(|owner| self.trait_info(owner))
                .flat_map(|info| info.associated_types.iter().map(|assoc| assoc.name.clone()))
                .collect();
            associated_type_names.sort();
            associated_type_names.dedup();
            let declared_assoc: HashSet<&str> =
                associated_type_names.iter().map(String::as_str).collect();
            let missing: Vec<String> = associated_type_names
                .iter()
                .filter(|assoc_name| !seen_assoc.contains(*assoc_name))
                .cloned()
                .collect();
            if !missing.is_empty() {
                let already_reported = self.errors.iter().any(|err| {
                    err.span == span.clone()
                        && matches!(
                            &err.kind,
                            TypeErrorKind::MissingAssocTypeBinding { trait_name, missing: prev }
                                if trait_name == &bound.path.to_string() && prev == &missing
                        )
                });
                if !already_reported {
                    self.report_error(
                        TypeErrorKind::MissingAssocTypeBinding {
                            trait_name: bound.path.to_string(),
                            missing: missing.clone(),
                        },
                        span,
                        format!(
                            "`dyn {}` must bind associated type{} {}; write `dyn {}<{}>`",
                            bound.path,
                            if missing.len() == 1 { "" } else { "s" },
                            missing
                                .iter()
                                .map(|name| format!("`{name}`"))
                                .collect::<Vec<_>>()
                                .join(", "),
                            bound.path,
                            missing
                                .iter()
                                .map(|name| format!("{name} = ..."))
                                .collect::<Vec<_>>()
                                .join(", ")
                        ),
                    );
                }
            }
            for (assoc_name, _) in &assoc_bindings {
                if !declared_assoc.contains(assoc_name.as_str()) {
                    self.report_error(
                        TypeErrorKind::DynBound,
                        span,
                        format!(
                            "trait `{}` has no associated type `{}` for dyn binding. Remove the binding or name an associated type declared by the trait",
                            bound.path, assoc_name
                        ),
                    );
                } else if self.associated_type_owners(trait_id, assoc_name).len() != 1 {
                    self.report_error(
                        TypeErrorKind::AssocItemAmbiguous,
                        span,
                        format!(
                            "ambiguous associated type `{assoc_name}` in `dyn {}`. Choose a trait with a single declaration of `{assoc_name}`",
                            bound.path
                        ),
                    );
                }
            }
        }

        crate::ty::TraitObjectBound {
            trait_name: trait_id.map_or_else(
                || bound.path.to_string(),
                |id| self.defs.display(id).to_string(),
            ),
            trait_id,
            args,
            assoc_bindings,
        }
    }

    /// The span index of a source file, when the file has one: the root
    /// file's spans are keyed by index zero.
    pub(super) fn span_file_of(&self, file: crate::ModuleId) -> Option<u32> {
        if Some(file) == self.defs.root_module() {
            return Some(0);
        }
        self.defs
            .module_source(file)
            .and_then(|source| self.file_span_indices.path_index(source))
    }

    /// Finish a source signature in the declaration's lexical module, where
    /// import aliases in its annotations were introduced.
    pub(super) fn resolve_source_fn_sig(
        &mut self,
        declaration: crate::DefId,
        sig: &FnSig,
    ) -> FnSig {
        // Most imported signatures contain only closed types. Their
        // handoff needs neither a new lexical scope nor another traversal.
        if !self.needs_normalization(&sig.return_type)
            && !sig.params.iter().any(|p| self.needs_normalization(&p.ty))
        {
            return sig.clone();
        }
        let saved_module = self.current_module.take();
        let saved_index = self.current_module_idx;
        let file = self.defs.module(declaration);
        self.current_module = file
            .map(|file| self.scopes.namespace_of(file))
            .filter(|module| Some(*module) != self.defs.root_module())
            .map(|module| self.defs.module_path(module).to_string());
        self.current_module_idx = file
            .and_then(|file| self.span_file_of(file))
            .unwrap_or_default();
        let resolved = self.resolve_fn_sig(sig);
        self.current_module = saved_module;
        self.current_module_idx = saved_index;
        resolved
    }

    pub(super) fn resolve_fn_sig(&self, sig: &FnSig) -> FnSig {
        FnSig {
            params: sig
                .params
                .iter()
                .map(|parameter| {
                    parameter
                        .map(|ty| self.bind_associated_schema_type(&self.normalize_for_use(ty)))
                })
                .collect(),
            return_type: self
                .bind_associated_schema_type(&self.normalize_for_use(&sig.return_type)),
            ..sig.clone()
        }
    }

    fn resolve_variant_def(&self, variant: &VariantDef) -> VariantDef {
        match variant {
            VariantDef::Unit => VariantDef::Unit,
            VariantDef::Tuple(fields) => VariantDef::Tuple(
                fields
                    .iter()
                    .map(|field| self.bind_associated_schema_type(&self.normalize_for_use(field)))
                    .collect(),
            ),
            VariantDef::Struct(fields) => VariantDef::Struct(
                fields
                    .iter()
                    .map(|(name, ty)| {
                        (
                            name.clone(),
                            self.bind_associated_schema_type(&self.normalize_for_use(ty)),
                        )
                    })
                    .collect(),
            ),
        }
    }

    pub(super) fn resolve_type_def(&self, type_def: &TypeDef) -> TypeDef {
        TypeDef {
            fields: type_def
                .fields
                .iter()
                .map(|(name, ty)| {
                    (
                        name.clone(),
                        self.bind_associated_schema_type(&self.normalize_for_use(ty)),
                    )
                })
                .collect(),
            variants: type_def
                .variants
                .iter()
                .map(|(name, variant)| (name.clone(), self.resolve_variant_def(variant)))
                .collect(),
            methods: type_def
                .methods
                .iter()
                .map(|(name, sig)| (name.clone(), self.resolve_fn_sig(sig)))
                .collect(),
            ..type_def.clone()
        }
    }

    pub(super) fn record_type_def_inference_holes(&mut self, name: &str, hole_vars: Vec<TypeVar>) {
        if !hole_vars.is_empty() {
            self.type_def_inference_holes
                .entry(name.to_string())
                .or_default()
                .extend(hole_vars);
        }
    }

    pub(super) fn record_fn_sig_inference_holes(
        &mut self,
        declaration: crate::DefId,
        hole_vars: Vec<TypeVar>,
    ) {
        if hole_vars.is_empty() {
            self.fn_sig_inference_holes.remove(&declaration);
        } else {
            self.fn_sig_inference_holes.insert(declaration, hole_vars);
        }
    }

    pub(super) fn resolve_annotation_holes(
        &mut self,
        annotation: &Spanned<TypeExpr>,
    ) -> (Ty, Vec<TypeVar>) {
        let mut hole_vars = Vec::new();
        let ty = self.resolve_type_expr_tracking_holes(annotation, &mut hole_vars);
        self.validate_concrete_collection_types(&ty, &annotation.1);
        (ty, hole_vars)
    }

    pub(super) fn record_deferred_inference_holes(
        &mut self,
        annotation: &Spanned<TypeExpr>,
        context: impl Into<String>,
        hole_vars: Vec<TypeVar>,
    ) {
        if hole_vars.is_empty() {
            return;
        }
        self.deferred_inference_holes.push(DeferredInferenceHole {
            span: first_infer_span_in_type_expr(annotation).unwrap_or_else(|| annotation.1.clone()),
            context: context.into(),
            hole_vars,
            source_module: self.current_diagnostic_source_module(),
        });
    }

    pub(super) fn record_deferred_cast_check(
        &mut self,
        span: &Span,
        actual: &Ty,
        target: &Ty,
        target_hole_vars: Vec<TypeVar>,
    ) {
        if target_hole_vars.is_empty() {
            return;
        }
        self.deferred_cast_checks.push(DeferredCastCheck {
            span: span.clone(),
            actual: actual.clone(),
            target: target.clone(),
            target_hole_vars,
            source_module: self.current_diagnostic_source_module(),
        });
    }

    pub(super) fn record_deferred_range_bound_check(&mut self, bounds: Vec<(Ty, Span)>) {
        self.deferred_range_bound_checks
            .push(DeferredRangeBoundCheck {
                bounds,
                source_module: self.current_diagnostic_source_module(),
            });
    }

    pub(super) fn record_deferred_negate_check(&mut self, span: &Span, operand: &Ty) {
        self.deferred_negate_checks.push(DeferredNegateCheck {
            span: span.clone(),
            operand: operand.clone(),
            source_module: self.current_diagnostic_source_module(),
        });
    }

    pub(super) fn record_deferred_monomorphic_site(
        &mut self,
        span: &Span,
        context: impl Into<String>,
        ty: &Ty,
        more_specific_hole_vars: Vec<TypeVar>,
    ) {
        self.deferred_monomorphic_sites
            .push(DeferredMonomorphicSite {
                span: span.clone(),
                context: context.into(),
                ty: ty.clone(),
                more_specific_hole_vars,
                source_module: self.current_diagnostic_source_module(),
            });
    }

    pub(super) fn resolve_annotation_with_holes(
        &mut self,
        annotation: &Spanned<TypeExpr>,
        context: impl Into<String>,
    ) -> Ty {
        let (ty, hole_vars) = self.resolve_annotation_holes(annotation);
        // Capture the fresh hole vars before moving them into the deferred list.
        // We use this set to suppress redundant collection-admission deferral
        // below: if a collection type arg IS a fresh inference hole, the
        // deferred_inference_holes path is already the sole authority for any
        // InferenceFailed diagnostic at this annotation site.  Deferring
        // admission on top would produce a duplicate error at the same root cause.
        let hole_var_set: rustc_hash::FxHashSet<TypeVar> = hole_vars.iter().copied().collect();
        self.record_deferred_inference_holes(annotation, context, hole_vars);
        match &ty {
            Ty::Named {
                head: crate::TypeHead::Builtin(crate::BuiltinType::Vec),
                args,
                ..
            } if args.len() == 1 => {
                let elem = self.subst.resolve(&args[0]);
                let mut unresolved_vars = HashSet::default();
                collect_unresolved_inference_vars(&elem, &mut unresolved_vars);
                let elem_is_hole = unresolved_vars.iter().any(|var| hole_var_set.contains(var));
                if !elem_is_hole {
                    self.validate_vec_element_type(&args[0], &annotation.1);
                }
            }
            Ty::Named {
                head: crate::TypeHead::Builtin(crate::BuiltinType::HashSet),
                args,
                ..
            } if args.len() == 1 => {
                // Skip if element is a fresh inference hole — inference-holes
                // path is the authority; admission runs at method-call sites.
                let elem = self.subst.resolve(&args[0]);
                if !matches!(&elem, Ty::Var(v) if hole_var_set.contains(v)) {
                    self.validate_hashset_element_type(&args[0], &annotation.1);
                }
            }
            Ty::Named {
                head: crate::TypeHead::Builtin(crate::BuiltinType::HashMap),
                args,
                ..
            } if args.len() == 2 => {
                // Skip if either key or value is a fresh inference hole.
                let key = self.subst.resolve(&args[0]);
                let val = self.subst.resolve(&args[1]);
                let key_is_hole = matches!(&key, Ty::Var(v) if hole_var_set.contains(v));
                let val_is_hole = matches!(&val, Ty::Var(v) if hole_var_set.contains(v));
                if !key_is_hole && !val_is_hole {
                    self.validate_hashmap_key_value_types(&args[0], &args[1], &annotation.1);
                }
            }
            _ => {}
        }
        ty
    }

    pub(super) fn inference_holes_still_unresolved(&self, hole_vars: &[TypeVar]) -> bool {
        hole_vars
            .iter()
            .map(|var| self.subst.resolve(&Ty::Var(*var)))
            .any(|ty| ty.has_inference_var())
    }

    /// A range bound checked while its type was still an inference variable
    /// (`var vs = Vec.new(); let r = vs[0]..vs[1]; vs.push(1.5);`) is refused
    /// once the element settles to a non-integer, so it never reaches SIR.
    fn report_deferred_range_bounds(&mut self) {
        let deferred_range_bound_errors: Vec<_> =
            std::mem::take(&mut self.deferred_range_bound_checks)
                .into_iter()
                .filter_map(|check| {
                    let (bound, span) = check.bounds.iter().find_map(|(bound, span)| {
                        let bound = self.subst.resolve(bound);
                        (!bound.is_integer()
                            && !matches!(bound, Ty::Error)
                            && !bound.has_inference_var())
                        .then_some((bound, span))
                    })?;
                    let mut err = range_bound_type_error(&bound, span);
                    err.source_module = check.source_module;
                    Some(err)
                })
                .collect();
        self.errors.extend(deferred_range_bound_errors);
    }

    pub(super) fn report_unresolved_inference_holes(&mut self, program: &Program) {
        if let Some(module_graph) = &program.module_graph {
            for module_id in &module_graph.topo_order {
                if *module_id == module_graph.root || self.checked_library.contains(module_id) {
                    continue;
                }
                let Some(module) = module_graph.modules.get(module_id) else {
                    continue;
                };
                let module_name = module_id.dotted();
                self.report_unresolved_inference_in_items(
                    &module.items,
                    Some(module_id),
                    Some(module_graph),
                    Some(module_name.as_str()),
                );
            }
        }

        self.report_unresolved_inference_in_items(&program.items, None, None, None);

        self.report_body_inference_holes();
    }

    pub(super) fn report_body_inference_holes(&mut self) {
        // Drain body-level deferred inference holes accumulated across ALL modules
        // (root and every non-root module body checked earlier in check_program).
        // Using `take` ensures each hole is reported exactly once even if
        // `report_unresolved_inference_holes` were called again on the same Checker.
        let deferred_errors: Vec<_> = std::mem::take(&mut self.deferred_inference_holes)
            .into_iter()
            .filter(|hole| self.inference_holes_still_unresolved(&hole.hole_vars))
            .map(|hole| {
                let mut err = TypeError::inference_failed(hole.span.clone(), &hole.context);
                err.source_module = hole.source_module;
                err
            })
            .collect();
        self.errors.extend(deferred_errors);

        let deferred_cast_errors: Vec<_> = std::mem::take(&mut self.deferred_cast_checks)
            .into_iter()
            .filter(|check| !self.inference_holes_still_unresolved(&check.target_hole_vars))
            .filter_map(|check| {
                let actual = self.subst.resolve(&check.actual);
                let target = self.subst.resolve(&check.target);
                (!actual.has_inference_var()
                    && !target.has_inference_var()
                    && !cast_is_valid(&actual, &target))
                .then(|| {
                    let mut err = TypeError::new(
                        TypeErrorKind::Mismatch {
                            expected: target.to_string(),
                            actual: actual.to_string(),
                        },
                        check.span.clone(),
                        format!("cannot cast `{actual}` to `{target}`"),
                    );
                    err.source_module = check.source_module;
                    err
                })
            })
            .collect();
        self.errors.extend(deferred_cast_errors);

        self.report_deferred_range_bounds();

        // A negation checked while its operand was still an inference
        // variable (`let a = 5; let b = -a; let c: u32 = b;`) is refused here
        // once the operand settles unsigned, so it never reaches SIR.
        let deferred_negate_errors: Vec<_> = std::mem::take(&mut self.deferred_negate_checks)
            .into_iter()
            .filter_map(|check| {
                let operand = self.subst.resolve(&check.operand);
                operand.is_unsigned().then(|| {
                    let mut err = TypeError::new(
                        TypeErrorKind::InvalidOperator,
                        check.span.clone(),
                        format!("cannot negate type `{}`", operand.user_facing()),
                    );
                    err.source_module = check.source_module;
                    err
                })
            })
            .collect();
        self.errors.extend(deferred_negate_errors);

        // Re-run every `is` whose operands were still inference variables when
        // the expression was checked (a closure body checked before its call
        // site unified the parameter types). Unification has settled by now, so
        // the same decision runs against concrete types and the checker stays
        // the total authority for the `is` allowance set. An operand
        // that is *still* unresolved after unification is a program this
        // re-check must refuse itself: a separate general scan over unresolved
        // expression types may or may not run over this exact span, and `is`
        // owns its own fail-closed answer rather than borrowing one from
        // elsewhere (one authority per fact) — the alternative is the operand
        // reaching the codegen front's span-less `IdentityCompare` backstop.
        let deferred_is_checks: Vec<_> = std::mem::take(&mut self.deferred_is_checks)
            .into_values()
            .collect();
        for check in deferred_is_checks {
            let lhs = self.subst.resolve(&check.lhs_ty);
            let rhs = self.subst.resolve(&check.rhs_ty);
            if matches!(lhs, Ty::Error) || matches!(rhs, Ty::Error) {
                continue;
            }
            if lhs.has_inference_var() || rhs.has_inference_var() {
                let mut err = TypeError::inference_failed(check.span.clone(), "`is` operand type");
                err.source_module.clone_from(&check.source_module);
                self.errors.push(err);
                continue;
            }
            let diagnostics = self.is_value_form_diagnostics(
                &check.lhs_span,
                &lhs,
                &check.rhs_span,
                &rhs,
                &check.span,
            );
            for (kind, span, message) in diagnostics {
                let mut err = TypeError::new(kind, span, message);
                err.source_module.clone_from(&check.source_module);
                self.errors.push(err);
            }
        }
    }

    pub(super) fn report_unresolved_monomorphic_sites(&mut self) {
        let site_errors: Vec<_> = std::mem::take(&mut self.deferred_monomorphic_sites)
            .into_iter()
            .filter_map(|site| {
                let resolved = self.subst.resolve(&site.ty);
                let mut unresolved_site_vars = HashSet::default();
                collect_unresolved_inference_vars(&resolved, &mut unresolved_site_vars);
                if unresolved_site_vars.is_empty() {
                    return None;
                }

                let mut unresolved_specific_vars = HashSet::default();
                for hole_var in site.more_specific_hole_vars {
                    let resolved_hole = self.subst.resolve(&Ty::Var(hole_var));
                    collect_unresolved_inference_vars(
                        &resolved_hole,
                        &mut unresolved_specific_vars,
                    );
                }

                if !unresolved_specific_vars.is_empty()
                    && unresolved_site_vars.is_subset(&unresolved_specific_vars)
                {
                    return None;
                }

                self.diagnostic_sites.binding_holes.insert(
                    (site.source_module.clone(), site.span.clone()),
                    unresolved_site_vars,
                );
                let mut err = TypeError::inference_failed(site.span.clone(), &site.context);
                err.source_module = site.source_module;
                Some(err)
            })
            .collect();
        self.errors.extend(site_errors);
    }

    #[expect(
        clippy::too_many_lines,
        reason = "this walks all function-like and type-like item forms"
    )]
    pub(super) fn report_unresolved_inference_in_items(
        &mut self,
        items: &[Spanned<Item>],
        module_id: Option<&hew_parser::module::ModulePath>,
        module_graph: Option<&hew_parser::module::ModuleGraph>,
        module_name: Option<&str>,
    ) {
        // Snapshot error count so we can tag newly-emitted errors with the source
        // module after the walk.  All errors emitted inside this function for a
        // non-root module must point to that module's source file when rendered.
        let err_before = self.errors.len();

        for (item_ordinal, (item, span)) in items.iter().enumerate() {
            let occurrence_module = match (module_graph, module_id) {
                (Some(graph), Some(mod_id)) => graph
                    .item_source(mod_id, item_ordinal)
                    .or_else(|| {
                        graph
                            .modules
                            .get(mod_id)
                            .and_then(|module| module.source_paths.first())
                    })
                    .and_then(|source| self.defs.module_for_source(source))
                    .or_else(|| module_name.and_then(|name| self.defs.module_for_path(name))),
                _ => self.defs.root_module(),
            };
            let declaration_at = |kind: crate::DeclarationKind, occ_span: &Span, ordinal: usize| {
                let occ = crate::DeclarationOccurrence::new_with_synthetic_ordinal(
                    occurrence_module,
                    occ_span,
                    item_ordinal,
                    kind,
                    ordinal,
                );
                self.defs.declaration(occ)
            };
            match item {
                Item::Function(fd) => {
                    if declaration_at(crate::DeclarationKind::Function, span, 0)
                        .and_then(|declaration| self.fn_sig_inference_holes.get(&declaration))
                        .is_some_and(|hole_vars| self.inference_holes_still_unresolved(hole_vars))
                    {
                        let return_hole = fd.return_type.as_ref().filter(|_| {
                            fd.params
                                .iter()
                                .all(|param| first_infer_span_in_type_expr(&param.ty).is_none())
                        });
                        let error = if let Some((TypeExpr::Infer, hole)) = return_hole {
                            TypeError::new(
                                TypeErrorKind::InferenceFailed,
                                hole.clone(),
                                format!(
                                    "the body of `{}` does not determine its return type",
                                    fd.name
                                ),
                            )
                            .with_suggestion("write the return type in place of `_`")
                        } else {
                            TypeError::inference_failed(
                                span.clone(),
                                &format!("signature of function `{}`", fd.name),
                            )
                        };
                        self.errors.push(error);
                    }
                }
                Item::TypeDecl(td) => {
                    if lookup_scoped_item(
                        &self.type_def_inference_holes,
                        module_name,
                        td.name.name.as_str(),
                    )
                    .is_some_and(|hole_vars| self.inference_holes_still_unresolved(hole_vars))
                    {
                        self.errors.push(TypeError::inference_failed(
                            span.clone(),
                            &format!("type `{}`", td.name),
                        ));
                    }
                }
                Item::TypeAlias(type_alias) => {
                    // Fail closed only for user-written root `_` holes; nested holes
                    // are not checked here.
                    if !matches!(type_alias.ty.0, TypeExpr::Infer) {
                        continue;
                    }
                    if lookup_scoped_item(
                        &self.type_def_inference_holes,
                        module_name,
                        type_alias.name.name.as_str(),
                    )
                    .is_some_and(|hole_vars| self.inference_holes_still_unresolved(hole_vars))
                    {
                        self.errors.push(TypeError::inference_failed(
                            type_alias.ty.1.clone(),
                            &format!("type alias `{}`", type_alias.name),
                        ));
                    }
                }
                Item::Actor(ad) => {
                    if lookup_scoped_item(
                        &self.type_def_inference_holes,
                        module_name,
                        ad.name.name.as_str(),
                    )
                    .is_some_and(|hole_vars| self.inference_holes_still_unresolved(hole_vars))
                    {
                        self.errors.push(TypeError::inference_failed(
                            span.clone(),
                            &format!("actor `{}`", ad.name),
                        ));
                    }

                    for (index, method) in ad.methods.iter().enumerate() {
                        let method_name = format!("{}::{}", ad.name, method.name);
                        if declaration_at(crate::DeclarationKind::ActorMethod, span, index)
                            .and_then(|declaration| self.fn_sig_inference_holes.get(&declaration))
                            .is_some_and(|hole_vars| {
                                self.inference_holes_still_unresolved(hole_vars)
                            })
                        {
                            self.errors.push(TypeError::inference_failed(
                                span.clone(),
                                &format!("signature of method `{method_name}`"),
                            ));
                        }
                    }

                    for (index, receive_fn) in ad.receive_fns.iter().enumerate() {
                        let receive_name = format!("{}::{}", ad.name, receive_fn.name);
                        if declaration_at(crate::DeclarationKind::ActorReceive, span, index)
                            .and_then(|declaration| self.fn_sig_inference_holes.get(&declaration))
                            .is_some_and(|hole_vars| {
                                self.inference_holes_still_unresolved(hole_vars)
                            })
                        {
                            self.errors.push(TypeError::inference_failed(
                                receive_fn.span.clone(),
                                &format!("signature of receive function `{receive_name}`"),
                            ));
                        }
                    }
                }
                Item::ExternBlock(eb) => {
                    for (index, function) in eb.functions.iter().enumerate() {
                        if declaration_at(crate::DeclarationKind::ExternFunction, span, index)
                            .and_then(|declaration| self.fn_sig_inference_holes.get(&declaration))
                            .is_some_and(|hole_vars| {
                                self.inference_holes_still_unresolved(hole_vars)
                            })
                        {
                            let error_span = first_infer_span_in_extern_fn(function)
                                .unwrap_or_else(|| span.clone());
                            self.errors.push(TypeError::inference_failed(
                                error_span,
                                &format!("signature of extern function `{}`", function.name),
                            ));
                        }
                    }
                }
                Item::Impl(id) => {
                    for method in &id.methods {
                        let Some(declaration) =
                            declaration_at(crate::DeclarationKind::ImplMethod, &method.fn_span, 0)
                        else {
                            continue;
                        };
                        if self
                            .fn_sig_inference_holes
                            .get(&declaration)
                            .is_some_and(|hole_vars| {
                                self.inference_holes_still_unresolved(hole_vars)
                            })
                        {
                            let diagnostic_path = self.defs.callable_diagnostic_path(declaration);
                            let method_name = crate::short_name(diagnostic_path.as_ref());
                            self.errors.push(TypeError::inference_failed(
                                span.clone(),
                                &format!("signature of method `{method_name}`"),
                            ));
                        }
                    }
                }
                Item::Trait(td) => {
                    for (index, method) in td
                        .items
                        .iter()
                        .filter_map(|item| match item {
                            TraitItem::Method(method) => Some(method),
                            TraitItem::AssociatedType { .. } => None,
                        })
                        .enumerate()
                    {
                        let method_name = format!("{}::{}", td.name, method.name);
                        if declaration_at(crate::DeclarationKind::TraitMethod, span, index)
                            .and_then(|declaration| self.fn_sig_inference_holes.get(&declaration))
                            .is_some_and(|hole_vars| {
                                self.inference_holes_still_unresolved(hole_vars)
                            })
                        {
                            self.errors.push(TypeError::inference_failed(
                                span.clone(),
                                &format!("signature of trait method `{method_name}`"),
                            ));
                        }
                    }
                }
                // JUSTIFIED: these item kinds do not populate `fn_sig_inference_holes`
                // or `type_def_inference_holes` during registration, so there are no
                // unresolved holes to report here:
                //   • Import     – names are resolved before the type-checking pass.
                //   • Const      – expression-level holes are caught by
                //                  `report_unresolved_inference_holes`; consts carry no
                //                  separately-tracked signature holes.
                //   • Supervisor – supervisor declarations carry no typed parameters.
                //
                // This arm is intentionally exhaustive so that any future `Item` variant
                // added to the parser triggers a compile error here, forcing the author
                // to decide whether hole-reporting is needed.
                // Record declarations carry no function-signature holes (only
                // type-def inference holes, which `register_record_decl` records
                // via `record_type_def_inference_holes`).  No action needed here.
                Item::Macro(_)
                | Item::MacroCall(_)
                | Item::Import(_)
                | Item::Const(_)
                | Item::Supervisor(_)
                | Item::Machine(_)
                | Item::Record(_) => {}
            }
        }

        // Tag all newly-emitted errors with the source module for non-root modules.
        // This allows the CLI to route each error to the correct source file for display.
        if let Some(mod_name) = module_name {
            for e in &mut self.errors[err_before..] {
                if e.source_module.is_none() {
                    e.source_module = Some(mod_name.to_string());
                }
            }
        }
    }

    /// Resolve a `T.Bar` projection where `T` names a generic binder in
    /// scope: the one bound on `T` whose trait declares `Bar` gives the
    /// carrier `Ty::AssocType`. Returns `None` when `base` names no binder (an
    /// unrelated `module.Type` path), after a typed diagnostic when the
    /// binder has no bound declaring `Bar` or more than one.
    pub(super) fn try_resolve_assoc_projection(
        &mut self,
        base: Ident,
        assoc_name: &str,
        span: &Span,
    ) -> Option<Ty> {
        let head = hew_parser::ast::Path::single(base, span.clone());
        let Some(super::scope::Resolution::Param(id)) = self.resolve_type_path(&head) else {
            return None;
        };
        let param = crate::ParamHead::new(id, base.name);
        let bounds = self.active_bounds_of(id);
        if bounds.is_empty() {
            self.report_error(
                TypeErrorKind::UndefinedType,
                span,
                format!(
                    "associated-type projection `{base}.{assoc_name}` requires \
                     a trait bound on `{base}` that declares `{assoc_name}`; \
                     no bounds are declared on `{base}`"
                ),
            );
            return Some(Ty::Error);
        }
        let mut matches = Vec::new();
        for bound in &bounds {
            // Active bounds include applied supertraits. Only the declaring
            // application's arguments belong to the projection.
            if self
                .associated_type_owners(bound.trait_id, assoc_name)
                .contains(&bound.trait_id)
            {
                let application = (bound.trait_id, &bound.args);
                if !matches.contains(&application) {
                    matches.push(application);
                }
            }
        }
        match matches.as_slice() {
            [] => {
                let bound_list = bounds
                    .iter()
                    .map(|bound| self.trait_ref_display(bound))
                    .collect::<Vec<_>>()
                    .join(", ");
                self.report_error(
                    TypeErrorKind::UndefinedType,
                    span,
                    format!(
                        "no trait bound on `{base}` declares associated type \
                         `{assoc_name}`; bounds in scope: [{bound_list}]"
                    ),
                );
                Some(Ty::Error)
            }
            [(trait_id, args)] => Some(Ty::AssocType {
                base: Box::new(Ty::param(param)),
                trait_id: *trait_id,
                trait_name: self.defs.path(*trait_id).into(),
                trait_args: args.as_slice().into(),
                assoc_name: assoc_name.into(),
            }),
            _ => {
                let cites = matches
                    .iter()
                    .map(|(trait_id, args)| {
                        self.trait_ref_display(&TraitRef {
                            trait_id: *trait_id,
                            args: (*args).clone(),
                            assoc: Vec::new(),
                        })
                    })
                    .collect::<Vec<_>>()
                    .join(", ");
                self.report_error(
                    TypeErrorKind::AssocItemAmbiguous,
                    span,
                    format!(
                        "ambiguous associated-type projection `{base}.{assoc_name}` \
                         declared by multiple bounds on `{base}` [{cites}]. \
                         Qualify the projection with the trait and its type arguments"
                    ),
                );
                Some(Ty::Error)
            }
        }
    }

    pub(super) fn trait_self_application(&self, trait_id: crate::DefId) -> TraitRef {
        TraitRef {
            trait_id,
            args: self
                .trait_info(trait_id)
                .into_iter()
                .flat_map(|info| info.type_params.iter().copied().map(Ty::param))
                .collect(),
            assoc: Vec::new(),
        }
    }

    /// Select the declaring application's arguments, including those reached
    /// through a qualified supertrait application.
    fn projection_application_args(
        &mut self,
        base: &Ty,
        applications: &[TraitRef],
        owner: crate::DefId,
        associated: &str,
        span: &Span,
    ) -> Option<Box<[Ty]>> {
        let mut arguments = applications
            .iter()
            .flat_map(|bound| self.applied_trait_closure(bound, Some(base)))
            .filter(|bound| bound.trait_id == owner)
            .map(|bound| bound.args);
        let selected = arguments.next().unwrap_or_default();
        if arguments.any(|args| args != selected) {
            self.report_error(
                TypeErrorKind::AssocItemAmbiguous,
                span,
                format!(
                    "ambiguous associated-type projection `{}.{associated}` on `{base}`. \
                     Multiple trait applications are in scope. Specify the trait arguments",
                    self.defs.path(owner),
                ),
            );
            return None;
        }
        Some(selected.into_boxed_slice())
    }

    fn resolve_qualified_assoc_projection(
        &mut self,
        path: &hew_parser::ast::QualifiedAssocPath,
        span: &Span,
        hole_vars: &mut Vec<TypeVar>,
        context: TypeResolutionContext,
    ) -> Ty {
        let base =
            self.resolve_type_expr_tracking_holes_with_context(&path.base, hole_vars, context);
        let [associated] = path.members.as_slice() else {
            self.report_error(
                TypeErrorKind::PathKindMismatch,
                span,
                "a qualified associated type projection must name exactly one member".to_string(),
            );
            return Ty::Error;
        };
        let Some(trait_id) = self.resolve_qualified_trait(&path.trait_path, *associated, span)
        else {
            return Ty::Error;
        };
        let owners = self.associated_type_owners(trait_id, associated.name.as_str());
        let [owner] = owners.as_slice() else {
            self.report_error(
                if owners.is_empty() {
                    TypeErrorKind::PathMemberNotFound
                } else {
                    TypeErrorKind::PathKindMismatch
                },
                span,
                format!(
                    "associated type `{}.{associated}` must have one declaring trait; found {}",
                    self.defs.path(trait_id),
                    owners.len()
                ),
            );
            return Ty::Error;
        };
        let mut bounds = self.active_bounds_for_type(&base);
        if let Some(current) = self.current_trait_for_self_projection {
            if base == Ty::param(crate::ParamHead::receiver(current)) {
                bounds.extend(
                    self.applied_trait_closure(&self.trait_self_application(current), Some(&base)),
                );
            }
        }
        let applications = if let Some(written) = &path.trait_args {
            let arity = self
                .trait_info(trait_id)
                .map_or(0, |info| info.type_params.len());
            if arity != written.len() {
                self.report_error(
                    TypeErrorKind::ArityMismatch,
                    span,
                    crate::error::type_argument_count_message(
                        &format!("trait `{}`", self.defs.path(trait_id)),
                        arity,
                        written.len(),
                    ),
                );
                return Ty::Error;
            }
            vec![TraitRef {
                trait_id,
                args: written
                    .iter()
                    .map(|arg| {
                        self.resolve_type_expr_tracking_holes_with_context(arg, hole_vars, context)
                    })
                    .collect(),
                assoc: Vec::new(),
            }]
        } else {
            let selected: Vec<_> = bounds
                .iter()
                .filter(|bound| bound.trait_id == trait_id)
                .cloned()
                .collect();
            if selected.is_empty() {
                vec![TraitRef::bare(trait_id)]
            } else {
                selected
            }
        };
        let Some(trait_args) = self.projection_application_args(
            &base,
            &applications,
            *owner,
            associated.name.as_str(),
            span,
        ) else {
            return Ty::Error;
        };
        if !self.require_projection_qualifier(&base, &applications[0], &bounds, span) {
            return Ty::Error;
        }
        Ty::AssocType {
            base: Box::new(base),
            trait_id: *owner,
            trait_name: self.defs.path(*owner).into(),
            trait_args,
            assoc_name: associated.name.as_str().into(),
        }
    }

    /// Prove the qualifier even when a supertrait declares the member.
    fn require_projection_qualifier(
        &mut self,
        base: &Ty,
        qualifier: &TraitRef,
        bounds: &[TraitRef],
        span: &Span,
    ) -> bool {
        let base = self.subst.resolve(base);
        if base.contains_error() || qualifier.args.iter().any(Ty::contains_error) {
            return false;
        }
        let settled = !base.has_inference_var()
            && !qualifier
                .args
                .iter()
                .any(|arg| self.subst.resolve(arg).has_inference_var());
        if settled && self.bounds_provide(bounds, qualifier) {
            return true;
        }
        let source_module = self.current_diagnostic_source_module();
        if self.impls_registered && settled {
            return self.prove_projection_qualifier(&base, qualifier, span, source_module);
        }
        // A signature or field can be resolved before its impl is registered.
        let mut scope_bounds = self.active_param_bounds();
        if let Some(param) = self.bound_parameter(&base) {
            for bound in bounds {
                scope_bounds.push(param.id, bound.clone());
            }
        }
        self.qualified_projection_checks
            .push(QualifiedProjectionCheck {
                base,
                qualifier: qualifier.clone(),
                span: span.clone(),
                source_module,
                scope_bounds,
            });
        true
    }

    pub(super) fn check_qualified_projection_obligations(&mut self) {
        for check in std::mem::take(&mut self.qualified_projection_checks) {
            self.current_type_param_bounds.push(check.scope_bounds);
            self.prove_projection_qualifier(
                &check.base,
                &check.qualifier,
                &check.span,
                check.source_module,
            );
            self.current_type_param_bounds.pop();
        }
    }

    fn prove_projection_qualifier(
        &mut self,
        base: &Ty,
        qualifier: &TraitRef,
        span: &Span,
        source_module: Option<String>,
    ) -> bool {
        let base = self.normalize_preserving_aliases(base);
        if base.contains_error() {
            return false;
        }
        if self.type_satisfies_bound(&base, qualifier) {
            return true;
        }
        let qualifier = self.trait_ref_display(qualifier);
        let message = format!(
            "type `{}` does not satisfy `{qualifier}` required by this associated type projection",
            base.user_facing(),
        );
        if !self.errors.iter().any(|error| {
            error.span == *span && error.source_module == source_module && error.message == message
        }) {
            let mut error =
                TypeError::new(TypeErrorKind::BoundsNotSatisfied, span.clone(), message);
            error.source_module = source_module;
            self.errors.push(error);
        }
        false
    }

    /// Walk a `Ty` and collapse `Ty::AssocType` carriers whose `base` resolves
    /// to either an in-scope type parameter with a where-clause associated-type
    /// binding or a concrete impl target for which an impl is registered.
    /// Carriers whose base is still abstract and unconstrained (a generic type
    /// param without a matching associated-type binding, an unresolved
    /// inference variable, another `Ty::AssocType`, etc.) pass through
    /// unchanged so they can be diagnosed or collapsed later when more
    /// substitutions arrive.
    ///
    /// Lookup goes through `AssociatedTypeSchemas`, populated at impl-
    /// registration. When no binding exists for the declaring application,
    /// the carrier passes through. Qualified projection resolution and
    /// generic bound enforcement diagnose unmet trait requirements.
    pub(crate) fn project_assoc_types(&self, ty: &Ty) -> Ty {
        self.project_assoc_types_inner(ty, &mut Projecting::default())
    }

    fn project_assoc_types_inner(&self, ty: &Ty, walk: &mut Projecting) -> Ty {
        match ty {
            Ty::AssocType {
                base,
                trait_id,
                trait_args,
                assoc_name,
                ..
            } => {
                let projected_base = self.project_assoc_types_inner(base, walk);
                self.project_associated_type_inner(
                    &projected_base,
                    *trait_id,
                    trait_args,
                    Symbol::intern(assoc_name),
                    walk,
                )
            }
            // A binder minted for a projection is the same type as the
            // projection, which is the form every comparison uses.
            Ty::Named {
                head: crate::TypeHead::Param(parameter),
                ..
            } => self
                .registry
                .associated_types
                .projection_for_id(parameter.id)
                .map_or_else(
                    || ty.clone(),
                    |((base, trait_id, associated), args)| {
                        let base = self.project_assoc_types_inner(&Ty::param(base), walk);
                        self.project_associated_type_inner(&base, trait_id, args, associated, walk)
                    },
                ),
            _ => ty.map_children(&mut |child| self.project_assoc_types_inner(child, walk)),
        }
    }

    pub(super) fn project_associated_type(
        &self,
        base: &Ty,
        trait_id: crate::DefId,
        trait_args: &[Ty],
        associated: Symbol,
    ) -> Ty {
        self.project_associated_type_inner(
            base,
            trait_id,
            trait_args,
            associated,
            &mut Projecting::default(),
        )
    }

    fn project_associated_type_inner(
        &self,
        base: &Ty,
        trait_id: crate::DefId,
        trait_args: &[Ty],
        associated: Symbol,
        walk: &mut Projecting,
    ) -> Ty {
        let resolved_base = self.subst.resolve(base);
        let trait_args: Box<[_]> = trait_args
            .iter()
            .map(|arg| self.subst.resolve(arg))
            .collect();
        let projection = |trait_args| Ty::AssocType {
            base: Box::new(resolved_base.clone()),
            trait_id,
            trait_name: self.defs.path(trait_id).into(),
            trait_args,
            assoc_name: associated.as_str().into(),
        };
        // A recursive equality remains an abstract projection until a concrete
        // instantiation can decide it.
        let carrier = projection(trait_args.clone());
        if let Some(projected) = walk.projected.get(&carrier) {
            return projected.clone();
        }
        if !walk.active.insert(carrier.clone()) {
            walk.cuts += 1;
            return carrier;
        }
        let cuts = walk.cuts;
        let normalize_argument = |arg: &Ty, walk: &mut Projecting| {
            let projected = self.project_assoc_types_inner(&self.subst.resolve(arg), walk);
            self.expand_type_aliases(&projected, &mut Vec::new(), &mut HashMap::default())
                .materialize_literal_defaults()
        };
        let args: Vec<_> = trait_args
            .iter()
            .map(|arg| normalize_argument(arg, walk))
            .collect();
        let bounds = match &resolved_base {
            Ty::TraitObject { traits } => traits
                .iter()
                .filter_map(TraitRef::from_object_bound)
                .collect(),
            _ => self.active_bounds_for_type(&resolved_base),
        };
        let binding = bounds.into_iter().find_map(|bound| {
            let (_, binding) = bound.assoc.iter().find(|(name, _)| *name == associated)?;
            let matches =
                if args.is_empty() {
                    self.bound_provides(bound.trait_id, trait_id)
                } else {
                    self.applied_trait_closure(&bound, Some(&resolved_base))
                        .into_iter()
                        .any(|application| {
                            application.trait_id == trait_id
                                && application.args.len() == args.len()
                                && application.args.iter().zip(&args).all(|(arg, expected)| {
                                    normalize_argument(arg, walk) == *expected
                                })
                        })
                };
            matches.then(|| binding.clone())
        });
        let binding = binding.or_else(|| {
            if args.iter().any(Ty::has_inference_var) {
                None
            } else {
                self.registry.associated_types.implementation(
                    &resolved_base,
                    trait_id,
                    (!args.is_empty()).then_some(args.as_slice()),
                    associated,
                )
            }
        });
        let result = binding.map_or_else(
            || projection(args.into_boxed_slice()),
            |binding| self.project_assoc_types_inner(&binding, walk),
        );
        walk.active.remove(&carrier);
        // A result cut short by a projection already in progress holds only
        // on this path.
        if walk.cuts == cuts {
            walk.projected.insert(carrier, result.clone());
        }
        result
    }

    /// Closed subtrees without aliases or projections pass through unchanged.
    /// Include numeric literal identities and schema binders for projections.
    pub(super) fn needs_normalization(&self, ty: &Ty) -> bool {
        let here = match ty {
            Ty::Var(_) | Ty::IntLiteral { .. } | Ty::FloatLiteral(_) | Ty::AssocType { .. } => true,
            Ty::Named {
                head: crate::TypeHead::Param(parameter),
                ..
            } => self.registry.associated_types.is_projection(*parameter),
            Ty::Named { head, .. } => head
                .nominal()
                .is_some_and(|id| self.type_aliases.contains_key(&id.declaration())),
            _ => false,
        };
        here || ty.any_child(&|child| self.needs_normalization(child))
    }

    /// Normalize a type at a semantic use boundary.
    ///
    /// The order is intentional and shared: inference substitution can make an
    /// associated projection concrete; that projection can in turn expose a
    /// nominal spelling which must be mapped to its source-owned identity before
    /// any comparison, layout lookup, or checker-to-HIR handoff.  Keeping the
    /// three operations together prevents individual consumers from silently
    /// accepting one presentation while another preserves a distinct spelling.
    pub(super) fn normalize_for_use(&self, ty: &Ty) -> Ty {
        if !self.needs_normalization(ty) {
            return ty.clone();
        }
        self.normalize_open_type(ty)
    }

    fn normalize_open_type(&self, ty: &Ty) -> Ty {
        let canonical = self.normalize_preserving_aliases(ty);
        self.expand_type_aliases(&canonical, &mut Vec::new(), &mut HashMap::default())
    }

    /// Resolve inference, projections and declaration identities while retaining
    /// the authored alias head that can own a trait implementation.
    pub(super) fn normalize_preserving_aliases(&self, ty: &Ty) -> Ty {
        let substituted = self.subst.resolve(ty);
        self.project_assoc_types(&substituted)
    }

    /// Final checker-output form of a semantic type. Every type-carrying
    /// ledger that crosses into HIR/MIR uses this one seam rather than
    /// open-coding substitution, so projections and source identities cannot
    /// drift from the expression table.
    pub(super) fn finalize_type_for_handoff(&self, ty: &Ty) -> Ty {
        if !self.needs_normalization(ty) {
            return ty.clone();
        }
        self.bind_associated_schema_type(&self.normalize_open_type(ty))
            .materialize_literal_defaults()
    }

    /// Finalize every type a nested constructor pattern carries, so its
    /// payload compares equal to the scrutinee field it tests.
    pub(super) fn resolve_payload_types(
        pattern: &mut PayloadVariantPattern,
        resolve: &impl Fn(&mut Ty),
    ) {
        resolve(&mut pattern.payload_ty);
        for binding in &mut pattern.bindings {
            resolve(&mut binding.ty);
        }
        for literal in &mut pattern.literals {
            resolve(&mut literal.ty);
        }
        for nested in &mut pattern.nested {
            Self::resolve_payload_types(nested, resolve);
        }
    }

    /// The target of a type alias instantiated at `args`, when `head` names
    /// an alias declaration.
    pub(super) fn alias_target_for_instance(
        &self,
        head: crate::TypeHead,
        args: &[Ty],
    ) -> Option<Ty> {
        self.type_aliases
            .get(&head.nominal()?.declaration())?
            .instantiate(args)
    }

    /// Detect alias cycles at registration, including growing generic cycles.
    /// Report the declaration before use-site expansion recovers with `Ty::Error`.
    pub(super) fn alias_expansion_is_recursive(&self, alias: crate::DefId) -> bool {
        let Some(definition) = self.type_aliases.get(&alias) else {
            return false;
        };
        let placeholder_args: Vec<Ty> = definition
            .type_params
            .iter()
            .map(|param| Ty::param(*param))
            .collect();
        let probe = Ty::named_head(
            self.head_of_declaration(crate::NominalId::from_minted_declaration(alias)),
            placeholder_args,
        );
        self.alias_expansion_has_cycle(&probe, &mut Vec::new(), &mut HashSet::default())
    }

    /// Alias states on the current path are grey; fully proved acyclic states
    /// are black. Full instantiated types distinguish finite nested aliases
    /// from declaration recursion with growing arguments.
    fn alias_expansion_has_cycle(
        &self,
        ty: &Ty,
        active: &mut Vec<Ty>,
        acyclic: &mut HashSet<Ty>,
    ) -> bool {
        if acyclic.contains(ty) {
            return false;
        }
        if let Ty::Named { head, args } = ty {
            if let Some(target) = self.alias_target_for_instance(*head, args) {
                if super::admissibility::StructuralTypeWalk::outgrows(active.iter(), ty)
                    || active.iter().any(|ancestor| {
                        ancestor == ty
                            || super::admissibility::StructuralTypeWalk::grows_from(ancestor, ty)
                    })
                {
                    return true;
                }
                active.push(ty.clone());
                let has_cycle = self.alias_expansion_has_cycle(&target, active, acyclic);
                active.pop();
                if !has_cycle {
                    acyclic.insert(ty.clone());
                }
                return has_cycle;
            }
        }
        let mut has_cycle = false;
        ty.for_each_child(&mut |child| {
            if !has_cycle && self.alias_expansion_has_cycle(child, active, acyclic) {
                has_cycle = true;
            }
        });
        if !has_cycle {
            acyclic.insert(ty.clone());
        }
        has_cycle
    }

    fn expand_type_aliases(
        &self,
        ty: &Ty,
        active: &mut Vec<Ty>,
        completed: &mut HashMap<Ty, Ty>,
    ) -> Ty {
        if let Ty::Named { head, args } = ty {
            if let Some(alias) = head
                .nominal()
                .and_then(|head| self.type_aliases.get(&head.declaration()))
            {
                if let Some(expanded) = completed.get(ty) {
                    return expanded.clone();
                }
                let Some(target) = alias.instantiate(args) else {
                    return ty.map_children(&mut |child| {
                        self.expand_type_aliases(child, active, completed)
                    });
                };
                if super::admissibility::StructuralTypeWalk::outgrows(active.iter(), ty)
                    || active.iter().any(|ancestor| {
                        ancestor == ty
                            || super::admissibility::StructuralTypeWalk::grows_from(ancestor, ty)
                    })
                {
                    return Ty::Error;
                }
                // The arguments can settle the target's associated types.
                let target = self.project_assoc_types(&target);
                active.push(ty.clone());
                let expanded = self.expand_type_aliases(&target, active, completed);
                active.pop();
                completed.insert(ty.clone(), expanded.clone());
                return expanded;
            }
        }
        ty.map_children(&mut |child| self.expand_type_aliases(child, active, completed))
    }

    pub(super) fn resolve_type_expr(&mut self, te: &Spanned<TypeExpr>) -> Ty {
        let mut ignored_hole_vars = Vec::new();
        let ty = self.resolve_type_expr_tracking_holes(te, &mut ignored_hole_vars);
        // Type-annotation-position bound enforcement, applied to the
        // resolved type tree as a whole — not just the outermost
        // `Ty::Named`. A user-written annotation like
        // `Box<NoDisplay>`, `Option<Holder<Plain>>`,
        // `(Holder<Plain>, i64)`, `[Holder<Plain>; 4]`, or
        // `fn(Holder<Plain>) -> i64` carries a nominal instantiation
        // at a nested position; the bound on `Box<T: Display>`
        // must reject `T = Plain` regardless of how deeply nested the
        // `Box<NoDisplay>` slot is. Walk the resolved tree and route
        // every nested `Ty::Named { args: non-empty }`
        // through the canonical helper. Duplicate emission across
        // overlapping resolution sweeps (signature registration vs.
        // body checking) and within a multi-occurrence annotation
        // (e.g. `(Box<NoDisplay>, Box<NoDisplay>)`) is suppressed at
        // the helper itself via `reported_type_def_bound_violations`,
        // keyed on `(type, resolved_args, span)`. The helper
        // short-circuits cleanly for bound-free names and empty `args`,
        // so the walk's no-op cost on bound-free annotations is one
        // hashmap lookup per `Named` node.
        self.enforce_type_def_bounds_recursive(&ty, &te.1);
        ty
    }

    /// Recursively walk a resolved `Ty` and call
    /// `enforce_type_def_instantiation_bounds` on every nested generic
    /// nominal instantiation.
    ///
    /// The walker covers every composite `Ty` variant: tuples,
    /// arrays, slices, pointers, function/closure signatures,
    /// trait-object bounds (both their type-args and assoc-type
    /// bindings), associated-type carriers, and the `Task<T>`
    /// compiler-internal wrapper. Non-composite leaves return
    /// without work.
    ///
    /// Dedup of identical `(type, args, span)` triples lives in
    /// the helper itself (Checker-level
    /// `reported_type_def_bound_violations` set) so it survives
    /// re-walks across the registration / body-check sweeps; the
    /// walker therefore visits every nested position unconditionally
    /// and relies on the helper to drop duplicates.
    pub(super) fn enforce_type_def_bounds_recursive(&mut self, ty: &Ty, span: &Span) {
        if let Ty::GenericCallable { callable, .. } = ty {
            let signature = Self::generic_callable_signature(ty)
                .expect("checked quantified callable has its signature");
            self.current_type_param_bounds.push(signature.bounds);
            self.enforce_type_def_bounds_recursive(callable, span);
            self.current_type_param_bounds.pop();
            return;
        }
        if let Ty::Named { head, args } = ty {
            if !args.is_empty() {
                // An alias has no bounds of its own to enforce; what it stands
                // for at these arguments does.
                if self.alias_target_for_instance(*head, args).is_some() {
                    let target = self.normalize_for_use(ty);
                    self.enforce_type_def_bounds_recursive(&target, span);
                    return;
                }
                self.enforce_head_instantiation_bounds(*head, args, span);
            }
        }
        ty.for_each_child(&mut |child| self.enforce_type_def_bounds_recursive(child, span));
    }

    pub(super) fn resolve_type_expr_tracking_holes(
        &mut self,
        te: &Spanned<TypeExpr>,
        hole_vars: &mut Vec<TypeVar>,
    ) -> Ty {
        self.resolve_type_expr_tracking_holes_with_context(
            te,
            hole_vars,
            TypeResolutionContext::Ordinary,
        )
    }

    /// Parser shorthand for `Option<..>` and `Result<..>` must still obey the
    /// same lexical authority as an ordinary named type.  The AST preserves
    /// those spellings as dedicated variants for builtin ergonomics, but that
    /// representation cannot let a root declaration or an explicitly imported
    /// source declaration silently become a compiler builtin.
    fn source_builtin_shorthand_nominal(&self, name: &str, args: &[Ty]) -> Option<Ty> {
        if self.local_type_defs.contains(name) {
            let id =
                self.nominal_in_module(self.current_declaration_module()?, Ident::new(name))?;
            return Some(Ty::named_head(self.head_of_declaration(id), args.to_vec()));
        }
        let qualified = self.published_bare_type_qualified(name)?;
        let id = self.nominal_at_path(&qualified)?;
        Some(Ty::named_head(self.head_of_declaration(id), args.to_vec()))
    }

    /// Note that `annotation` is what a callable returns. `Never` written
    /// there means that a call leaves the caller, as a call to `panic` does.
    pub(super) fn note_return_annotation(&mut self, annotation: Option<&Spanned<TypeExpr>>) {
        if let Some((TypeExpr::Named { .. }, span)) = annotation {
            self.return_annotations
                .insert(SpanKey::in_module(span, self.current_module_idx));
        }
    }

    /// Omitted `ActorError` parameters default to the uninhabited `Never`.
    pub(super) fn resolve_type_expr_tracking_holes_with_context(
        &mut self,
        te: &Spanned<TypeExpr>,
        hole_vars: &mut Vec<TypeVar>,
        context: TypeResolutionContext,
    ) -> Ty {
        let retained = (self.current_module_idx == 0)
            .then(|| {
                self.session_type_seed
                    .as_ref()?
                    .annotations
                    .get(&(te.1.start, te.1.end))
            })
            .flatten()
            .map(crate::ResolvedTy::to_ty);
        let mut ty =
            retained.unwrap_or_else(|| self.resolve_type_expr_inner(te, hole_vars, context));
        if let Ty::Named { head, args } = &mut ty {
            if *head == crate::KnownDecl::ActorError.head() {
                args.resize_with(args.len().max(2), Ty::never_type);
            } else if *head == crate::TypeHead::Builtin(crate::BuiltinType::Result) {
                // In `Result<A, StartError>`, the success type determines the
                // actor in the sealed retry payload.
                if let [member, Ty::Named { head, args }] = args.as_mut_slice() {
                    if *head == crate::KnownDecl::StartError.head() && args.is_empty() {
                        args.push(member.clone());
                    }
                }
            }
        }
        self.canonicalize_actor_handles(&mut ty);
        if let Ty::Named {
            head:
                crate::TypeHead::Builtin(
                    kind @ (crate::BuiltinType::Children | crate::BuiltinType::StartKeys),
                ),
            args,
        } = &ty
        {
            let valid = match args.as_slice() {
                [arg] => match self.normalize_for_use(arg) {
                    Ty::Error
                    | Ty::Var(_)
                    | Ty::AssocType { .. }
                    | Ty::Named {
                        head: crate::TypeHead::Param(_),
                        ..
                    } => true,
                    Ty::Named {
                        head: crate::TypeHead::Actor(actor),
                        ..
                    } => self.defs.kind(actor.id.declaration()) == crate::DeclarationKind::Actor,
                    _ => false,
                },
                _ => false,
            };
            if !valid {
                self.report_error(
                    TypeErrorKind::ActorRequired,
                    &te.1,
                    format!(
                        "`{}` requires one actor type as its member type. Supply the name of an actor",
                        kind.canonical_name()
                    ),
                );
                return Ty::Error;
            }
        }
        if !matches!(ty, Ty::Error) {
            if let TypeExpr::Named { path, .. } = &te.0 {
                self.resolve_type_path_head(path);
            }
        }
        let site = SpanKey::in_module(&te.1, self.current_module_idx);
        if ty == Ty::never_type() && self.return_annotations.contains(&site) {
            ty = Ty::Never;
        }
        let annotation_ty = self.project_assoc_types(&ty);
        self.annotation_types
            .insert(site, (annotation_ty, self.current_module.clone()));
        ty
    }

    /// Rewrite every written actor name in a resolved type to the actor's
    /// handle carrier.
    ///
    /// An actor is the type of its handle: a field, parameter, return,
    /// element or type argument written `Orders` holds the actor, so the one
    /// place that decides it is here, from the declaration the checker already
    /// registered. Downstream stages read the `ActorHandle` discriminator and
    /// never re-derive the fact from a name.
    ///
    /// A handler-style trait (its methods take no `self` receiver, so an actor
    /// satisfies it structurally through its `receive fn`s) names an actor the
    /// same way: `attach(handler: TlsHandler)` takes the handle of any
    /// actor that satisfies the trait.
    pub(super) fn canonicalize_actor_handles(&self, ty: &mut Ty) {
        match ty {
            Ty::GenericCallable {
                parameters,
                callable,
            } => {
                self.canonicalize_actor_handles(callable);
                for parameter in parameters {
                    for bound in &mut parameter.bounds {
                        for ty in bound
                            .args
                            .iter_mut()
                            .chain(bound.assoc_bindings.iter_mut().map(|(_, ty)| ty))
                        {
                            self.canonicalize_actor_handles(ty);
                        }
                    }
                }
            }
            Ty::Named { head, args } => {
                for argument in args.iter_mut() {
                    self.canonicalize_actor_handles(argument);
                }
                // A binder is its own type, even when an actor or handler
                // trait elsewhere shares its spelling.
                if let crate::TypeHead::Nominal(nominal) = *head {
                    if self.nominal_is_actor_handle(nominal) {
                        *head = crate::TypeHead::Actor(nominal);
                    }
                }
            }
            Ty::Tuple(items) => {
                for item in items {
                    self.canonicalize_actor_handles(item);
                }
            }
            Ty::Array(inner, _) | Ty::Slice(inner) | Ty::Task(inner) => {
                self.canonicalize_actor_handles(inner);
            }
            Ty::Pointer { pointee, .. } | Ty::Borrow { pointee } => {
                self.canonicalize_actor_handles(pointee);
            }
            Ty::Function { params, ret, .. } => {
                for param in params {
                    self.canonicalize_actor_handles(&mut param.ty);
                }
                self.canonicalize_actor_handles(ret);
            }
            Ty::Closure {
                params,
                ret,
                captures,
                ..
            } => {
                for param in params
                    .iter_mut()
                    .map(|parameter| &mut parameter.ty)
                    .chain(captures.iter_mut())
                {
                    self.canonicalize_actor_handles(param);
                }
                self.canonicalize_actor_handles(ret);
            }
            _ => {}
        }
    }

    /// Whether a written nominal names an actor handle: a declared actor or
    /// supervisor, or a handler-style trait an actor satisfies structurally.
    ///
    /// The nominal's declaration decides it. Its spelling is display data and
    /// differs between the declaring file and a file that imports it, so a
    /// lookup by spelling misses an imported supervisor.
    fn nominal_is_actor_handle(&self, nominal: crate::NominalHead) -> bool {
        let declaration = nominal.id.declaration();
        matches!(
            self.defs.kind(declaration),
            crate::DeclarationKind::Actor | crate::DeclarationKind::Supervisor
        ) || self.trait_is_handler_style(declaration)
    }

    #[expect(
        clippy::too_many_lines,
        reason = "generic instantiation requires many cases"
    )]
    fn resolve_type_expr_inner(
        &mut self,
        te: &Spanned<TypeExpr>,
        hole_vars: &mut Vec<TypeVar>,
        context: TypeResolutionContext,
    ) -> Ty {
        match &te.0 {
            TypeExpr::QualifiedAssocPath(path) => {
                self.resolve_qualified_assoc_projection(path, &te.1, hole_vars, context)
            }
            TypeExpr::Named {
                path: named_path,
                type_args,
            } => {
                let single = named_path.as_single().map(|id| id.name.as_str());
                if single == Some("CancellationToken") {
                    self.report_error(
                        TypeErrorKind::UndefinedType,
                        &te.1,
                        "public cancellation tokens are unavailable. Use scope, fork and select for structured cancellation".to_string(),
                    );
                    return Ty::Error;
                }
                if single == Some("Self") {
                    if let Some((_, self_ty)) = &self.current_self_type {
                        return self_ty.clone();
                    }
                    // Outside an impl, `Self` is the declaring trait's abstract
                    // receiver binder.
                    if type_args.as_ref().is_none_or(Vec::is_empty) {
                        if let Some(id) = self.current_declaration_module().and_then(|module| {
                            self.scopes
                                .source_type_parameter(module, &te.1, Ident::new("Self"))
                        }) {
                            return Ty::param(crate::ParamHead::new(id, Symbol::intern("Self")));
                        }
                        if let Some(owner) = self.current_trait_for_self_projection {
                            return Ty::param(crate::ParamHead::receiver(owner));
                        }
                        self.report_error(
                            TypeErrorKind::UndefinedType,
                            &te.1,
                            "Self requires a declaring type or trait".to_string(),
                        );
                        return Ty::Error;
                    }
                }
                let self_assoc_name: Option<std::borrow::Cow<'_, str>> =
                    match named_path.segments.as_slice() {
                        [(base, _), (assoc, _)] if base.name == hew_parser::ast::sym::SELF_TYPE => {
                            Some(std::borrow::Cow::Borrowed(assoc.name.as_str()))
                        }
                        [(base, _), rest @ ..]
                            if base.name == hew_parser::ast::sym::SELF_TYPE && !rest.is_empty() =>
                        {
                            Some(std::borrow::Cow::Owned(
                                rest.iter()
                                    .map(|(segment, _)| segment.name.as_str())
                                    .collect::<Vec<_>>()
                                    .join("."),
                            ))
                        }
                        [(segment, _)] => segment
                            .name
                            .as_str()
                            .strip_prefix("Self::")
                            .map(std::borrow::Cow::Borrowed),
                        _ => None,
                    };
                if let Some(alias_name) = self_assoc_name.as_deref() {
                    // Generated ordinary providers explicitly bind Self as a
                    // function type parameter. Resolve that lexical binder
                    // before the enclosing trait's implicit receiver.
                    if self
                        .current_declaration_module()
                        .and_then(|module| {
                            self.scopes
                                .source_type_parameter(module, &te.1, Ident::new("Self"))
                        })
                        .is_some_and(|id| {
                            !crate::ParamHead::new(id, Symbol::intern("Self")).is_receiver()
                        })
                    {
                        if let Some(projected) =
                            self.try_resolve_assoc_projection(Ident::new("Self"), alias_name, &te.1)
                        {
                            return projected;
                        }
                    }
                    // Resolving a trait method's declared signature: the
                    // `Self::Bar` projection must materialize as a deferred
                    // `Ty::AssocType` carrier so downstream call sites (where
                    // `Self` substitutes to a concrete type or a type param
                    // with an `Iterator<Item = …>` bound) can collapse it.
                    //
                    // A lookup can resolve a trait signature inside another
                    // impl's alias scope. The trait signature owns its Self
                    // binder and the arguments that impl checking substitutes.
                    if let Some(trait_id) = self.current_trait_for_self_projection {
                        let owners = self.associated_type_owners(trait_id, alias_name);
                        if owners.is_empty() {
                            self.report_error(
                                TypeErrorKind::UndefinedType,
                                &te.1,
                                format!("undefined associated type `Self.{alias_name}`"),
                            );
                            return Ty::Error;
                        }
                        let [owner] = owners.as_slice() else {
                            self.report_error(
                                TypeErrorKind::AssocItemAmbiguous,
                                &te.1,
                                format!(
                                    "associated type `Self.{alias_name}` must have one declaring trait, but {} declare it. Qualify the projection with the intended trait",
                                    owners.len()
                                ),
                            );
                            return Ty::Error;
                        };
                        let base = Ty::param(crate::ParamHead::receiver(trait_id));
                        let application = self.trait_self_application(trait_id);
                        let Some(trait_args) = self.projection_application_args(
                            &base,
                            &[application],
                            *owner,
                            alias_name,
                            &te.1,
                        ) else {
                            return Ty::Error;
                        };
                        return Ty::AssocType {
                            base: Box::new(base),
                            trait_id: *owner,
                            trait_name: self.defs.path(*owner).into(),
                            trait_args,
                            assoc_name: alias_name.into(),
                        };
                    }
                    if let Some(alias_ty) = self.resolve_impl_associated_type(alias_name) {
                        if type_args.as_ref().is_some_and(|args| !args.is_empty()) {
                            let should_report = self
                                .impl_alias_scopes
                                .last()
                                .is_some_and(|s| s.report_missing);
                            let err_span = self.impl_alias_scopes.last().map(|s| s.span.clone());
                            if should_report {
                                if let Some(sp) = err_span {
                                    self.report_error(
                                        TypeErrorKind::ArityMismatch,
                                        &sp,
                                        format!(
                                            "associated type `Self.{alias_name}` does not take type arguments"
                                        ),
                                    );
                                }
                            }
                        }
                        return alias_ty;
                    }
                    self.report_error(
                        TypeErrorKind::UndefinedType,
                        &te.1,
                        format!("undefined associated type `Self.{alias_name}`"),
                    );
                    return Ty::Error;
                }
                // REPRESENTATION: `T::Bar` projections — the parser stringifies
                // these as `Named { name: "T::Bar" }`. Split here, locate `T`
                // as a generic type param in the current scope, scan its
                // bounds for a trait that declares `Bar`, and materialize a
                // `Ty::AssocType` carrier that propagates through unification
                // until monomorphization collapses it.
                //
                // Diagnostics: missing-bound (T not a known type param with
                // bounds), missing-assoc (no bound declares `Bar`), and
                // ambiguous (more than one bound declares `Bar`) are all
                // typed errors here. No silent pass-through.
                // Dotted paths are also the module-qualified nominal
                // surface. Treat a direct `T.Item` as an associated-type
                // projection only when `T` is a type parameter in scope;
                // otherwise leave it for nominal resolution below.
                if let [(base, _), (assoc_name, _)] = named_path.segments.as_slice() {
                    if let Some(ty) =
                        self.try_resolve_assoc_projection(*base, assoc_name.name.as_str(), &te.1)
                    {
                        return ty;
                    }
                }
                if let Some((base_name, assoc_name)) = single.and_then(|s| s.split_once("::")) {
                    // Multi-segment projections (`T::Iter::Bar`) are not supported.
                    if assoc_name.contains("::") {
                        self.report_error(
                            TypeErrorKind::CheckerInvariant,
                            &te.1,
                            format!(
                                "multi-segment associated-type projections like `{base_name}::{assoc_name}` are not supported; \
                                 introduce an intermediate type parameter and report this compiler bug"
                            ),
                        );
                        return Ty::Error;
                    }
                    if let Some(ty) =
                        self.try_resolve_assoc_projection(Ident::new(base_name), assoc_name, &te.1)
                    {
                        return ty;
                    }
                    // `base_name` is not a type parameter in scope, so
                    // `base_name::Type` cannot be an associated-type
                    // projection. In Hew, module-qualified type references
                    // use `.` not `::` (e.g. `geometry.Point`). Emit a
                    // targeted hint so users don't see a bare UndefinedType.
                    self.report_error_with_suggestions(
                        TypeErrorKind::UndefinedType,
                        &te.1,
                        format!("unknown type `{base_name}::{assoc_name}`; `::` is not the module separator in type position"),
                        vec![format!("use `{base_name}.{assoc_name}` instead of `{base_name}::{assoc_name}`")],
                    );
                    return Ty::Error;
                }
                // Reject user-written `Task<T>` in any type-annotation position.
                //
                // `Task<T>` is a compiler-internal type produced exclusively by
                // checking `fork`; source annotations cannot name it.
                // Any occurrence of the name "Task" in a user-source type
                // annotation is an error. Emit `E_TASK_TYPE` and
                // return `Ty::Error` so downstream checks don't cascade.
                //
                // Guard: if the user declared their own `Task` type in scope,
                // the reservation does not fire — the user's declaration shadows
                // the compiler-internal name (local-shadows-global rule).
                // The retired actor-handle spellings. An actor is the type of
                // its handle, so `spawn Orders { ... }` has type `Orders` and a
                // field, parameter or element that holds an actor is written
                // with the actor's own name. A user declaration of the same
                // name shadows the reservation.
                // A user declaration shadows a reserved spelling.
                let declared = matches!(
                    single,
                    Some("LocalPid" | "Pid" | "LambdaPid" | "Task" | "Unit")
                ) && matches!(
                    self.resolve_type_path(named_path),
                    Some(super::scope::Resolution::Nominal(_) | super::scope::Resolution::Def(_))
                );
                if !declared && matches!(single, Some("LocalPid" | "Pid" | "LambdaPid")) {
                    let reserved = single.expect("matched reserved actor handle spelling");
                    let written_args: Vec<String> = type_args
                        .iter()
                        .flatten()
                        .map(|argument| self.resolve_type_expr(argument).user_facing().to_string())
                        .collect();
                    let written = if written_args.is_empty() {
                        reserved.to_string()
                    } else {
                        format!("{reserved}<{}>", written_args.join(", "))
                    };
                    let hint = if reserved == "LambdaPid" {
                        "write the anonymous actor's type `actor(M) -> R`".to_string()
                    } else if written_args.len() == 1 {
                        format!("write the actor's own type `{}`", written_args[0])
                    } else {
                        "write the actor's own type".to_string()
                    };
                    if !self
                        .reported_actor_handle_type_spans
                        .insert(SpanKey::in_module(&te.1, self.current_module_idx))
                    {
                        return Ty::Error;
                    }
                    self.report_error_with_suggestions(
                        TypeErrorKind::ActorHandleTypeNotNameable,
                        &te.1,
                        format!(
                            "E_ACTOR_HANDLE_TYPE: `{written}` is not a type; an actor is the \
                             type of its handle"
                        ),
                        vec![hint],
                    );
                    return Ty::Error;
                }
                if !declared && single == Some("Task") {
                    self.report_error(
                        TypeErrorKind::TaskNotNameable,
                        &te.1,
                        "Task<T> is a compiler-internal type and cannot be written in source. \
                         Use `let name = fork expr` to create a task handle; the binding's type is \
                         inferred automatically."
                            .to_string(),
                    );
                    return Ty::Error;
                }
                // Removed aliases: suggest the replacement before the
                // general unknown-type path swallows the name.
                match single {
                    Some("int") => {
                        // Lowercase `int` was never a valid v0.3/v0.4 user-facing
                        // spelling; treat it as an unknown type.
                        self.report_error(
                            TypeErrorKind::UndefinedType,
                            &te.1,
                            "unknown type `int`; use `i64` for fixed 64-bit integers \
                             or `isize` for pointer-sized integers"
                                .to_string(),
                        );
                        return Ty::Error;
                    }
                    Some("Int") => {
                        // `Int` was the v0.3/v0.4 spelling for i64; it is no
                        // longer accepted.  Hard error pointing to the canonical
                        // name so migrated source uses `i64` directly.
                        self.report_error(
                            TypeErrorKind::UndefinedType,
                            &te.1,
                            "unknown type `Int`; use `i64` for fixed 64-bit integers \
                             or `isize` for pointer-sized integers"
                                .to_string(),
                        );
                        return Ty::Error;
                    }
                    Some("uint") => {
                        self.report_error(
                            TypeErrorKind::UndefinedType,
                            &te.1,
                            "unknown type `uint`; use `u64` for fixed 64-bit unsigned integers \
                             or `usize` for pointer-sized unsigned integers"
                                .to_string(),
                        );
                        return Ty::Error;
                    }
                    Some("Unit") if !declared => {
                        // `Unit` is Kotlin / Swift muscle memory; Hew's unit type
                        // is the empty tuple `()`. `BuiltinType::Unit` is an
                        // internal carrier with no user-writable spelling, so a
                        // source `-> Unit` would otherwise resolve to that opaque
                        // builtin and fail downstream as a confusing
                        // `type mismatch: expected `Unit`, found `()``. Reject it
                        // here with the canonical hint. A user-declared
                        // `type Unit` shadows this reservation (local-shadows-global).
                        self.errors.push(
                            TypeError::new(
                                TypeErrorKind::UndefinedType,
                                te.1.clone(),
                                "unknown type `Unit`",
                            )
                            .with_suggestion("the unit type is written `()`")
                            .with_fix(
                                hew_parser::diagnostic::DiagnosticFix::replace(
                                    "Use `()`",
                                    te.1.clone(),
                                    "()",
                                    hew_parser::diagnostic::Applicability::MaybeIncorrect,
                                ),
                            ),
                        );

                        return Ty::Error;
                    }
                    _ => {}
                }
                if let Some(prim) = single.and_then(Ty::from_name) {
                    return prim;
                }
                // Non-primitive: resolve generics, aliases, special types
                let args = type_args.as_ref().map_or(vec![], |ta| {
                    ta.iter()
                        .map(|te| {
                            self.resolve_type_expr_tracking_holes_with_context(
                                te, hole_vars, context,
                            )
                        })
                        .collect()
                });
                // Declaration binders shadow nominal and alias spellings before
                // module qualification changes their source name.
                if let Some(param_name) = single {
                    for scope in self.generic_ctx.iter().rev() {
                        if let Some(ty) = scope.get(param_name) {
                            return ty.clone();
                        }
                    }
                }
                let resolution = self.resolve_type_path(named_path);
                if let Some(ty) =
                    self.named_ty_from_resolution(resolution, named_path, &args, &te.1)
                {
                    return ty;
                }
                self.report_unresolved_named_type(named_path, args, &te.1)
            }
            TypeExpr::Result { ok, err } => {
                let args = vec![
                    self.resolve_type_expr_tracking_holes_with_context(ok, hole_vars, context),
                    self.resolve_type_expr_tracking_holes_with_context(err, hole_vars, context),
                ];
                self.source_builtin_shorthand_nominal("Result", &args)
                    .unwrap_or_else(|| Ty::result(args[0].clone(), args[1].clone()))
            }
            TypeExpr::Fallible { success, error } => {
                let success =
                    self.resolve_type_expr_tracking_holes_with_context(success, hole_vars, context);
                let error =
                    self.resolve_type_expr_tracking_holes_with_context(error, hole_vars, context);
                Ty::result(success, error)
            }
            TypeExpr::Option(inner) => {
                let args =
                    vec![self
                        .resolve_type_expr_tracking_holes_with_context(inner, hole_vars, context)];
                self.source_builtin_shorthand_nominal("Option", &args)
                    .unwrap_or_else(|| Ty::option(args[0].clone()))
            }
            TypeExpr::Tuple(elems) if elems.is_empty() => Ty::Unit,
            TypeExpr::Tuple(elems) => Ty::Tuple(
                elems
                    .iter()
                    .map(|te| {
                        self.resolve_type_expr_tracking_holes_with_context(te, hole_vars, context)
                    })
                    .collect(),
            ),
            TypeExpr::Array { element, size } => Ty::Array(
                Box::new(
                    self.resolve_type_expr_tracking_holes_with_context(element, hole_vars, context),
                ),
                *size,
            ),
            TypeExpr::Slice(element) => Ty::builtin_named(
                BuiltinType::Vec,
                vec![
                    self.resolve_type_expr_tracking_holes_with_context(element, hole_vars, context)
                ],
            ),
            TypeExpr::Function {
                capabilities,
                type_params,
                params,
                return_type,
            } => {
                let parameters = self.declare_callable_parameters(
                    type_params.as_deref().unwrap_or_default(),
                    &te.1,
                    crate::DeclarationKind::CallableType,
                );
                self.generic_ctx.push(
                    parameters
                        .iter()
                        .map(|parameter| (parameter.spelling.to_string(), Ty::param(*parameter)))
                        .collect(),
                );
                let bounds = self.collect_type_param_bounds(type_params.as_ref(), None, hole_vars);
                self.current_type_param_bounds.push(bounds.clone());
                self.note_return_annotation(Some(return_type));
                let callable = Ty::Function {
                    capabilities: *capabilities,
                    params: params
                        .iter()
                        .map(|parameter| {
                            parameter.map(|te| {
                                let ty = self.resolve_type_expr_tracking_holes_with_context(
                                    te, hole_vars, context,
                                );
                                self.callback_parameter(ty, &te.1, false)
                            })
                        })
                        .collect(),
                    ret: Box::new(self.resolve_type_expr_tracking_holes_with_context(
                        return_type,
                        hole_vars,
                        context,
                    )),
                };
                self.current_type_param_bounds.pop();
                self.generic_ctx.pop();
                if parameters.is_empty() {
                    callable
                } else {
                    let scheme = Ty::GenericCallable {
                        parameters: self.callable_type_parameters(&parameters, &bounds),
                        callable: Box::new(callable),
                    };
                    if let Some(owner) = parameters[0].id.declaration_owner() {
                        self.insert_fn_sig(
                            owner,
                            Self::generic_callable_signature(&scheme)
                                .expect("quantified callable signature"),
                        );
                    }
                    scheme
                }
            }
            TypeExpr::ActorFn {
                params,
                return_type,
            } => {
                let resolved: Vec<Ty> = params
                    .iter()
                    .map(|te| {
                        self.resolve_type_expr_tracking_holes_with_context(te, hole_vars, context)
                    })
                    .collect();
                // An anonymous actor takes one message per turn, so several
                // written parameters describe one tuple message.
                let msg = match resolved.len() {
                    0 => Ty::Tuple(Vec::new()),
                    1 => resolved.into_iter().next().unwrap_or(Ty::Error),
                    _ => Ty::Tuple(resolved),
                };
                let reply = self.resolve_type_expr_tracking_holes_with_context(
                    return_type,
                    hole_vars,
                    context,
                );
                Ty::actor_fn(msg, reply)
            }
            TypeExpr::Pointer {
                is_mutable,
                pointee,
            } => Ty::Pointer {
                is_mutable: *is_mutable,
                pointee: Box::new(
                    self.resolve_type_expr_tracking_holes_with_context(pointee, hole_vars, context),
                ),
            },
            TypeExpr::Borrow(inner) if context == TypeResolutionContext::ExternSignature => {
                Ty::Borrow {
                    pointee: Box::new(
                        self.resolve_type_expr_tracking_holes_with_context(
                            inner, hole_vars, context,
                        ),
                    ),
                }
            }
            TypeExpr::Borrow(_) => {
                let span_key = SpanKey::in_module(&te.1, self.current_module_idx);
                if self.reported_borrow_types_outside_extern.insert(span_key) {
                    self.report_error(
                        TypeErrorKind::BorrowTypeOutsideExternSignature,
                        &te.1,
                        "`&T` is only allowed in `extern` function signatures; write `T` in \
                         ordinary Hew code"
                            .to_string(),
                    );
                }
                Ty::Error
            }
            TypeExpr::TraitObject(bounds) => {
                let mut traits: Vec<_> = bounds
                    .iter()
                    .map(|bound| self.resolve_trait_object_bound(bound, &te.1, hole_vars, context))
                    .collect();
                crate::ty::TraitObjectBound::sort_canonical(&mut traits);
                Ty::TraitObject { traits }
            }
            TypeExpr::Infer => {
                let var = TypeVar::fresh();
                hole_vars.push(var);
                Ty::Var(var)
            }
        }
    }
}

/// The refusal of a range bound whose type is not an integer.
pub(super) fn range_bound_type_error(bound: &Ty, span: &Span) -> TypeError {
    let mut err = TypeError::new(
        TypeErrorKind::RangeBoundTypes,
        span.clone(),
        format!(
            "a range's bounds are integers; found `{}`",
            bound.user_facing()
        ),
    );
    if *bound == Ty::Char {
        err.suggestions.push(
            "a range pattern such as `'a'..='z'` matches characters; to step through them, \
             range over the `u32` scalar values and convert each with `try_to_char()`"
                .to_string(),
        );
    }
    err
}

#[cfg(test)]
mod alias_cycle_graph_tests {
    use super::*;
    use crate::module_registry::ModuleRegistry;

    fn alias(
        checker: &mut Checker,
        name: &str,
        parameters: Vec<crate::ParamHead>,
        target: Ty,
    ) -> crate::DefId {
        let declaration = checker.defs.mint_for_test(name);
        checker.type_aliases.insert(
            declaration,
            TypeAliasDef {
                declaration,
                type_params: parameters,
                target,
                source_module: None,
                file_index: 0,
            },
        );
        declaration
    }

    #[test]
    fn finite_nested_alias_arguments_resolve_at_source_use() {
        let source = "type Identity<T> = T;
                      type Nested<T> = Identity<Identity<T>>;
                      fn unwrap(value: Nested<i64>) -> i64 { value }
                      fn main() { let answer: i64 = unwrap(7); }";
        let parsed = hew_parser::parse(source);
        assert!(parsed.errors.is_empty(), "{:?}", parsed.errors);
        let mut checker = Checker::new(ModuleRegistry::new(Vec::new()));
        let output = checker.check_program(&parsed.program);
        assert!(output.errors.is_empty(), "{:?}", output.errors);
        assert!(output.expr_types.values().any(|ty| *ty == Ty::I64));
    }

    #[test]
    fn alias_cycle_query_retains_solved_shared_descendants() {
        let mut checker = Checker::new(ModuleRegistry::new(Vec::new()));
        let leaf = alias(&mut checker, "Alias0", vec![], Ty::I64);
        let mut root = leaf;
        for level in 1..=24 {
            let previous = Ty::named_in(&checker.defs, &format!("Alias{}", level - 1), vec![]);
            root = alias(
                &mut checker,
                &format!("Alias{level}"),
                vec![],
                Ty::Tuple(vec![previous.clone(), previous]),
            );
        }
        assert!(!checker.alias_expansion_is_recursive(root));
        checker.type_aliases.get_mut(&leaf).unwrap().target =
            Ty::named_in(&checker.defs, "Alias24", vec![]);
        assert!(checker.alias_expansion_is_recursive(root));
    }

    #[test]
    fn alias_cycle_query_distinguishes_finite_nested_arguments_from_growth() {
        let mut checker = Checker::new(ModuleRegistry::new(Vec::new()));
        let parameter = crate::ParamHead::for_test("T");
        alias(
            &mut checker,
            "Identity",
            vec![parameter],
            Ty::param(parameter),
        );
        let nested = Ty::named_in(
            &checker.defs,
            "Identity",
            vec![Ty::named_in(
                &checker.defs,
                "Identity",
                vec![Ty::param(parameter)],
            )],
        );
        let finite = alias(&mut checker, "Finite", vec![parameter], nested);
        assert!(!checker.alias_expansion_is_recursive(finite));
        let growing = alias(&mut checker, "Growing", vec![parameter], Ty::Error);
        checker.type_aliases.get_mut(&growing).unwrap().target = Ty::named_in(
            &checker.defs,
            "Growing",
            vec![Ty::builtin_named(
                BuiltinType::Vec,
                vec![Ty::param(parameter)],
            )],
        );
        assert!(checker.alias_expansion_is_recursive(growing));
        let function = Ty::Function {
            capabilities: crate::CallableCapabilities::default(),
            params: vec![],
            ret: Box::new(Ty::param(parameter)),
        };
        checker.type_aliases.get_mut(&growing).unwrap().target =
            Ty::named_in(&checker.defs, "Growing", vec![function]);
        assert!(
            checker.alias_expansion_is_recursive(growing),
            "function-wrapped type arguments are genuine alias growth too"
        );
        let root = Ty::named_in(&checker.defs, "Growing", vec![Ty::I64]);
        assert_eq!(checker.normalize_for_use(&root), Ty::Error);
    }
}
