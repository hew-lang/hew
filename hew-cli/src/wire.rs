//! Wire schema compatibility and service interface emission.

use std::collections::{BTreeMap, BTreeSet};

use hew_parser::ast::{
    ActorDecl, Item, Program, Spanned, TypeBodyItem, TypeDecl, TypeDeclKind, TypeExpr, VariantKind,
    Visibility,
};
use hew_types::service_contract::Operation;
use hew_types::{
    ActorHandlerDescriptor, DeclarationKind, DeclarationOccurrence, ModuleId, ParamHead,
    ResolvedTy, TypeFactService, TypeHead,
};

// Snapshots of checked schema facts for comparison across independent compilations.

#[derive(Debug, PartialEq)]
enum WireSchemaKind {
    Struct,
    Enum,
}

#[derive(Debug)]
struct WireSchemaField {
    name: String,
    key: String,
    ty: SchemaType,
    field_number: u32,
    is_optional: bool,
    is_deprecated: bool,
}

#[derive(Debug)]
struct WireSchema {
    name: String,
    kind: WireSchemaKind,
    open: bool,
    parameters: usize,
    fields: Vec<WireSchemaField>,
    variants: Vec<WireVariant>,
}

#[derive(Debug)]
struct WireVariant {
    name: String,
    tag: u32,
    payload: WirePayload,
}

#[derive(Debug)]
enum WirePayload {
    Unit,
    Tuple(Vec<SchemaType>),
    Struct(Vec<(String, SchemaType)>),
}

/// Equality uses the declaration's generic parameter positions, so renaming
/// a binder cannot change a schema. Diagnostics show those positions as well.
#[derive(Debug, Clone)]
struct SchemaType {
    spelling: String,
    identity: String,
}

impl SchemaType {
    fn new(ty: &ResolvedTy, parameters: &[ParamHead], local: &WireModule<'_>) -> Self {
        Self {
            spelling: ty.user_facing().to_string(),
            identity: schema_type_identity(ty, parameters, local),
        }
    }
}

impl PartialEq for SchemaType {
    fn eq(&self, other: &Self) -> bool {
        self.identity == other.identity
    }
}

impl std::fmt::Display for SchemaType {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        if self.identity == self.spelling {
            f.write_str(&self.spelling)
        } else {
            write!(f, "{} (schema {})", self.spelling, self.identity)
        }
    }
}

/// A wire schema with optional version metadata.
struct VersionedWireSchema {
    schema: WireSchema,
    version: Option<u32>,
    min_version: Option<u32>,
    /// Per-field `since` version, keyed by field number.
    field_since: BTreeMap<u32, u32>,
}

#[derive(Debug, Default)]
struct CompatibilityReport {
    errors: Vec<String>,
    warnings: Vec<String>,
}

impl CompatibilityReport {
    fn print(&self) {
        for error in &self.errors {
            eprintln!("error: {error}");
        }
        for warning in &self.warnings {
            eprintln!("warning: {warning}");
        }
        eprintln!(
            "wire check: {} error(s), {} warning(s)",
            self.errors.len(),
            self.warnings.len()
        );
    }

    fn has_errors(&self) -> bool {
        !self.errors.is_empty()
    }
}

pub fn cmd_wire(args: &crate::args::WireCommand) {
    match &args.command {
        crate::args::WireSubcommand::Emit(args) => {
            match emit_interface(
                &args.input.display().to_string(),
                &args.actor,
                args.package.as_deref(),
            ) {
                Ok(source) => print!("{source}"),
                Err(error) => {
                    eprintln!("error: {error}");
                    std::process::exit(1);
                }
            }
        }
        crate::args::WireSubcommand::Check(check_args) => {
            let input = check_args.input.display().to_string();
            let against = check_args.against.display().to_string();
            let report = match run_wire_check(&input, &against) {
                Ok(report) => report,
                Err(error) => {
                    eprintln!("{error}");
                    std::process::exit(1);
                }
            };
            report.print();
            if report.has_errors() {
                std::process::exit(1);
            }
        }
    }
}

fn run_wire_check(current_path: &str, baseline_path: &str) -> Result<CompatibilityReport, String> {
    let mut frontend =
        hew_compile::SourceAnalysisBatch::new(hew_compile::FrontendOptions::default());
    let current = load_source(current_path, &mut frontend)?;
    let baseline = load_source(baseline_path, &mut frontend)?;
    let mut current = WireModule::select(&current, current_path)?;
    let mut baseline = WireModule::select(&baseline, baseline_path)?;
    let published = service_signatures(&mut baseline, None)?;
    let actual = if published.is_empty() {
        BTreeMap::new()
    } else {
        service_signatures(&mut current, Some(&published))?
    };
    let mut current_schemas = extract_wire_schemas(&current, &baseline.payloads)?;
    let baseline_schemas = extract_wire_schemas(&baseline, &current.payloads)?;
    if !published.is_empty() {
        // An emitted interface projects just one service. A sibling service's
        // records cannot add required fields to the published contract.
        let required = build_wire_map(&baseline_schemas);
        current_schemas.retain(|schema| required.contains_key(schema.schema.name.as_str()));
    }
    let mut report = compare_wire_schemas(&current_schemas, &baseline_schemas);
    if !published.is_empty() {
        for (operation, signature) in &published {
            match actual.get(operation) {
                None => report
                    .errors
                    .push(format!("missing service operation `{operation}`")),
                Some(found)
                    if found.identity != signature.identity
                        && !matches!((&found.concrete, &signature.concrete),
                        (Some(new), Some(old)) if new.extends_open_enums(old)) =>
                {
                    report.errors.push(format!(
                        "service operation `{operation}` {}",
                        found.explain(signature)
                    ));
                }
                _ => {}
            }
        }
    }
    Ok(report)
}

// Keep the checked facts beside the admission key. Only the key is published.
struct ServiceSignature {
    identity: String,
    concrete: Option<Operation>,
    parameters: usize,
    request: Vec<String>,
    reply: String,
    failure: Option<String>,
}

impl ServiceSignature {
    fn new(
        handler: &ActorHandlerDescriptor,
        concrete: Option<Operation>,
        parameters: &[ParamHead],
        module: &WireModule<'_>,
    ) -> Result<Self, String> {
        let ty = |t: &ResolvedTy| schema_type_identity(t, parameters, module);
        let request = handler.param_tys.iter().map(ty).collect::<Vec<_>>();
        let identity = match &concrete {
            Some(operation) => operation.identity()?,
            None => format!(
                "{}({})->{} fails={}",
                parameters.len(),
                request.join(","),
                ty(&handler.return_ty),
                handler.declared_failure
            ),
        };
        // A declared failure lowers to Result, which can also be an ordinary reply.
        let (reply, failure) = if handler.declared_failure {
            let ResolvedTy::Named {
                head: TypeHead::Builtin(hew_types::BuiltinType::Result),
                args,
                ..
            } = &handler.return_ty
            else {
                return Err("missing checked service failure type".into());
            };
            let [value, error] = args.as_slice() else {
                return Err("missing checked service failure type".into());
            };
            (ty(value), Some(ty(error)))
        } else {
            (ty(&handler.return_ty), None)
        };
        Ok(Self {
            identity,
            concrete,
            parameters: parameters.len(),
            request,
            reply,
            failure,
        })
    }

    fn explain(&self, old: &Self) -> String {
        let mut changes = Vec::new();
        if old.parameters != self.parameters {
            changes.push(format!(
                "changed type parameter count from {} to {}",
                old.parameters, self.parameters
            ));
        }
        if old.request != self.request {
            changes.push(format!(
                "changed request from `({})` to `({})`",
                old.request.join(", "),
                self.request.join(", ")
            ));
        }
        if old.reply != self.reply {
            changes.push(format!(
                "changed reply from `{}` to `{}`",
                old.reply, self.reply
            ));
        }
        match (&old.failure, &self.failure) {
            (Some(from), Some(to)) if from != to => {
                changes.push(format!("changed failure from `{from}` to `{to}`"));
            }
            (None, Some(to)) => changes.push(format!("added `fails {to}`")),
            (Some(from), None) => changes.push(format!("removed `fails {from}`")),
            _ => {}
        }
        if let (Some(before), Some(after)) = (&old.concrete, &self.concrete) {
            if before.arguments != after.arguments {
                changes.push(format!(
                    "changed type arguments from `<{}>` to `<{}>`",
                    before.arguments.join(", "),
                    after.arguments.join(", ")
                ));
            }
            changes.extend(after.schema_changes(before));
        }
        if changes.is_empty() {
            // Opaque generic data can change which plans are reachable
            // without changing a member of a shared schema.
            return "changed the set of payload schemas".into();
        }
        changes.join(", ")
    }
}

// Each reachable declaration needs a unique name in the standalone module.
type Payloads = BTreeMap<hew_parser::ast::Symbol, hew_types::NominalId>;

// A package entry is checked through a synthetic importing root. Use the
// selected file's module for both the items and their declaration identities.
struct WireModule<'a> {
    payloads: Payloads,
    checked: &'a hew_types::TypeCheckOutput,
    program: &'a Program,
    items: &'a [Spanned<Item>],
    primary: Option<ModuleId>,
    // Directory modules share a namespace but each file owns its spans.
    owners: Vec<Option<ModuleId>>,
}

impl<'a> WireModule<'a> {
    fn select(state: &'a hew_compile::DocumentFrontendState, path: &str) -> Result<Self, String> {
        let checked = state
            .typecheck_result
            .as_ref()
            .and_then(|result| result.tco.as_ref())
            .ok_or_else(|| format!("missing checked declarations in {path}"))?;
        let program = checked
            .normalized_program
            .as_ref()
            .map_or(&state.program, |normalized| &normalized.program);
        let defs = &checked.defs;
        let module = defs
            .module_for_source(std::path::Path::new(path))
            .or(defs.root_module());
        Self::for_module(checked, program, module)
            .ok_or_else(|| format!("cannot locate the checked module for {path}"))
    }

    fn for_module(
        checked: &'a hew_types::TypeCheckOutput,
        program: &'a Program,
        module: Option<ModuleId>,
    ) -> Option<Self> {
        let defs = &checked.defs;
        if module == defs.root_module() {
            return Some(Self {
                payloads: Payloads::new(),
                checked,
                program,
                items: &program.items,
                primary: module,
                owners: Vec::new(),
            });
        }
        let graph = program.module_graph.as_ref()?;
        let source = graph.modules.values().find(|source| {
            defs.module_for_path(&source.id.dotted()) == module
                || source
                    .source_paths
                    .iter()
                    .any(|path| defs.module_for_source(path) == module)
        })?;
        let primary = source
            .source_paths
            .first()
            .and_then(|path| defs.module_for_source(path))
            .or(module);
        let owners = graph
            .item_sources
            .get(&source.id.dotted())
            .into_iter()
            .flatten()
            .map(|path| defs.module_for_source(path))
            .collect();
        Some(Self {
            payloads: Payloads::new(),
            checked,
            program,
            items: &source.items,
            primary,
            owners,
        })
    }

    fn owns(&self, id: hew_types::NominalId) -> bool {
        let owner = self.checked.defs.module(id.declaration());
        owner == self.primary || self.owners.contains(&owner)
    }

    fn site(&self, ordinal: usize, kind: DeclarationKind) -> DeclarationOccurrence {
        let owner = self.owners.get(ordinal).copied().flatten().or(self.primary);
        DeclarationOccurrence::new_with_synthetic_ordinal(
            owner,
            &self.items[ordinal].1,
            ordinal,
            kind,
            0,
        )
    }
}

// Each published operation requires exact admission as well as field evolution
// checks. Compare the same concrete identities that native imports use.
// For open type families compare binder positions until specialization.
fn service_signatures(
    module: &mut WireModule<'_>,
    published: Option<&BTreeMap<String, ServiceSignature>>,
) -> Result<BTreeMap<String, ServiceSignature>, String> {
    let checked = module.checked;
    let facts = TypeFactService::new(
        checked.type_fact_context.clone(),
        checked.type_facts.clone(),
    );
    let mut operations: BTreeMap<String, ServiceSignature> = BTreeMap::new();
    let defs = &checked.defs;
    for (_, id) in defs
        .declarations()
        .filter(|(site, _)| site.kind() == DeclarationKind::Actor)
    {
        let nominal = hew_types::NominalId::of_declaration(id);
        let local = module.owns(nominal);
        if !local && (published.is_none() || !defs.visibility(id).is_pub()) {
            continue;
        }
        let protocol = checked
            .actor_protocol_descriptors
            .get(defs.path(id))
            .ok_or_else(|| format!("no checked protocol for actor `{}`", defs.path(id)))?;
        // A qualified public provider can satisfy its own projected contract.
        // Imported interfaces and unrelated bare names grant no such evidence.
        if !local && (protocol.is_interface || protocol.wire_owner.is_none()) {
            continue;
        }
        for handler in protocol.handlers.iter().filter(|h| h.wire) {
            if published.is_some_and(|operations| !operations.contains_key(&handler.wire_identity))
            {
                continue;
            }
            for ty in handler.param_tys.iter().chain([&handler.return_ty]) {
                collect_data(ty, &facts, &mut module.payloads)?;
            }
            let decl = facts
                .context()
                .declarations()
                .get(&nominal)
                .ok_or("missing service declaration")?;
            let signature = if decl.type_params.is_empty() {
                let args = protocol
                    .service_interface
                    .as_ref()
                    .map_or(&[][..], |(_, args)| args.as_slice());
                let operation = facts.service_operation(
                    &handler.wire_identity,
                    args,
                    &handler.param_tys,
                    &handler.return_ty,
                    handler.declared_failure,
                    hew_types::PointerWidth::Bits64,
                )?;
                ServiceSignature::new(handler, Some(operation), &[], module)?
            } else {
                ServiceSignature::new(handler, None, &decl.type_params, module)?
            };
            let key = handler.wire_identity.clone();
            if operations
                .get(&key)
                .is_some_and(|old| old.identity != signature.identity)
            {
                return Err(format!("ambiguous service operation `{key}`"));
            }
            operations.insert(key, signature);
        }
    }
    Ok(operations)
}

fn load_source(
    path: &str,
    frontend: &mut hew_compile::SourceAnalysisBatch,
) -> Result<hew_compile::DocumentFrontendState, String> {
    let source =
        std::fs::read_to_string(path).map_err(|error| format!("cannot read {path}: {error}"))?;
    let state = frontend.run_source_frontend(&source, path);
    crate::compile::render_frontend_diagnostics(&state.diagnostics);
    if let Some(failure) = state.stopped {
        return Err(format!("cannot check {path}: {}", failure.message));
    }
    Ok(state)
}

fn emit_interface(
    path: &str,
    actor: &str,
    package: Option<&std::path::Path>,
) -> Result<String, String> {
    let mut frontend =
        hew_compile::SourceAnalysisBatch::new(hew_compile::FrontendOptions::default());
    let state = load_source(path, &mut frontend)?;
    let module = WireModule::select(&state, path)?;
    let checked = module.checked;
    let defs = &checked.defs;
    let mut matches = defs.declarations().filter(|(site, id)| {
        if site.kind() != DeclarationKind::Actor {
            return false;
        }
        let selected = if actor.contains('.') {
            defs.dotted_declaration_path(*id) == actor
        } else {
            module.owns(hew_types::NominalId::of_declaration(*id))
                && defs.name(*id).as_str() == actor
        };
        selected
            && checked
                .actor_protocol_descriptors
                .get(defs.path(*id))
                .is_some_and(|protocol| !protocol.is_interface)
    });
    let (site, id) = matches
        .next()
        .ok_or_else(|| format!("no actor named `{actor}` in {path}"))?;
    if matches.next().is_some() {
        return Err(format!("ambiguous actor `{actor}` in {path}"));
    }
    if !module.owns(hew_types::NominalId::of_declaration(id)) && !defs.visibility(id).is_pub() {
        return Err(format!("cannot emit private actor `{actor}`"));
    }
    let provider = &checked.actor_protocol_descriptors[defs.path(id)];

    // A declared interface owns its public names and binders, even when the
    // implementation uses a module alias or specializes a type parameter.
    let (protocol, site) = if let Some((owner, _)) = &provider.service_interface {
        let id = owner.declaration();
        checked
            .actor_protocol_descriptors
            .get(defs.path(id))
            .zip(defs.site(id))
            .ok_or_else(|| format!("missing service declaration for `{actor}`"))?
    } else {
        (provider, site)
    };
    let owner = WireModule::for_module(checked, module.program, site.module())
        .ok_or_else(|| format!("cannot locate service module for `{actor}`"))?;
    let declaration = owner
        .items
        .iter()
        .enumerate()
        .find_map(|(index, (item, _))| match item {
            Item::Actor(decl) if owner.site(index, DeclarationKind::Actor) == site => Some(decl),
            _ => None,
        })
        .ok_or_else(|| format!("cannot locate service declaration for `{actor}`"))?;
    let facts = TypeFactService::new(checked.type_fact_context.clone(), BTreeMap::new());
    validate_payloads(provider, &facts)?;
    let mut needed = Payloads::new();
    let interface = public_interface(declaration, protocol, &facts, &mut needed)?;
    let mut output = wire_data_program(&module, &facts, needed)?;
    output.items.push((Item::Actor(interface), 0..0));
    let source = hew_parser::fmt::format_program(&output);
    // A source alias or a bound may still depend on names outside this module.
    // Reject the whole projection before writing any of it to stdout.
    let generated = frontend.run_source_frontend(&source, "interface.hew");
    if let Some(failure) = &generated.stopped {
        crate::compile::render_frontend_diagnostics(&generated.diagnostics);
        return Err(format!(
            "cannot emit a self-contained interface for `{actor}`: {}",
            failure.message
        ));
    }
    if let Some(destination) = package {
        write_contract_package(destination, &source, &generated)?;
        return Ok(String::new());
    }
    Ok(source)
}

fn write_contract_package(
    destination: &std::path::Path,
    source: &str,
    generated: &hew_compile::DocumentFrontendState,
) -> Result<(), String> {
    use hew_pkg::manifest::{self, ManifestTemplate};
    let name = destination
        .file_name()
        .and_then(std::ffi::OsStr::to_str)
        .ok_or("expected a new directory named for the contract package")?;
    manifest::check_importable(name)?;
    let module = manifest::package_root_source(name);
    let operations: BTreeMap<_, _> =
        service_signatures(&mut WireModule::select(generated, "interface.hew")?, None)?
            .into_iter()
            .map(|(name, signature)| (name, signature.identity))
            .collect();
    let metadata = serde_json::to_vec_pretty(&serde_json::json!({
        "package": name, "operations": operations,
    }))
    .map_err(|error| error.to_string())?;
    let readme = format!(
        "# {name}\n\nImport the public module with `import {name};`.\n\n```hew\n{source}\n```\n\nCheck a provider before deployment with `hew wire check provider.hew --against {module}`.\n"
    );
    let files = [
        (module.as_str(), source.as_bytes()),
        ("contract.json", metadata.as_slice()),
        ("README.md", readme.as_bytes()),
    ];
    let config = hew_pkg::config::load_config().map_err(|error| error.to_string())?;
    let mut library = ManifestTemplate::Lib.manifest(name, config.defaults.as_ref());
    library.package.readme = Some("README.md".into());
    // Publish only the projection, even if a provider or a build artefact
    // is later placed beside it.
    let mut include = vec!["hew.toml".to_owned()];
    include.extend(files.iter().map(|(file, _)| (*file).to_owned()));
    library.package.include = Some(include);
    // Reserve a new directory. Never replace or merge with an existing package.
    std::fs::create_dir(destination)
        .map_err(|error| format!("cannot create {}: {error}", destination.display()))?;
    manifest::save_manifest(&destination.join("hew.toml"), &library)
        .map_err(|error| error.to_string())?;
    for (file, bytes) in files {
        std::fs::write(destination.join(file), bytes)
            .map_err(|error| format!("cannot write {file}: {error}"))?;
    }
    Ok(())
}

// The generated module has one namespace. Pick declarations by checked
// identity before giving their references local spellings.
fn wire_declaration<'a>(
    module: &WireModule<'a>,
    id: hew_types::NominalId,
) -> Result<&'a TypeDecl, String> {
    let defs = &module.checked.defs;
    let site = defs
        .site(id.declaration())
        .ok_or("missing checked wire declaration site")?;
    let owner = WireModule::for_module(module.checked, module.program, site.module())
        .ok_or("missing checked wire module")?;
    owner
        .items
        .iter()
        .enumerate()
        .find_map(|(ordinal, (item, _))| match item {
            Item::TypeDecl(data)
                if data.wire.is_some()
                    && data.origin == hew_parser::ast::DeclarationOrigin::Authored
                    && owner.site(ordinal, DeclarationKind::Type) == site =>
            {
                Some(data)
            }
            _ => None,
        })
        .ok_or_else(|| {
            format!(
                "cannot emit the interface: `{}` needs a wire declaration",
                defs.path(id.declaration())
            )
        })
}

fn wire_data_program(
    module: &WireModule<'_>,
    facts: &TypeFactService,
    needed: Payloads,
) -> Result<Program, String> {
    let mut output = Program {
        items: Vec::new(),
        module_doc: None,
        module_graph: None,
        expansions: hew_parser::macro_syntax::ExpansionMap::default(),
    };
    let defs = facts.defs();
    for id in needed.into_values().collect::<BTreeSet<_>>() {
        let name = defs.name(id.declaration());
        let mut data = wire_declaration(module, id)?.clone();
        if !module.owns(id) && data.visibility != Visibility::Pub {
            return Err(format!(
                "cannot emit private wire declaration `{}`",
                defs.path(id.declaration())
            ));
        }
        data.visibility = Visibility::Pub;
        data.doc_comment = None;
        let project = |ty: &ResolvedTy| {
            projected_type(ty, defs, data.type_params.as_deref().unwrap_or_default())
        };
        let ty = declaration_type(id, facts)?;
        match data.kind {
            TypeDeclKind::Struct => {
                let (_, fields) = facts.record_fields(&ty)?;
                if fields.len() != data.body.len() {
                    return Err(format!("missing checked fields of `{name}`"));
                }
                for (member, (field, resolved)) in data.body.iter_mut().zip(fields) {
                    let TypeBodyItem::Field {
                        name,
                        ty,
                        doc_comment,
                        ..
                    } = member
                    else {
                        return Err(format!("expected field `{field}` in `{name}`"));
                    };
                    if name.name.as_str() != field {
                        return Err(format!("missing checked field `{field}`"));
                    }
                    *doc_comment = None;
                    *ty = project(&resolved)?;
                }
            }
            TypeDeclKind::Enum => {
                let variants = facts.data_variants(&ty)?;
                if variants.len() != data.body.len() {
                    return Err(format!("missing checked variants of `{name}`"));
                }
                for (member, resolved) in data.body.iter_mut().zip(variants) {
                    let TypeBodyItem::Variant(variant) = member else {
                        return Err(format!("expected variant in `{name}`"));
                    };
                    if variant.name.name.as_str() != resolved.name {
                        return Err(format!("missing checked variant `{}`", resolved.name));
                    }
                    variant.doc_comment = None;
                    let fields = resolved.fields;
                    variant.kind = if resolved.named {
                        VariantKind::Struct(
                            fields
                                .into_iter()
                                .map(|(name, ty)| {
                                    Ok((hew_parser::ast::Ident::new(&name), project(&ty)?))
                                })
                                .collect::<Result<_, String>>()?,
                        )
                    } else if fields.is_empty() {
                        VariantKind::Unit
                    } else {
                        VariantKind::Tuple(
                            fields
                                .iter()
                                .map(|(_, ty)| project(ty))
                                .collect::<Result<_, _>>()?,
                        )
                    };
                }
            }
        }
        output.items.push((Item::TypeDecl(data), 0..0));
    }
    Ok(output)
}

// Preserve generic binders and construct local references from the checked
// types, without copying a provider's module aliases into the public API.
fn projected_type(
    ty: &ResolvedTy,
    defs: &hew_types::DefTable,
    binders: &[hew_parser::ast::TypeParam],
) -> Result<Spanned<TypeExpr>, String> {
    let project = |ty: &ResolvedTy| projected_type(ty, defs, binders);
    let named = |name: &str, args: &[ResolvedTy]| -> Result<_, String> {
        Ok(TypeExpr::Named {
            path: hew_parser::ast::Path::from_spellings(&[name]),
            type_args: if args.is_empty() {
                None
            } else {
                Some(args.iter().map(project).collect::<Result<_, _>>()?)
            },
        })
    };
    let expr = match ty {
        ResolvedTy::Named {
            head: TypeHead::Nominal(nominal),
            args,
            ..
        } => {
            let name = defs.name(nominal.id.declaration());
            if binders.iter().any(|parameter| parameter.name.name == name) {
                return Err(format!(
                    "cannot emit `{}`: type parameter `{name}` would hide it",
                    defs.path(nominal.id.declaration())
                ));
            }
            named(name.as_str(), args)?
        }
        ResolvedTy::Named { head, args, .. } => named(head.spelling(), args)?,
        ResolvedTy::Unit => TypeExpr::Tuple(Vec::new()),
        ResolvedTy::Tuple(items) => {
            TypeExpr::Tuple(items.iter().map(project).collect::<Result<_, _>>()?)
        }
        ResolvedTy::Array(element, size) => TypeExpr::Array {
            element: Box::new(project(element)?),
            size: *size,
        },
        _ => named(&ty.user_facing().to_string(), &[])?,
    };
    Ok((expr, 0..0))
}

/// Check the concrete types the provider supplies. Generic actor binders
/// are instantiated and checked at each export or import.
fn validate_payloads(
    provider: &hew_types::ActorProtocolDescriptor,
    facts: &TypeFactService,
) -> Result<(), String> {
    for handler in provider.handlers.iter().filter(|handler| handler.wire) {
        let actor = facts.defs().owner(handler.declaration);
        for ty in handler.param_tys.iter().chain([&handler.return_ty]) {
            if let Some(reason) = facts.data_error(ty, true, &|parameter, _| {
                parameter.id.declaration_owner() == actor
            }) {
                return Err(format!(
                    "cannot emit `{}`: `{}` is {}",
                    handler.wire_identity,
                    reason.ty.user_facing(),
                    reason.describe()
                ));
            }
        }
    }
    Ok(())
}

fn public_interface(
    actor: &ActorDecl,
    protocol: &hew_types::ActorProtocolDescriptor,
    facts: &TypeFactService,
    needed: &mut Payloads,
) -> Result<ActorDecl, String> {
    let mut interface = ActorDecl {
        is_interface: true,
        wire_owner: protocol.wire_owner.clone(),
        visibility: Visibility::Pub,
        name: actor.name,
        type_params: actor.type_params.clone(),
        super_traits: None,
        init: None,
        fields: Vec::new(),
        receive_fns: Vec::new(),
        methods: Vec::new(),
        mailbox_capacity: None,
        overflow_policy: None,
        mailbox_span: None,
        is_isolated: false,
        is_confined: false,
        is_background: false,
        max_heap_bytes: None,
        doc_comment: None,
    };
    for handler in protocol.handlers.iter().filter(|handler| handler.wire) {
        let method = actor
            .receive_fns
            .get(handler.msg_id as usize)
            .filter(|method| method.name.name.as_str() == handler.name)
            .ok_or_else(|| format!("missing declaration for `{}`", handler.wire_identity))?;
        if method.is_generator || method.type_params.is_some() || method.where_clause.is_some() {
            return Err(format!(
                "cannot represent `{}` as an interface signature",
                handler.wire_identity
            ));
        }
        for ty in handler.param_tys.iter().chain([&handler.return_ty]) {
            collect_data(ty, facts, needed)?;
        }
        let project = |ty: &ResolvedTy| projected_type(ty, facts.defs(), &actor.type_params);
        let mut signature = method.clone();
        signature.doc_comment = None;
        signature.attributes.clear();
        signature.body.stmts.clear();
        signature.body.trailing_expr = None;
        for (parameter, ty) in signature.params.iter_mut().zip(&handler.param_tys) {
            parameter.default = None;
            parameter.default_provider = None;
            parameter.ty = project(ty)?;
        }
        if let Some(reply) = &mut signature.return_type {
            if let (TypeExpr::Fallible { success, error }, ResolvedTy::Named { args, .. }) =
                (&mut reply.0, &handler.return_ty)
            {
                let [value, failure] = args.as_slice() else {
                    return Err("missing checked service failure type".into());
                };
                **success = project(value)?;
                **error = project(failure)?;
            } else {
                *reply = project(&handler.return_ty)?;
            }
        }
        interface.receive_fns.push(signature);
    }
    if interface.receive_fns.is_empty() {
        return Err(format!(
            "actor `{}` has no `#[wire]` receive handlers",
            actor.name
        ));
    }
    Ok(interface)
}

/// Follow checked identities once per declaration, including recursive enums.
fn collect_data(
    ty: &ResolvedTy,
    facts: &TypeFactService,
    needed: &mut Payloads,
) -> Result<(), String> {
    let children = match ty {
        ResolvedTy::Named { head, args, .. } => {
            if let TypeHead::Nominal(nominal) = head {
                let defs = facts.defs();
                let name = defs.name(nominal.id.declaration());
                if let Some(previous) = needed.insert(name, nominal.id) {
                    if previous != nominal.id {
                        return Err(format!(
                            "ambiguous wire name `{name}`: `{}` and `{}`",
                            defs.path(previous.declaration()),
                            defs.path(nominal.id.declaration())
                        ));
                    }
                } else {
                    let declaration =
                        facts
                            .context()
                            .declarations()
                            .get(&nominal.id)
                            .ok_or_else(|| {
                                format!("no checked wire declaration for `{}`", ty.user_facing())
                            })?;
                    for member in &declaration.members {
                        collect_data(member, facts, needed)?;
                    }
                }
            }
            args
        }
        ResolvedTy::Tuple(items) => items,
        ResolvedTy::Array(element, _) => return collect_data(element, facts, needed),
        _ => return Ok(()),
    };
    for child in children {
        collect_data(child, facts, needed)?;
    }
    Ok(())
}

fn extract_wire_schemas(
    module: &WireModule<'_>,
    counterpart: &Payloads,
) -> Result<Vec<VersionedWireSchema>, String> {
    let checked = module.checked;
    let facts = TypeFactService::new(
        checked.type_fact_context.clone(),
        checked.type_facts.clone(),
    );
    let mut schemas = Vec::new();
    for (ordinal, (item, _)) in module.items.iter().enumerate() {
        let Item::TypeDecl(declaration) = item else {
            continue;
        };
        if declaration.wire.is_none() {
            continue;
        }
        let kind = match declaration.origin {
            hew_parser::ast::DeclarationOrigin::MachineState => DeclarationKind::Machine,
            hew_parser::ast::DeclarationOrigin::MachineEventType { .. } => {
                DeclarationKind::MachineEventType
            }
            _ => DeclarationKind::Type,
        };
        let identity = checked
            .defs
            .nominal(module.site(ordinal, kind))
            .ok_or_else(|| format!("wire `{}` has no checked declaration", declaration.name))?;
        let name = declaration.name.name;
        if counterpart.contains_key(&name)
            && module
                .payloads
                .get(&name)
                .is_some_and(|selected| *selected != identity)
        {
            continue;
        }
        schemas.push(schema_from_declaration(
            declaration,
            identity,
            &facts,
            module,
        )?);
    }
    // Compare the service's own payload, even when one side imports it and
    // the other side carries a standalone projection. Do not export imports.
    for (name, &id) in &module.payloads {
        if !module.owns(id) && counterpart.contains_key(name) {
            schemas.push(schema_from_declaration(
                wire_declaration(module, id)?,
                id,
                &facts,
                module,
            )?);
        }
    }
    Ok(schemas)
}

fn declaration_type(
    identity: hew_types::NominalId,
    facts: &TypeFactService,
) -> Result<ResolvedTy, String> {
    let declaration = facts
        .context()
        .declarations()
        .get(&identity)
        .ok_or("wire declaration has no type facts")?;
    let parameters = &declaration.type_params;
    let ty = ResolvedTy::Named {
        head: TypeHead::Nominal(hew_types::NominalHead::new(
            identity,
            facts.defs().name(identity.declaration()).as_str(),
        )),
        args: parameters
            .iter()
            .map(|name| ResolvedTy::TypeParam { name: *name })
            .collect(),
        is_opaque: declaration.is_opaque,
    };
    Ok(ty)
}

fn schema_from_declaration(
    td: &TypeDecl,
    identity: hew_types::NominalId,
    facts: &TypeFactService,
    local: &WireModule<'_>,
) -> Result<VersionedWireSchema, String> {
    let wire = td
        .wire
        .as_ref()
        .ok_or("wire declaration metadata is absent")?;
    let context = facts.context();
    let declaration = context
        .declarations()
        .get(&identity)
        .ok_or("wire declaration has no type facts")?;
    let layout = context
        .serial_layout(identity)
        .ok_or("wire declaration has no checked serialization layout")?;
    let parameters = &declaration.type_params;
    let ty = declaration_type(identity, facts)?;
    let kind = match td.kind {
        TypeDeclKind::Struct => WireSchemaKind::Struct,
        TypeDeclKind::Enum => WireSchemaKind::Enum,
    };
    let mut fields = Vec::new();
    let mut variants = Vec::new();
    match kind {
        WireSchemaKind::Struct => {
            let (_, checked_fields) = facts.record_fields(&ty)?;
            if checked_fields.len() != layout.members.len() {
                return Err("wire field types disagree with their checked layout".into());
            }
            for ((name, ty), member) in checked_fields.iter().zip(&layout.members) {
                if member.flags & hew_codec::Member::SKIP != 0 {
                    continue;
                }
                let field_number = u32::try_from(member.tag)
                    .map_err(|_| "wire field tag exceeds its declaration range")?;
                fields.push(WireSchemaField {
                    name: name.clone(),
                    key: member.key.clone(),
                    ty: SchemaType::new(ty, parameters, local),
                    field_number,
                    is_optional: member.flags & hew_codec::Member::ACCEPT_ABSENT != 0,
                    is_deprecated: wire
                        .field_meta
                        .iter()
                        .any(|meta| meta.field_number == field_number && meta.is_deprecated),
                });
            }
        }
        WireSchemaKind::Enum => {
            variants = schema_variants(&ty, layout, parameters, facts, local)?;
        }
    }
    Ok(VersionedWireSchema {
        schema: WireSchema {
            name: td.name.to_string(),
            kind,
            open: layout.open,
            parameters: parameters.len(),
            fields,
            variants,
        },
        version: wire.version,
        min_version: wire.min_version,
        field_since: wire
            .field_meta
            .iter()
            .filter_map(|meta| meta.since.map(|since| (meta.field_number, since)))
            .collect(),
    })
}

fn schema_variants(
    ty: &ResolvedTy,
    layout: &hew_types::data_shape::SerialLayout,
    parameters: &[ParamHead],
    facts: &TypeFactService,
    local: &WireModule<'_>,
) -> Result<Vec<WireVariant>, String> {
    let mut variants = Vec::new();
    let checked_variants = facts.data_variants(ty)?;
    if checked_variants.len() != layout.members.len() {
        return Err("wire variant types disagree with their checked layout".into());
    }
    for (variant, member) in checked_variants.iter().zip(&layout.members) {
        let payload = if variant.named {
            if variant.fields.len() != member.fields.len() {
                return Err("wire variant fields disagree with their checked layout".into());
            }
            WirePayload::Struct(
                variant
                    .fields
                    .iter()
                    .zip(&member.fields)
                    .map(|((_, ty), field)| {
                        (field.key.clone(), SchemaType::new(ty, parameters, local))
                    })
                    .collect(),
            )
        } else if member.flags & hew_codec::Member::PAYLOAD != 0 {
            WirePayload::Tuple(
                variant
                    .fields
                    .iter()
                    .map(|(_, ty)| SchemaType::new(ty, parameters, local))
                    .collect(),
            )
        } else {
            WirePayload::Unit
        };
        variants.push(WireVariant {
            name: member.key.clone(),
            tag: u32::try_from(member.tag)
                .map_err(|_| "wire variant tag exceeds its declaration range")?,
            payload,
        });
    }
    Ok(variants)
}

fn compare_wire_schemas(
    current: &[VersionedWireSchema],
    baseline: &[VersionedWireSchema],
) -> CompatibilityReport {
    let mut report = CompatibilityReport::default();

    let current_by_name = build_wire_map(current);
    let baseline_by_name = build_wire_map(baseline);

    for (name, current_vws) in &current_by_name {
        // Report version progression
        if let Some(v) = current_vws.version {
            if let Some(baseline_vws) = baseline_by_name.get(name) {
                if let Some(bv) = baseline_vws.version {
                    if v > bv {
                        report
                            .warnings
                            .push(format!("wire `{name}` version advanced from {bv} to {v}"));
                    }
                }
            }
        }

        // Check min_version vs baseline version
        if let (Some(min_v), Some(baseline_vws)) =
            (current_vws.min_version, baseline_by_name.get(name))
        {
            if let Some(bv) = baseline_vws.version {
                if min_v > bv {
                    report.errors.push(format!(
                        "wire `{name}`: min_version {min_v} is higher than baseline version \
                         {bv} — old clients cannot decode"
                    ));
                }
            }
        }

        if let Some(baseline_vws) = baseline_by_name.get(name) {
            if baseline_vws.schema.kind != current_vws.schema.kind {
                report.errors.push(format!(
                    "wire `{name}` changed declaration kind from {:?} to {:?}",
                    baseline_vws.schema.kind, current_vws.schema.kind
                ));
                continue;
            }
            if baseline_vws.schema.parameters != current_vws.schema.parameters {
                report.errors.push(format!(
                    "wire `{name}` changed generic parameter count: {} -> {}",
                    baseline_vws.schema.parameters, current_vws.schema.parameters
                ));
            }
            match current_vws.schema.kind {
                WireSchemaKind::Struct => {
                    compare_wire_struct(name, current_vws, baseline_vws, &mut report);
                }
                WireSchemaKind::Enum => {
                    compare_wire_enum(name, current_vws, baseline_vws, &mut report);
                }
            }
        } else if current_vws.schema.kind == WireSchemaKind::Struct {
            warn_new_required_and_deprecated_fields(name, &current_vws.schema, &mut report);
        }
    }

    for (name, baseline_vws) in &baseline_by_name {
        if current_by_name.contains_key(name) {
            continue;
        }
        match baseline_vws.schema.kind {
            WireSchemaKind::Struct => {
                for field in baseline_vws.schema.fields.iter().filter(|f| !f.is_optional) {
                    report.errors.push(format!(
                        "removed required field `{name}.{} @{}` (wire type removed)",
                        field.name, field.field_number
                    ));
                }
            }
            WireSchemaKind::Enum => {
                report
                    .errors
                    .push(format!("removed wire enum `{name}` (wire type removed)"));
            }
        }
    }

    report
}

fn build_wire_map(decls: &[VersionedWireSchema]) -> BTreeMap<&str, &VersionedWireSchema> {
    decls
        .iter()
        .map(|decl| (decl.schema.name.as_str(), decl))
        .collect()
}

fn compare_wire_struct(
    wire_name: &str,
    current: &VersionedWireSchema,
    baseline: &VersionedWireSchema,
    report: &mut CompatibilityReport,
) {
    let current_fields = build_field_map(&current.schema);
    let baseline_fields = build_field_map(&baseline.schema);

    for (number, current_field) in &current_fields {
        if let Some(baseline_field) = baseline_fields.get(number) {
            if current_field.key != baseline_field.key {
                report.errors.push(format!(
                    "reused field number @{number} in `{wire_name}`: `{}` became `{}`",
                    baseline_field.key, current_field.key
                ));
            }
            if current_field.ty != baseline_field.ty {
                report.errors.push(format!(
                    "changed field type for `{wire_name}.{} @{number}`: `{}` -> `{}`",
                    current_field.name, baseline_field.ty, current_field.ty
                ));
            }
            if baseline_field.is_optional != current_field.is_optional {
                let baseline_presence = if baseline_field.is_optional {
                    "optional"
                } else {
                    "required"
                };
                let current_presence = if current_field.is_optional {
                    "optional"
                } else {
                    "required"
                };
                report.errors.push(format!(
                    "changed field presence for `{wire_name}.{} @{number}`: \
                     `{baseline_presence}` -> `{current_presence}`",
                    current_field.name
                ));
            }
        } else {
            // New field — suppress "no default" warning if it has `since` and
            // that version is newer than the baseline schema version
            let is_expected_new = current
                .field_since
                .get(number)
                .is_some_and(|since| baseline.version.is_some_and(|bv| *since > bv));
            if !current_field.is_optional && !is_expected_new {
                report.warnings.push(format!(
                    "new required field `{wire_name}.{} @{number}` has no default",
                    current_field.name
                ));
            }
        }

        if current_field.is_deprecated {
            report.warnings.push(format!(
                "deprecated field usage: `{wire_name}.{} @{number}`",
                current_field.name
            ));
        }
    }

    for (number, baseline_field) in &baseline_fields {
        if !baseline_field.is_optional && !current_fields.contains_key(number) {
            report.errors.push(format!(
                "removed required field `{wire_name}.{} @{number}`",
                baseline_field.name
            ));
        }
    }
}

/// Variants match by their stable `@N` tag, so reordering is compatible;
/// a removed, added or renamed tag is not (text formats key by name).
fn compare_wire_enum(
    wire_name: &str,
    current: &VersionedWireSchema,
    baseline: &VersionedWireSchema,
    report: &mut CompatibilityReport,
) {
    for baseline_variant in &baseline.schema.variants {
        let tag = baseline_variant.tag;
        let Some(current_variant) = current
            .schema
            .variants
            .iter()
            .find(|variant| variant.tag == baseline_variant.tag)
        else {
            report.errors.push(format!(
                "removed variant `{wire_name}.{}` @{tag}",
                baseline_variant.name
            ));
            continue;
        };
        if current_variant.name != baseline_variant.name {
            report.errors.push(format!(
                "renamed variant @{tag} of `{wire_name}`: `{}` -> `{}`",
                baseline_variant.name, current_variant.name
            ));
            continue;
        }
        compare_wire_enum_variant_payload(wire_name, current_variant, baseline_variant, report);
    }
    if baseline.schema.open {
        if !current.schema.open {
            report
                .errors
                .push(format!("wire enum `{wire_name}` is no longer open"));
        }
        return;
    }
    for variant in &current.schema.variants {
        if !baseline
            .schema
            .variants
            .iter()
            .any(|baseline_variant| baseline_variant.tag == variant.tag)
        {
            report.errors.push(format!(
                "added variant `{wire_name}.{}` @{}",
                variant.name, variant.tag
            ));
        }
    }
}

fn compare_wire_enum_variant_payload(
    wire_name: &str,
    current_variant: &WireVariant,
    baseline_variant: &WireVariant,
    report: &mut CompatibilityReport,
) {
    match (&current_variant.payload, &baseline_variant.payload) {
        (WirePayload::Unit, WirePayload::Unit) => {}
        (WirePayload::Tuple(current), WirePayload::Tuple(baseline)) => {
            compare_wire_enum_payload_types(
                wire_name,
                &current_variant.name,
                current.iter().cloned(),
                baseline.iter().cloned(),
                report,
            );
        }
        (WirePayload::Struct(current), WirePayload::Struct(baseline)) => {
            if current.len() != baseline.len() {
                report.errors.push(format!(
                    "changed payload arity for `{wire_name}.{}`: {} -> {}",
                    current_variant.name,
                    baseline.len(),
                    current.len()
                ));
                return;
            }
            for (index, ((current_name, current_ty), (baseline_name, baseline_ty))) in
                current.iter().zip(baseline).enumerate()
            {
                let position = index + 1;
                if current_name != baseline_name {
                    report.errors.push(format!("changed payload field name for `{wire_name}.{}` item {position}: `{baseline_name}` -> `{current_name}`", current_variant.name));
                }
                if current_ty != baseline_ty {
                    report.errors.push(format!("changed payload type for `{wire_name}.{}` item {position}: `{baseline_ty}` -> `{current_ty}`", current_variant.name));
                }
            }
        }
        _ => report.errors.push(format!(
            "changed payload shape for `{wire_name}.{}`",
            current_variant.name
        )),
    }
}

fn build_field_map(schema: &WireSchema) -> BTreeMap<u32, &WireSchemaField> {
    schema
        .fields
        .iter()
        .map(|field| (field.field_number, field))
        .collect()
}

fn compare_wire_enum_payload_types(
    wire_name: &str,
    variant_name: &str,
    current_payload: impl Iterator<Item = SchemaType>,
    baseline_payload: impl Iterator<Item = SchemaType>,
    report: &mut CompatibilityReport,
) {
    let current_payload: Vec<SchemaType> = current_payload.collect();
    let baseline_payload: Vec<SchemaType> = baseline_payload.collect();

    if current_payload.len() != baseline_payload.len() {
        report.errors.push(format!(
            "changed payload arity for `{wire_name}.{variant_name}`: {} -> {}",
            baseline_payload.len(),
            current_payload.len()
        ));
        return;
    }

    for (index, (current_ty, baseline_ty)) in
        current_payload.iter().zip(&baseline_payload).enumerate()
    {
        if current_ty != baseline_ty {
            let payload_position = index + 1;
            report.errors.push(format!(
                "changed payload type for `{wire_name}.{variant_name}` item {payload_position}: `{baseline_ty}` -> `{current_ty}`"
            ));
        }
    }
}

fn warn_new_required_and_deprecated_fields(
    wire_name: &str,
    schema: &WireSchema,
    report: &mut CompatibilityReport,
) {
    for field in &schema.fields {
        if !field.is_optional {
            report.warnings.push(format!(
                "new required field `{wire_name}.{} @{}` has no default",
                field.name, field.field_number
            ));
        }
        if field.is_deprecated {
            report.warnings.push(format!(
                "deprecated field usage: `{wire_name}.{} @{}`",
                field.name, field.field_number
            ));
        }
    }
}

fn schema_type_identity(
    ty: &ResolvedTy,
    parameters: &[ParamHead],
    local: &WireModule<'_>,
) -> String {
    match ty {
        ResolvedTy::TypeParam { name } => parameters
            .iter()
            .position(|parameter| parameter == name)
            .map_or_else(
                || ty.user_facing().to_string(),
                |position| format!("$parameter{position}"),
            ),
        ResolvedTy::Named { head, args, .. } => {
            let name = match head {
                // Only service payloads and local types belong to the flat
                // contract namespace. Other imports stay qualified.
                TypeHead::Nominal(identity) => {
                    let id = identity.id.declaration();
                    let defs = &local.checked.defs;
                    if local.owns(identity.id)
                        || local.payloads.get(&defs.name(id)) == Some(&identity.id)
                    {
                        defs.name(id).to_string()
                    } else {
                        defs.path(id).to_string()
                    }
                }
                _ => ResolvedTy::Named {
                    head: *head,
                    args: Vec::new(),
                    is_opaque: false,
                }
                .user_facing()
                .to_string(),
            };
            if args.is_empty() {
                name
            } else {
                format!(
                    "{name}<{}>",
                    args.iter()
                        .map(|arg| schema_type_identity(arg, parameters, local))
                        .collect::<Vec<_>>()
                        .join(", ")
                )
            }
        }
        ResolvedTy::Tuple(items) => format!(
            "({})",
            items
                .iter()
                .map(|item| schema_type_identity(item, parameters, local))
                .collect::<Vec<_>>()
                .join(", ")
        ),
        ResolvedTy::Array(element, size) => format!(
            "[{}; {size}]",
            schema_type_identity(element, parameters, local)
        ),
        _ => ty.user_facing().to_string(),
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn check_wire_sources(current: &str, baseline: &str) -> Result<CompatibilityReport, String> {
        fn load_source(
            frontend: &mut hew_compile::SourceAnalysisBatch,
            source: &str,
            label: &str,
        ) -> Result<Vec<VersionedWireSchema>, String> {
            let state = frontend.run_source_frontend(source, label);
            if let Some(failure) = state.stopped {
                let diag_text = state
                    .diagnostics
                    .iter()
                    .map(|diag| match &diag.kind {
                        hew_compile::FrontendDiagnosticKind::Message(inner) => {
                            inner.message.clone()
                        }
                        hew_compile::FrontendDiagnosticKind::Parse(err) => err.message.clone(),
                        hew_compile::FrontendDiagnosticKind::Type(err) => err.message.clone(),
                        hew_compile::FrontendDiagnosticKind::Hir(err) => format!("{err:?}"),
                    })
                    .collect::<Vec<_>>()
                    .join("\n");
                return Err(format!(
                    "cannot check {label}: {}\n{diag_text}",
                    failure.message
                ));
            }
            extract_wire_schemas(&WireModule::select(&state, label)?, &Payloads::new())
        }

        let mut frontend =
            hew_compile::SourceAnalysisBatch::new(hew_compile::FrontendOptions::default());
        let current_wires = load_source(&mut frontend, current, "current.hew")?;
        let baseline_wires = load_source(&mut frontend, baseline, "baseline.hew")?;
        Ok(compare_wire_schemas(&current_wires, &baseline_wires))
    }

    fn assert_incompatible_cases(cases: &[(&str, &str, &str, &[&str])]) {
        for &(name, current, baseline, needles) in cases {
            let report = check_wire_sources(current, baseline)
                .unwrap_or_else(|e| panic!("{name} failed frontend: {e}"));
            assert!(
                report.has_errors(),
                "{name}: expected compatibility error, got warnings={:?}",
                report.warnings
            );
            for needle in needles {
                assert!(
                    report.errors.iter().any(|err| err.contains(needle)),
                    "{name}: expected `{needle}` in {:?}",
                    report.errors
                );
            }
        }
    }

    #[test]
    fn wire_schema_compatible_cases() {
        let compatible_clean: &[(&str, &str, &str)] = &[
            (
                "add_to_open_enum",
                "#[open] #[wire] enum Event { A @0; B(string) @2; }",
                "#[open] #[wire] enum Event { A @0; }",
            ),
            (
                "effective_text_keys",
                r#"#[wire] type Message { #[serial(key = "id")] number: i64 @1; }"#,
                r#"#[wire] type Message { #[serial(key = "id")] value: i64 @1; }"#,
            ),
            (
                "ignores_unencoded_fields",
                "#[wire] type Message { id: i64 @1; #[serial(skip)] scratch: Option<i64> @2; }",
                "#[wire] type Message { id: i64 @1; #[serial(skip)] scratch: Option<string> @2; }",
            ),
            (
                "compares_resolved_aliases",
                "type Counter = i64; #[wire] type Message { value: Counter @1; }",
                "#[wire] type Message { value: i64 @1; }",
            ),
            (
                "since_suppresses_new_required_field_warning",
                "#[wire(version = 2)]\ntype Msg {\n    id: string @1;\n    extra: i32 @2 since 2;\n}\n",
                "#[wire(version = 1)]\ntype Msg {\n    id: string @1;\n}\n",
            ),
            (
                "allows_removed_optional_field",
                "#[wire]\ntype Msg {\n    id: string @1;\n}\n",
                "#[wire]\ntype Msg {\n    id: string @1;\n    tag: Option<string> @2 optional;\n}\n",
            ),
            (
                "reordered_wire_enum_variants_with_stable_tags",
                "#[wire]\nenum Command {\n    Start @0;\n    Stop @2;\n    Pause @1;\n}\n",
                "#[wire]\nenum Command {\n    Start @0;\n    Pause @1;\n    Stop @2;\n}\n",
            ),
            (
                "auto_enum_explicit_tags",
                "#[wire] enum State { Ready @1; Waiting @0; }",
                "#[wire] enum State { Waiting @0; Ready @1; }",
            ),
            (
                "generic_parameter_alpha_rename",
                "#[wire] type Pair<A, B> { first: A; second: B; } #[wire] enum Choice<A, B> { First(A); Second(B); }",
                "#[wire] type Pair<T, U> { first: T; second: U; } #[wire] enum Choice<T, U> { First(T); Second(U); }",
            ),
        ];

        for &(name, current, baseline) in compatible_clean {
            let report = check_wire_sources(current, baseline)
                .unwrap_or_else(|e| panic!("{name} failed frontend: {e}"));
            assert!(!report.has_errors(), "{name}: {:?}", report.errors);
            match name {
                "since_suppresses_new_required_field_warning" => assert!(
                    !report.warnings.iter().any(|w| w.contains("Msg.extra @2")),
                    "{name} expected no new-required-field warning: {:?}",
                    report.warnings
                ),
                "allows_removed_optional_field" => assert!(
                    report.warnings.is_empty(),
                    "{name} expected no warnings: {:?}",
                    report.warnings
                ),
                _ => {}
            }
        }
    }

    #[test]
    fn wire_schema_warning_cases() {
        let warning_cases: &[(&str, &str, &str, &str)] = &[
            (
                "new_required_field_without_since",
                "#[wire]\ntype Msg {\n    id: string @1;\n    extra: i32 @2;\n}\n",
                "#[wire]\ntype Msg {\n    id: string @1;\n}\n",
                "Msg.extra @2",
            ),
            (
                "deprecated_field",
                "#[wire]\ntype Msg {\n    id: string @1;\n    legacy: i32 @2 deprecated;\n}\n",
                "#[wire]\ntype Msg {\n    id: string @1;\n    legacy: i32 @2;\n}\n",
                "Msg.legacy @2",
            ),
            (
                "version_advance",
                "#[wire(version = 3)]\ntype Config {\n    host: string @1;\n}\n",
                "#[wire(version = 1)]\ntype Config {\n    host: string @1;\n}\n",
                "Config",
            ),
            (
                "new_wire_struct_required_fields",
                "#[wire]\ntype NewMessage {\n    id: string @1;\n    payload: string @2;\n}\n",
                "",
                "NewMessage.id @1",
            ),
            (
                "new_wire_struct_deprecated_field",
                "#[wire]\ntype NewMessage {\n    id: string @1;\n    legacy: i32 @2 deprecated;\n}\n",
                "",
                "NewMessage.legacy @2",
            ),
        ];

        for &(name, current, baseline, needle) in warning_cases {
            let report = check_wire_sources(current, baseline)
                .unwrap_or_else(|e| panic!("{name} failed frontend: {e}"));
            assert!(!report.has_errors(), "{name}: {:?}", report.errors);
            assert!(
                report.warnings.iter().any(|w| w.contains(needle)),
                "{name}: expected warning containing `{needle}`, got {:?}",
                report.warnings
            );
        }
    }

    #[test]
    fn wire_schema_incompatible_struct_and_version_cases() {
        let cases: &[(&str, &str, &str, &[&str])] = &[
            (
                "changed_serial_key",
                r#"#[wire] type Message { #[serial(key = "number")] value: i64 @1; }"#,
                r#"#[wire] type Message { #[serial(key = "id")] value: i64 @1; }"#,
                &["Message"],
            ),
            (
                "field_tag_reassigned",
                "#[wire]\ntype Msg {\n    label: string @1;\n}\n",
                "#[wire]\ntype Msg {\n    id: string @1;\n}\n",
                &["Msg"],
            ),
            (
                "field_type_change",
                "#[wire]\ntype Msg {\n    count: i32 @1;\n}\n",
                "#[wire]\ntype Msg {\n    count: string @1;\n}\n",
                &["Msg.count @1"],
            ),
            (
                "scalar_to_collection",
                "#[wire]\ntype Msg {\n    tags: Vec<string> @1;\n}\n",
                "#[wire]\ntype Msg {\n    tags: string @1;\n}\n",
                &["Msg.tags @1"],
            ),
            (
                "optional_to_required",
                "#[wire]\ntype Msg {\n    name: Option<string> @1;\n}\n",
                "#[wire]\ntype Msg {\n    name: Option<string> @1 optional;\n}\n",
                &["Msg.name @1"],
            ),
            (
                "required_to_optional",
                "#[wire]\ntype Msg {\n    name: Option<string> @1 optional;\n}\n",
                "#[wire]\ntype Msg {\n    name: Option<string> @1;\n}\n",
                &["Msg.name @1"],
            ),
            (
                "removed_required_field",
                "#[wire]\ntype Msg {\n    id: string @1;\n}\n",
                "#[wire]\ntype Msg {\n    id: string @1;\n    count: i32 @2;\n}\n",
                &["Msg.count @2"],
            ),
            (
                "min_version_higher_than_baseline",
                "#[wire(version = 3, min_version = 3)]\ntype Config {\n    host: string @1;\n}\n",
                "#[wire(version = 1)]\ntype Config {\n    host: string @1;\n}\n",
                &["Config"],
            ),
            (
                "struct_to_enum_kind_change",
                "#[wire]\nenum Msg {\n    Ok @0;\n    Err @1;\n}\n",
                "#[wire]\ntype Msg {\n    id: string @1;\n}\n",
                &["Msg"],
            ),
            (
                "removed_wire_struct_with_required_fields",
                "",
                "#[wire]\ntype Request {\n    id: string @1;\n    payload: string @2;\n}\n",
                &["Request.id @1"],
            ),
        ];
        assert_incompatible_cases(cases);
    }

    #[test]
    fn wire_schema_incompatible_enum_and_generic_cases() {
        let cases: &[(&str, &str, &str, &[&str])] = &[
            (
                "open_current_cannot_extend_closed_baseline",
                "#[open] #[wire] enum Event { A @0; B @1; }",
                "#[wire] enum Event { A @0; }",
                &["added variant", "Event.B"],
            ),
            (
                "open_baseline_still_checks_payload",
                "#[open] #[wire] enum Event { A(i64) @0; }",
                "#[open] #[wire] enum Event { A(string) @0; }",
                &["Event.A"],
            ),
            (
                "checked_variant_text_keys",
                r#"#[wire] #[serial(case = "snake_case")] enum Event { StartTask @1; }"#,
                "#[wire] enum Event { StartTask @1; }",
                &["Event", "start_task"],
            ),
            (
                "removed_wire_enum",
                "",
                "#[wire]\nenum Status {\n    Active @0;\n    Inactive @1;\n}\n",
                &["Status"],
            ),
            (
                "enum_variant_addition",
                "#[wire]\nenum Status {\n    Active @0;\n    Inactive @1;\n    Pending @2;\n}\n",
                "#[wire]\nenum Status {\n    Active @0;\n    Inactive @1;\n}\n",
                &["Status.Pending"],
            ),
            (
                "enum_variant_removal",
                "#[wire]\nenum Status {\n    Active @0;\n}\n",
                "#[wire]\nenum Status {\n    Active @0;\n    Inactive @1;\n}\n",
                &["Status.Inactive"],
            ),
            (
                "enum_variant_payload_shape_change",
                "#[wire]\nenum Cmd {\n    Start(string) @0;\n}\n",
                "#[wire]\nenum Cmd {\n    Start @0;\n}\n",
                &["Cmd.Start"],
            ),
            (
                "enum_tuple_payload_type_change",
                "#[wire]\nenum Cmd {\n    Data(i32) @0;\n}\n",
                "#[wire]\nenum Cmd {\n    Data(string) @0;\n}\n",
                &["Cmd.Data"],
            ),
            (
                "enum_struct_variant_field_type_change",
                "#[wire]\nenum Cmd {\n    Data { value: i32;  } @0;\n}\n",
                "#[wire]\nenum Cmd {\n    Data { value: string;  } @0;\n}\n",
                &["Cmd.Data"],
            ),
            (
                "enum_variant_tag_reassigned",
                "#[wire]\nenum Command {\n    Start @0;\n    Pause @1;\n    Stop @2;\n}\n",
                "#[wire]\nenum Command {\n    Start @0;\n    Stop @1;\n    Pause @2;\n}\n",
                &["Command"],
            ),
            (
                "enum_payload_arity_change",
                "#[wire]\nenum Command {\n    Start @0;\n    Data(string) @1;\n}\n",
                "#[wire]\nenum Command {\n    Start @0;\n    Data(string, u32) @1;\n}\n",
                &["Command.Data"],
            ),
            (
                "enum_struct_variant_field_rename",
                "#[wire]\nenum Command {\n    Data { new_value: string;  } @0;\n}\n",
                "#[wire]\nenum Command {\n    Data { value: string;  } @0;\n}\n",
                &["Command.Data"],
            ),
            (
                "reordered_generic_parameters",
                "#[wire] type Pair<U, T> { first: T; second: U; } #[wire] enum Choice<U, T> { First(T); Second(U); }",
                "#[wire] type Pair<T, U> { first: T; second: U; } #[wire] enum Choice<T, U> { First(T); Second(U); }",
                &["Pair.first", "Choice.First"],
            ),
            (
                "changed_generic_arity",
                "#[wire] type Box<T, U> { value: T; }",
                "#[wire] type Box<T> { value: T; }",
                &["Box"],
            ),
            (
                "auto_enum_tags_reordering",
                "#[wire] enum State { Ready; Waiting; }",
                "#[wire] enum State { Waiting; Ready; }",
                &["State"],
            ),
        ];
        assert_incompatible_cases(cases);
    }

    #[test]
    fn wire_schema_frontend_rejections_and_machines() {
        let dup_current = check_wire_sources(
            "#[wire]\ntype Msg { id: string @1; also_id: i32 @1; }\n",
            "#[wire]\ntype Msg {\n    id: string @1;\n}\n",
        );
        assert!(
            dup_current.as_ref().is_err_and(|err| err.contains("@1")),
            "{dup_current:?}"
        );

        let dup_baseline = check_wire_sources(
            "#[wire]\ntype Msg {\n    id: string @1;\n}\n",
            "#[wire]\ntype Msg { id: string @1; also_id: i32 @1; }\n",
        );
        assert!(
            dup_baseline.as_ref().is_err_and(|err| err.contains("@1")),
            "{dup_baseline:?}"
        );

        let dup_decl = check_wire_sources(
            "#[wire]\ntype Msg {\n    id: string @1;\n}\n\n#[wire]\ntype Msg {\n    id: string @1;\n}\n",
            "#[wire]\ntype Msg {\n    id: string @1;\n}\n",
        );
        match dup_decl {
            Err(err) => assert!(err.contains("Msg"), "{err}"),
            Ok(report) => assert!(
                report.errors.iter().any(|e| e.contains("Msg")),
                "{report:?}"
            ),
        }

        let machine_schema = |parameter: &str, states: &str| {
            format!(
                r"#[wire] machine Switch<{parameter}> {{
        events {{ Set {{ value: {parameter}; }} }}
        {states}
        on Set: Off => On {{ value: event.value }}
        default {{ state }}
    }}"
            )
        };
        let baseline = machine_schema("T", "state Off; state On { value: T; }");
        let renamed = machine_schema("U", "state Off; state On { value: U; }");
        let clean = check_wire_sources(&renamed, &baseline).unwrap();
        assert!(!clean.has_errors(), "{clean:?}");

        let reordered = machine_schema("T", "state On { value: T; } state Off;");
        let reordered_report = check_wire_sources(&reordered, &baseline).unwrap();
        assert!(
            reordered_report.errors.iter().any(|e| e.contains("Switch")),
            "{reordered_report:?}"
        );

        let versioned_baseline = baseline.replace("#[wire]", "#[wire(version = 1)]");
        let raised_minimum = renamed.replace("#[wire]", "#[wire(version = 2, min_version = 2)]");
        let min_ver_report = check_wire_sources(&raised_minimum, &versioned_baseline).unwrap();
        assert!(
            min_ver_report.errors.iter().any(|e| e.contains("Switch")),
            "{min_ver_report:?}"
        );
    }
}
