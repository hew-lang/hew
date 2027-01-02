//! Typed authority and checked-output generator for Hew's WASM capability policy.
//!
//! `wasm-capability-manifest.toml` is the only editable source of reject
//! feature identity, module exclusions, and curated playground WASI overrides.
//! This crate validates that authority and renders the Rust, JSON, and
//! documentation-table consumers.

use serde::Deserialize;
use std::collections::{BTreeMap, BTreeSet};
use std::fmt::Write as _;
use std::path::{Path, PathBuf};

/// Current manifest schema version.
pub const MANIFEST_VERSION: u32 = 2;

/// Repository-relative path of the generated checker authority.
pub const RUST_OUTPUT: &str = "compiler/hew-types/src/wasm_capabilities_generated.rs";

/// Repository-relative path of the generated playground WASI decisions.
pub const PLAYGROUND_OUTPUT: &str = "examples/playground/wasm-capabilities.json";

/// Repository-relative path of the runnable playground manifest truth.
pub const PLAYGROUND_MANIFEST: &str = "examples/playground/manifest.json";

/// Repository-relative path whose feature-policy table is generated.
pub const MATRIX_OUTPUT: &str = "docs/wasm-capability-matrix.md";

const PLAYGROUND_SUMMARY_BEGIN: &str =
    "<!-- BEGIN GENERATED: playground-wasi-capability-summary -->";
const PLAYGROUND_SUMMARY_END: &str = "<!-- END GENERATED: playground-wasi-capability-summary -->";

/// Fully typed manifest schema.
#[derive(Debug, Clone, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct Manifest {
    /// Schema version.
    pub manifest_version: u32,
    /// Target tier descriptors.
    #[serde(default, rename = "tier")]
    pub tiers: Vec<Tier>,
    /// Feature disposition rows.
    #[serde(default, rename = "feature")]
    pub features: Vec<Feature>,
    /// Curated playground entries that are not currently WASI-runnable.
    #[serde(default, rename = "playground_wasi")]
    pub playground_wasi: Vec<PlaygroundWasi>,
}

/// A compilation target tier.
#[derive(Debug, Clone, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct Tier {
    pub id: String,
    pub name: String,
    #[serde(rename = "crate")]
    pub crate_name: String,
    pub target: String,
    pub target_alias: Option<String>,
    pub toolchain: Option<String>,
    pub use_case: String,
    pub runnable: bool,
    pub capability: Option<String>,
}

/// Checker disposition of a feature row.
#[derive(Debug, Clone, Copy, Deserialize, PartialEq, Eq)]
#[serde(rename_all = "kebab-case")]
pub enum CheckerDisposition {
    Pass,
    /// Refused under plain WASI, admitted where a module host supplies it.
    ModuleHost,
    Reject,
}

impl CheckerDisposition {
    fn can_refuse(self) -> bool {
        self != Self::Pass
    }
}

/// Whether an execution profile admits an operation in this row.
#[derive(Debug, Clone, Copy, Default, Deserialize, PartialEq, Eq)]
#[serde(rename_all = "kebab-case")]
pub enum HostDisposition {
    #[default]
    Admit,
    Refuse,
}

/// Runtime support state documented for a feature.
#[derive(Debug, Clone, Copy, Deserialize, PartialEq, Eq)]
#[serde(rename_all = "kebab-case")]
pub enum RuntimeDisposition {
    Implemented,
    HostDependent,
    NativeOnly,
    Cooperative,
}

/// A feature-disposition row.
#[derive(Debug, Clone, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct Feature {
    pub id: String,
    pub enum_variant: Option<String>,
    pub label: String,
    pub prose_label: Option<String>,
    pub reason: Option<String>,
    pub checker: CheckerDisposition,
    pub runtime: RuntimeDisposition,
    pub runtime_status: String,
    #[serde(default)]
    pub deterministic: HostDisposition,
    /// Checker declaration paths for operations the driver cannot schedule.
    #[serde(default)]
    pub deterministic_functions: Vec<String>,
    /// Trusted runtime or compiler endpoint symbols for the same operations.
    #[serde(default)]
    pub deterministic_endpoints: Vec<String>,
    /// Independent admission policy for build-time generators.
    #[serde(default)]
    pub generate: HostDisposition,
    #[serde(default)]
    pub generate_functions: Vec<String>,
    #[serde(default)]
    pub generate_endpoints: Vec<String>,
    #[serde(default)]
    pub categories: Vec<String>,
    /// Exact canonical standard-library module identities.
    #[serde(default)]
    pub native_only_modules: Vec<String>,
    /// Calls on opaque handles owned by a native-only host service.
    #[serde(default)]
    pub native_only_receivers: Vec<String>,
    /// Exact functions or methods, including methods on portable values.
    #[serde(default)]
    pub native_only_functions: Vec<String>,
}

/// Manifest-owned non-runnable playground decision.
#[derive(Debug, Clone, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct PlaygroundWasi {
    pub id: String,
    pub status: PlaygroundWasiStatus,
    pub capability: String,
    pub reason: String,
}

/// Playground WASI status. Pass/runnable rows are deliberately not admitted:
/// they remain proven by the real E2E loop rather than declared by authority.
#[derive(Debug, Clone, Copy, Deserialize, PartialEq, Eq)]
#[serde(rename_all = "snake_case")]
pub enum PlaygroundWasiStatus {
    Unsupported,
}

/// The minimal typed projection consumed from `examples/playground/manifest.json`.
#[derive(Debug, Clone, Deserialize)]
struct PlaygroundManifestEntry {
    id: String,
    capabilities: PlaygroundCapabilities,
}

#[derive(Debug, Clone, Deserialize)]
struct PlaygroundCapabilities {
    wasi: PlaygroundManifestWasiStatus,
}

#[derive(Debug, Clone, Copy, Deserialize, PartialEq, Eq)]
#[serde(rename_all = "snake_case")]
enum PlaygroundManifestWasiStatus {
    Runnable,
    Unsupported,
}

/// A generated repository output.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct GeneratedOutput {
    pub path: &'static str,
    pub contents: String,
}

impl Manifest {
    /// Parse and validate a manifest.
    ///
    /// # Errors
    ///
    /// Returns a TOML schema or cross-row validation diagnostic.
    pub fn parse(src: &str) -> Result<Self, String> {
        let manifest: Self = toml::from_str(src).map_err(|err| err.to_string())?;
        manifest.validate()?;
        Ok(manifest)
    }

    /// Validate cross-row invariants before any output is rendered.
    ///
    /// # Errors
    ///
    /// Returns the first schema-version, identity, disposition, module, marker,
    /// or playground-reference invariant violation.
    #[allow(
        clippy::too_many_lines,
        reason = "authority validation is a single ordered fail-closed pass over the manifest"
    )]
    pub fn validate(&self) -> Result<(), String> {
        if self.manifest_version != MANIFEST_VERSION {
            return Err(format!(
                "manifest_version must be {MANIFEST_VERSION}, got {}",
                self.manifest_version
            ));
        }
        unique(self.tiers.iter().map(|row| row.id.as_str()), "tier id")?;
        unique(
            self.features.iter().map(|row| row.id.as_str()),
            "feature id",
        )?;
        unique(
            self.playground_wasi.iter().map(|row| row.id.as_str()),
            "playground_wasi id",
        )?;

        let mut variants = BTreeSet::new();
        let mut modules = BTreeSet::new();
        let mut receivers = BTreeSet::new();
        let mut functions = BTreeSet::new();
        let mut deterministic_functions = BTreeSet::new();
        let mut deterministic_endpoints = BTreeSet::new();
        let mut generate_functions = BTreeSet::new();
        let mut generate_endpoints = BTreeSet::new();
        for feature in &self.features {
            validate_kebab_id(&feature.id, "feature id")?;
            for (
                profile,
                disposition,
                profile_functions,
                profile_endpoints,
                seen_functions,
                seen_endpoints,
            ) in [
                (
                    "deterministic",
                    feature.deterministic,
                    &feature.deterministic_functions,
                    &feature.deterministic_endpoints,
                    &mut deterministic_functions,
                    &mut deterministic_endpoints,
                ),
                (
                    "generate",
                    feature.generate,
                    &feature.generate_functions,
                    &feature.generate_endpoints,
                    &mut generate_functions,
                    &mut generate_endpoints,
                ),
            ] {
                if disposition == HostDisposition::Admit
                    && (!profile_functions.is_empty() || !profile_endpoints.is_empty())
                {
                    return Err(format!(
                        "admitted feature `{}` must not declare {profile} refusals",
                        feature.id
                    ));
                }
                if disposition == HostDisposition::Refuse
                    && profile_functions.is_empty()
                    && profile_endpoints.is_empty()
                {
                    return Err(format!(
                        "refused feature `{}` needs a function or endpoint identity",
                        feature.id
                    ));
                }
                for function in profile_functions {
                    if function.split('.').count() < 2
                        || !function.split('.').all(valid_source_segment)
                    {
                        return Err(format!(
                            "feature `{}` has invalid {profile} function `{function}`",
                            feature.id
                        ));
                    }
                    if !seen_functions.insert(function) {
                        return Err(format!("duplicate {profile} function `{function}`"));
                    }
                }
                for endpoint in profile_endpoints {
                    if !valid_source_segment(endpoint) {
                        return Err(format!(
                            "feature `{}` has invalid {profile} endpoint `{endpoint}`",
                            feature.id
                        ));
                    }
                    if !seen_endpoints.insert(endpoint) {
                        return Err(format!("duplicate {profile} endpoint `{endpoint}`"));
                    }
                }
            }
            match feature.checker {
                CheckerDisposition::Reject | CheckerDisposition::ModuleHost => {
                    let variant = feature.enum_variant.as_deref().ok_or_else(|| {
                        format!(
                            "feature `{}` with {:?} disposition requires enum_variant",
                            feature.id, feature.checker
                        )
                    })?;
                    validate_rust_variant(variant)?;
                    if !variants.insert(variant) {
                        return Err(format!("duplicate checker enum_variant `{variant}`"));
                    }
                    if feature.reason.as_deref().is_none_or(str::is_empty) {
                        return Err(format!(
                            "feature `{}` with {:?} disposition requires reason",
                            feature.id, feature.checker
                        ));
                    }
                }
                CheckerDisposition::Pass => {
                    if let Some(variant) = &feature.enum_variant {
                        return Err(format!(
                            "feature `{}` with {:?} disposition must not declare enum_variant `{variant}`",
                            feature.id, feature.checker
                        ));
                    }
                }
            }
            let rejected = feature.checker.can_refuse();
            let agrees = match feature.checker {
                CheckerDisposition::Pass => feature.runtime != RuntimeDisposition::NativeOnly,
                CheckerDisposition::ModuleHost => {
                    feature.runtime == RuntimeDisposition::HostDependent
                }
                CheckerDisposition::Reject => feature.runtime == RuntimeDisposition::NativeOnly,
            };
            if !agrees {
                return Err(format!(
                    "feature `{}` disagrees about checker and runtime availability",
                    feature.id
                ));
            }
            let names_source = !feature.native_only_modules.is_empty()
                || !feature.native_only_receivers.is_empty()
                || !feature.native_only_functions.is_empty();
            if rejected != names_source {
                return Err(format!(
                    "feature `{}` must name native-only source operations exactly when rejected",
                    feature.id
                ));
            }
            for module in &feature.native_only_modules {
                if !module.starts_with("std.") || !module.split('.').all(valid_source_segment) {
                    return Err(format!(
                        "feature `{}` has invalid native-only module `{module}`",
                        feature.id
                    ));
                }
                if !modules.insert(module) {
                    return Err(format!("duplicate native-only module `{module}`"));
                }
            }
            for receiver in &feature.native_only_receivers {
                if !receiver.starts_with("std.")
                    || receiver.split('.').count() < 3
                    || !receiver.split('.').all(valid_source_segment)
                {
                    return Err(format!("invalid native-only receiver `{receiver}`"));
                }
                if !receivers.insert(receiver) {
                    return Err(format!("duplicate native-only receiver `{receiver}`"));
                }
            }
            for function in &feature.native_only_functions {
                let Some((module, method)) = function.rsplit_once('.') else {
                    return Err(format!(
                        "feature `{}` has invalid native-only function `{function}`",
                        feature.id
                    ));
                };
                if module.is_empty()
                    || method.is_empty()
                    || !module.split('.').all(|segment| {
                        !segment.is_empty()
                            && segment
                                .chars()
                                .all(|ch| ch == '_' || ch.is_ascii_alphanumeric())
                    })
                    || !method
                        .chars()
                        .all(|ch| ch == '_' || ch.is_ascii_alphanumeric())
                {
                    return Err(format!(
                        "feature `{}` has invalid native-only function `{function}`",
                        feature.id
                    ));
                }
                if !functions.insert(function) {
                    return Err(format!("duplicate native-only function `{function}`"));
                }
            }
        }

        for row in &self.playground_wasi {
            if row.reason.trim().is_empty() {
                return Err(format!(
                    "playground_wasi `{}` requires a non-empty reason",
                    row.id
                ));
            }
            let capability = row.capability.as_str();
            let Some(feature) = self.features.iter().find(|row| row.id == capability) else {
                return Err(format!(
                    "playground_wasi `{}` references unknown capability `{capability}`",
                    row.id
                ));
            };
            if feature.checker == CheckerDisposition::Pass {
                return Err(format!(
                        "playground_wasi `{}` cannot use pass capability `{capability}` as an unsupported decision",
                        row.id
                    ));
            }
        }
        Ok(())
    }

    /// Render every checked-in consumer of the manifest.
    #[must_use]
    pub fn generated_outputs(&self) -> Vec<GeneratedOutput> {
        vec![
            GeneratedOutput {
                path: RUST_OUTPUT,
                contents: self.render_rust(),
            },
            GeneratedOutput {
                path: PLAYGROUND_OUTPUT,
                contents: self.render_playground_json(),
            },
        ]
    }

    /// Render the complete manifest-owned feature-policy table.
    ///
    /// Every cell is derived from typed manifest data. The surrounding prose
    /// remains hand-authored, while [`write_outputs`] replaces this table and
    /// [`stale_outputs`] checks it byte-for-byte.
    ///
    /// # Panics
    ///
    /// Panics only if called on a manually constructed, unvalidated manifest
    /// whose reject row omits its required enum variant. [`Manifest::parse`]
    /// rejects that state.
    #[must_use]
    pub fn render_feature_policy_table(&self) -> String {
        let mut out = String::from(
            "| ID | Feature surface | Diagnostic label | Checker disposition | Diagnostic reason | Runtime status |\n\
             |----|-----------------|------------------|---------------------|-------------------|----------------|\n",
        );
        for feature in &self.features {
            let surface = feature.prose_label.as_deref().unwrap_or(&feature.label);
            let reason = feature.reason.as_deref().unwrap_or("—");
            let disposition = match feature.checker {
                CheckerDisposition::Pass => "Pass".to_string(),
                CheckerDisposition::Reject | CheckerDisposition::ModuleHost => format!(
                    "{} (`{}`)",
                    if feature.checker == CheckerDisposition::Reject {
                        "Reject"
                    } else {
                        "Side modules only"
                    },
                    feature
                        .enum_variant
                        .as_deref()
                        .expect("validated reject variant")
                ),
            };
            writeln!(
                out,
                "| `{}` | {} | {} | {} | {} | {} |",
                markdown_cell(&feature.id),
                markdown_cell(surface),
                markdown_cell(&feature.label),
                markdown_cell(&disposition),
                markdown_cell(reason),
                markdown_cell(&feature.runtime_status),
            )
            .expect("String write");
        }
        out
    }

    /// Render the complete curated-example WASI summary from both authorities.
    ///
    /// Unsupported rows obtain their identity and reason from
    /// `[[playground_wasi]]`; runnable rows are accepted only from the checked
    /// playground manifest that the real WASI E2E loop consumes. The two
    /// sources must agree exactly on every unsupported entry.
    ///
    /// # Errors
    ///
    /// Returns a JSON-schema, duplicate-identity, or cross-authority mismatch
    /// diagnostic.
    pub fn render_playground_wasi_summary(
        &self,
        playground_manifest: &str,
    ) -> Result<String, String> {
        let entries: Vec<PlaygroundManifestEntry> = serde_json::from_str(playground_manifest)
            .map_err(|err| format!("parse {PLAYGROUND_MANIFEST}: {err}"))?;
        let unsupported: BTreeMap<&str, &PlaygroundWasi> = self
            .playground_wasi
            .iter()
            .map(|row| (row.id.as_str(), row))
            .collect();
        let mut seen = BTreeSet::new();
        let mut out = String::from(
            "| Example | `capabilities.wasi` | Reason |\n\
             |---------|---------------------|--------|\n",
        );

        for entry in entries {
            if !seen.insert(entry.id.clone()) {
                return Err(format!(
                    "{PLAYGROUND_MANIFEST}: duplicate example id `{}`",
                    entry.id
                ));
            }
            let (status, reason) = match entry.capabilities.wasi {
                PlaygroundManifestWasiStatus::Runnable => {
                    if unsupported.contains_key(entry.id.as_str()) {
                        return Err(format!(
                            "playground example `{}` is runnable but [[playground_wasi]] declares it unsupported",
                            entry.id
                        ));
                    }
                    ("runnable", "Verified by WASI end-to-end execution")
                }
                PlaygroundManifestWasiStatus::Unsupported => {
                    let row = unsupported.get(entry.id.as_str()).ok_or_else(|| {
                        format!(
                            "playground example `{}` is unsupported without a [[playground_wasi]] authority row",
                            entry.id
                        )
                    })?;
                    ("unsupported", row.reason.as_str())
                }
            };
            writeln!(
                out,
                "| `{}` | `{status}` | {} |",
                markdown_cell(&entry.id),
                markdown_cell(reason),
            )
            .expect("String write");
        }

        if let Some(missing) = unsupported.keys().find(|id| !seen.contains(**id)) {
            return Err(format!(
                "[[playground_wasi]] entry `{missing}` is absent from {PLAYGROUND_MANIFEST}"
            ));
        }
        Ok(out)
    }

    fn checker_features(&self) -> impl Iterator<Item = &Feature> {
        self.features
            .iter()
            .filter(|feature| feature.checker.can_refuse())
    }

    #[allow(
        clippy::too_many_lines,
        reason = "the generated Rust carrier is intentionally rendered in one deterministic pass"
    )]
    fn render_rust(&self) -> String {
        let checker_features: Vec<_> = self.checker_features().collect();
        let mut out = String::from(
            "// @generated by `cargo run -p hew-capability-gen`; do not edit.\n\
             // Source: wasm-capability-manifest.toml\n\n\
             #[rustfmt::skip]\n\
             mod generated {\n\
             /// Stable identity of a manifest-owned WASM capability.\n\
             #[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, PartialOrd, Ord)]\n\
             pub struct WasmCapabilityId(&'static str);\n\n\
             impl WasmCapabilityId {\n\
                 /// Return the stable kebab-case manifest identity.\n\
                 #[must_use]\n\
                 pub const fn as_str(self) -> &'static str { self.0 }\n\
             }\n\n\
             impl std::fmt::Display for WasmCapabilityId {\n\
                 fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {\n\
                     f.write_str(self.0)\n\
                 }\n\
             }\n\n\
             /// Exhaustive reject feature carrier generated from the manifest.\n\
             #[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]\n\
             pub enum WasmUnsupportedFeature {\n",
        );
        for feature in &checker_features {
            let variant = feature.enum_variant.as_deref().expect("validated variant");
            writeln!(out, "    {variant},").expect("String write");
        }
        out.push_str("}\n\n#[allow(clippy::match_same_arms, reason = \"one generated arm per manifest row keeps identity and mutation coverage explicit\")]\nimpl WasmUnsupportedFeature {\n    /// Every reject variant, in manifest order.\n    pub const ALL: &'static [Self] = &[\n");
        for feature in &checker_features {
            writeln!(
                out,
                "        Self::{},",
                feature.enum_variant.as_deref().expect("validated variant")
            )
            .expect("String write");
        }
        out.push_str("    ];\n\n    /// Stable manifest identity.\n    #[must_use]\n    pub const fn capability_id(self) -> WasmCapabilityId {\n        match self {\n");
        for feature in &checker_features {
            writeln!(
                out,
                "            Self::{} => WasmCapabilityId({:?}),",
                feature.enum_variant.as_deref().expect("validated variant"),
                feature.id
            )
            .expect("String write");
        }
        out.push_str("        }\n    }\n\n    /// Stable diagnostic label.\n    #[must_use]\n    pub const fn label(self) -> &'static str {\n        match self {\n");
        for feature in &checker_features {
            writeln!(
                out,
                "            Self::{} => {:?},",
                feature.enum_variant.as_deref().expect("validated variant"),
                feature.label
            )
            .expect("String write");
        }
        out.push_str("        }\n    }\n\n    /// Stable diagnostic reason.\n    #[must_use]\n    pub const fn reason(self) -> &'static str {\n        match self {\n");
        for feature in &checker_features {
            writeln!(
                out,
                "            Self::{} => {:?},",
                feature.enum_variant.as_deref().expect("validated variant"),
                feature.reason.as_deref().expect("validated reason")
            )
            .expect("String write");
        }
        out.push_str("        }\n    }\n\n    /// Whether a host that loads the program as a side module supplies this.\n    #[must_use]\n    pub const fn module_host_supplies(self) -> bool {\n        matches!(self, ");
        let supplied: Vec<_> = checker_features
            .iter()
            .filter(|feature| feature.checker == CheckerDisposition::ModuleHost)
            .map(|feature| {
                format!(
                    "Self::{}",
                    feature.enum_variant.as_deref().expect("validated variant")
                )
            })
            .collect();
        out.push_str(&supplied.join(" | "));
        out.push_str(")\n    }\n}\n\n");

        let capability_ids: BTreeMap<_, _> = self
            .features
            .iter()
            .map(|row| (const_name(&row.id), row.id.as_str()))
            .collect();
        out.push_str("/// Typed constants for the declared feature identities.\npub mod wasm_capability_ids {\n    use super::WasmCapabilityId;\n");
        for (name, id) in capability_ids {
            writeln!(
                out,
                "    pub const {name}: WasmCapabilityId = WasmCapabilityId({id:?});"
            )
            .expect("String write");
        }
        out.push_str("}\n\n/// A native-only stdlib module and its manifest feature identity.\n#[derive(Debug, Clone, Copy, PartialEq, Eq)]\npub struct WasmModuleRejection {\n    pub module: &'static str,\n    pub feature: WasmUnsupportedFeature,\n}\n\n/// A native-only stdlib function with a specific capability classification.\n#[derive(Debug, Clone, Copy, PartialEq, Eq)]\npub struct WasmFunctionRejection {\n    pub module: &'static str,\n    pub function: &'static str,\n    pub feature: WasmUnsupportedFeature,\n}\n\n/// Generated module rejection classification.\npub const NATIVE_ONLY_WASM_MODULE_REJECTIONS: &[WasmModuleRejection] = &[\n");
        for feature in &checker_features {
            for module in &feature.native_only_modules {
                writeln!(
                    out,
                    "    WasmModuleRejection {{ module: {module:?}, feature: WasmUnsupportedFeature::{} }},",
                    feature.enum_variant.as_deref().expect("validated variant")
                )
                .expect("String write");
            }
        }
        out.push_str(
            "];

/// Generated exact-function rejection classification.
pub const NATIVE_ONLY_WASM_FUNCTION_REJECTIONS: &[WasmFunctionRejection] = &[
",
        );
        for feature in &checker_features {
            for function in &feature.native_only_functions {
                let (module, method) = function
                    .rsplit_once('.')
                    .expect("validated native-only function identity");
                writeln!(
                    out,
                    "    WasmFunctionRejection {{ module: {module:?}, function: {method:?}, feature: WasmUnsupportedFeature::{} }},",
                    feature.enum_variant.as_deref().expect("validated variant")
                )
                .expect("String write");
            }
        }
        out.push_str(
            "];

/// Canonical receiver declarations whose methods require a native handle.
pub(crate) const NATIVE_ONLY_WASM_RECEIVERS: &[(&str, WasmUnsupportedFeature)] = &[
",
        );
        for feature in &checker_features {
            for receiver in &feature.native_only_receivers {
                writeln!(
                    out,
                    "    ({receiver:?}, WasmUnsupportedFeature::{}),",
                    feature.enum_variant.as_deref().expect("validated variant")
                )
                .expect("String write");
            }
        }
        out.push_str(
            "];

/// Generated canonical native-only module identities for checker consumers.
pub const NATIVE_ONLY_WASM_MODULES: &[&str] = &[
",
        );
        for feature in &checker_features {
            for module in &feature.native_only_modules {
                writeln!(out, "    {module:?},").expect("String write");
            }
        }
        out.push_str(
            "];

/// A manifest-owned host-operation refusal.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct HostOperation {
    pub identity: &'static str,
    pub capability: WasmCapabilityId,
}
",
        );
        for profile in ["DETERMINISTIC", "GENERATE"] {
            for kind in ["FUNCTION", "ENDPOINT"] {
                writeln!(out, "\n/// Manifest-owned {profile} {kind} refusals.\npub const {profile}_{kind}_REJECTIONS: &[HostOperation] = &[").expect("String write");
                for feature in &self.features {
                    let identities = match (profile, kind) {
                        ("DETERMINISTIC", "FUNCTION") => &feature.deterministic_functions,
                        ("DETERMINISTIC", _) => &feature.deterministic_endpoints,
                        (_, "FUNCTION") => &feature.generate_functions,
                        _ => &feature.generate_endpoints,
                    };
                    for identity in identities {
                        writeln!(out, "    HostOperation {{ identity: {identity:?}, capability: WasmCapabilityId({:?}) }},", feature.id).expect("String write");
                    }
                }
                out.push_str("];\n");
            }
        }
        out.push_str("\n}\n\npub use generated::*;\n");
        out
    }

    fn render_playground_json(&self) -> String {
        if self.playground_wasi.is_empty() {
            return "[]\n".to_string();
        }
        let mut out = String::from("[\n");
        for (index, row) in self.playground_wasi.iter().enumerate() {
            out.push_str("  {\n");
            writeln!(out, "    \"id\": {},", json_string(&row.id)).expect("String write");
            writeln!(out, "    \"status\": \"unsupported\",").expect("String write");
            writeln!(out, "    \"capability\": {},", json_string(&row.capability))
                .expect("String write");
            writeln!(out, "    \"reason\": {}", json_string(&row.reason)).expect("String write");
            if index + 1 == self.playground_wasi.len() {
                out.push_str("  }\n");
            } else {
                out.push_str("  },\n");
            }
        }
        out.push_str("]\n");
        out
    }
}

/// Read, parse, and validate the authority at `root`.
///
/// # Errors
///
/// Returns an I/O, TOML schema, or authority-validation diagnostic.
pub fn load_manifest(root: &Path) -> Result<Manifest, String> {
    let path = root.join("wasm-capability-manifest.toml");
    let src =
        std::fs::read_to_string(&path).map_err(|err| format!("read {}: {err}", path.display()))?;
    Manifest::parse(&src).map_err(|err| format!("{}: {err}", path.display()))
}

fn load_playground_manifest(root: &Path) -> Result<String, String> {
    let path = root.join(PLAYGROUND_MANIFEST);
    std::fs::read_to_string(&path).map_err(|err| format!("read {}: {err}", path.display()))
}

/// Write all generated outputs beneath `root`.
///
/// # Errors
///
/// Returns an I/O diagnostic when an output cannot be written.
pub fn write_outputs(root: &Path, manifest: &Manifest) -> Result<(), String> {
    let matrix_path = root.join(MATRIX_OUTPUT);
    let matrix = std::fs::read_to_string(&matrix_path)
        .map_err(|err| format!("read {}: {err}", matrix_path.display()))?;
    let playground_manifest = load_playground_manifest(root)?;
    let rendered = replace_matrix_generated_sections(&matrix, manifest, &playground_manifest)?;

    for output in manifest.generated_outputs() {
        let path = root.join(output.path);
        std::fs::write(&path, output.contents)
            .map_err(|err| format!("write {}: {err}", path.display()))?;
    }
    std::fs::write(&matrix_path, rendered)
        .map_err(|err| format!("write {}: {err}", matrix_path.display()))?;
    Ok(())
}

/// Check all generated outputs byte-for-byte and return every stale path.
///
/// # Errors
///
/// Returns an I/O diagnostic for failures other than an absent output, which
/// is reported as stale.
pub fn stale_outputs(root: &Path, manifest: &Manifest) -> Result<Vec<PathBuf>, String> {
    let mut stale = Vec::new();
    for output in manifest.generated_outputs() {
        let path = root.join(output.path);
        match std::fs::read_to_string(&path) {
            // core.autocrlf (the Windows CI default) checks these files out
            // with `\r\n`; compare normalized text so the gate checks
            // content, not checkout line endings.
            Ok(existing)
                if normalize_line_endings(&existing)
                    == normalize_line_endings(&output.contents) => {}
            Ok(_) => stale.push(path),
            Err(err) if err.kind() == std::io::ErrorKind::NotFound => stale.push(path),
            Err(err) => return Err(format!("read {}: {err}", path.display())),
        }
    }
    let matrix_path = root.join(MATRIX_OUTPUT);
    let playground_manifest = load_playground_manifest(root)?;
    match std::fs::read_to_string(&matrix_path) {
        Ok(existing) => {
            if replace_matrix_generated_sections(&existing, manifest, &playground_manifest)?
                != existing
            {
                stale.push(matrix_path);
            }
        }
        Err(err) if err.kind() == std::io::ErrorKind::NotFound => stale.push(matrix_path),
        Err(err) => return Err(format!("read {}: {err}", matrix_path.display())),
    }
    Ok(stale)
}

/// Normalize `\r\n` to `\n` so freshness comparisons are checkout-encoding
/// independent. See `stale_outputs` for the rationale.
fn normalize_line_endings(text: &str) -> String {
    text.replace("\r\n", "\n")
}

fn replace_matrix_generated_sections(
    source: &str,
    manifest: &Manifest,
    playground_manifest: &str,
) -> Result<String, String> {
    let source = replace_feature_policy_table(source, manifest)?;
    replace_delimited_section(
        &source,
        PLAYGROUND_SUMMARY_BEGIN,
        PLAYGROUND_SUMMARY_END,
        &manifest.render_playground_wasi_summary(playground_manifest)?,
    )
}

fn replace_feature_policy_table(source: &str, manifest: &Manifest) -> Result<String, String> {
    const HEADING: &str = "## Feature disposition table";
    let lines: Vec<&str> = source.split_inclusive('\n').collect();
    let heading = lines
        .iter()
        .position(|line| line.trim_end_matches(['\r', '\n']) == HEADING)
        .ok_or_else(|| format!("{MATRIX_OUTPUT}: missing `{HEADING}` heading"))?;
    let table_start = lines
        .iter()
        .enumerate()
        .skip(heading + 1)
        .take_while(|(_, line)| !line.starts_with("## "))
        .find_map(|(index, line)| line.starts_with('|').then_some(index))
        .ok_or_else(|| format!("{MATRIX_OUTPUT}: missing feature policy table"))?;
    let table_end = lines
        .iter()
        .enumerate()
        .skip(table_start)
        .find_map(|(index, line)| (!line.starts_with('|')).then_some(index))
        .unwrap_or(lines.len());

    let mut rendered = String::with_capacity(source.len());
    for line in &lines[..table_start] {
        rendered.push_str(line);
    }
    rendered.push_str(&manifest.render_feature_policy_table());
    for line in &lines[table_end..] {
        rendered.push_str(line);
    }
    Ok(rendered)
}

fn replace_delimited_section(
    source: &str,
    begin_marker: &str,
    end_marker: &str,
    contents: &str,
) -> Result<String, String> {
    if source.matches(begin_marker).count() != 1 || source.matches(end_marker).count() != 1 {
        return Err(format!(
            "{MATRIX_OUTPUT}: expected exactly one `{begin_marker}` and `{end_marker}` marker"
        ));
    }
    let begin = source
        .find(begin_marker)
        .expect("marker count validated before replacement");
    let after_begin = begin + begin_marker.len();
    let rest = &source[after_begin..];
    let content_start = after_begin
        + if let Some(stripped) = rest.strip_prefix("\r\n") {
            rest.len() - stripped.len()
        } else if let Some(stripped) = rest.strip_prefix('\n') {
            rest.len() - stripped.len()
        } else {
            0
        };
    if content_start == after_begin {
        return Err(format!(
            "{MATRIX_OUTPUT}: `{begin_marker}` must end its own line"
        ));
    }
    let end = content_start
        + source[content_start..]
            .find(end_marker)
            .ok_or_else(|| format!("{MATRIX_OUTPUT}: `{end_marker}` precedes `{begin_marker}`"))?;

    let mut rendered = String::with_capacity(source.len() + contents.len());
    rendered.push_str(&source[..content_start]);
    rendered.push_str(contents);
    rendered.push_str(&source[end..]);
    Ok(rendered)
}

fn markdown_cell(value: &str) -> String {
    value
        .replace('&', "&amp;")
        .replace('|', "&#124;")
        .replace(['\r', '\n'], "<br>")
}

fn unique<'a>(values: impl Iterator<Item = &'a str>, what: &str) -> Result<(), String> {
    let mut seen = BTreeSet::new();
    for value in values {
        if !seen.insert(value) {
            return Err(format!("duplicate {what} `{value}`"));
        }
    }
    Ok(())
}

fn valid_source_segment(segment: &str) -> bool {
    !segment.is_empty()
        && segment
            .chars()
            .all(|ch| ch == '_' || ch.is_ascii_alphanumeric())
}

fn validate_kebab_id(value: &str, what: &str) -> Result<(), String> {
    let valid = !value.is_empty()
        && !value.starts_with('-')
        && !value.ends_with('-')
        && value
            .chars()
            .all(|ch| ch == '-' || ch.is_ascii_lowercase() || ch.is_ascii_digit());
    if valid {
        Ok(())
    } else {
        Err(format!("invalid {what} `{value}`; expected kebab-case"))
    }
}

fn validate_rust_variant(value: &str) -> Result<(), String> {
    let mut chars = value.chars();
    let valid = chars.next().is_some_and(|ch| ch.is_ascii_uppercase())
        && chars.all(|ch| ch == '_' || ch.is_ascii_alphanumeric());
    if valid {
        Ok(())
    } else {
        Err(format!(
            "invalid checker enum_variant `{value}`; expected a Rust-style variant"
        ))
    }
}

fn const_name(id: &str) -> String {
    id.chars()
        .map(|ch| {
            if ch.is_ascii_alphanumeric() {
                ch.to_ascii_uppercase()
            } else {
                '_'
            }
        })
        .collect()
}

fn json_string(value: &str) -> String {
    let mut out = String::from("\"");
    for ch in value.chars() {
        match ch {
            '\"' => out.push_str("\\\""),
            '\\' => out.push_str("\\\\"),
            '\n' => out.push_str("\\n"),
            '\r' => out.push_str("\\r"),
            '\t' => out.push_str("\\t"),
            ch if ch.is_control() => write!(out, "\\u{:04x}", ch as u32).expect("String write"),
            ch => out.push(ch),
        }
    }
    out.push('\"');
    out
}

#[cfg(test)]
mod tests {
    use super::{replace_delimited_section, Manifest};

    const POLICY: &str = include_str!("../../../wasm-capability-manifest.toml");

    #[test]
    fn runtime_support_and_checker_decisions_must_agree() {
        let policy = Manifest::parse(POLICY).expect("current policy");
        for index in 0..policy.features.len() {
            let mut changed = policy.clone();
            let feature = &mut changed.features[index];
            feature.runtime = match feature.runtime {
                super::RuntimeDisposition::NativeOnly => super::RuntimeDisposition::Implemented,
                _ => super::RuntimeDisposition::NativeOnly,
            };
            let error = changed
                .validate()
                .expect_err("mismatched runtime disposition");
            assert!(
                error.contains("checker and runtime availability"),
                "{error}"
            );
        }
    }

    #[test]
    fn tcp_policies_classify_the_current_connection_methods() {
        let policy = Manifest::parse(POLICY).expect("current policy");
        let tcp = policy
            .features
            .iter()
            .find(|f| f.id == "tcp-networking")
            .unwrap();
        for functions in [&tcp.generate_functions, &tcp.deterministic_functions] {
            let methods: Vec<_> = functions
                .iter()
                .filter_map(|name| name.strip_prefix("std.net.Connection."))
                .collect();
            assert!(methods.contains(&"send"));
            assert!(!methods.contains(&"write"));
        }
    }

    #[test]
    fn native_handle_receivers_are_qualified_and_unique() {
        for (receiver, reason) in [
            ("Child", "invalid"),
            ("other.process.Child", "invalid"),
            ("std..Child", "invalid"),
            ("std.process.Child", "duplicate"),
        ] {
            let mut policy = Manifest::parse(POLICY).expect("current policy");
            let feature = policy
                .features
                .iter_mut()
                .find(|f| f.id == "tcp-networking")
                .unwrap();
            feature.native_only_receivers.push(receiver.to_string());
            let error = policy.validate().expect_err("incorrect receiver policy");
            assert!(
                error.contains(&format!("{reason} native-only receiver")),
                "{error}"
            );
        }
    }

    #[test]
    fn a_rejection_must_name_source_operations() {
        let policy = Manifest::parse(POLICY).expect("current policy");
        let mut missing = policy.clone();
        let feature = missing
            .features
            .iter_mut()
            .find(|feature| feature.checker == super::CheckerDisposition::Reject)
            .expect("a host operation");
        feature.native_only_modules.clear();
        feature.native_only_functions.clear();
        feature.native_only_receivers.clear();
        let error = missing.validate().expect_err("unreachable rejection");
        assert!(error.contains("must name native-only source"), "{error}");
    }

    #[test]
    fn an_unsupported_example_requires_a_rejected_feature() {
        let case = format!("{POLICY}\n[[playground_wasi]]\nid = 'hello'\nstatus = 'unsupported'\nreason = 'test'\n");
        assert!(Manifest::parse(&case).is_err());
        Manifest::parse(&format!("{case}capability = 'tcp-networking'\n"))
            .expect("named rejection");
        for (id, reason) in [
            ("streams", "cannot use pass"),
            ("invented", "unknown capability"),
        ] {
            let text = format!("{case}capability = '{id}'\n");
            let error =
                Manifest::parse(&text).expect_err("unsupported decision without a rejection");
            assert!(error.contains(reason), "{error}");
        }
    }

    // core.autocrlf checks the matrix out with `\r\n` markers on Windows;
    // the parser treats `\r\n` and `\n` identically.
    const BEGIN: &str = "<!-- BEGIN -->";
    const END: &str = "<!-- END -->";

    #[test]
    fn lf_and_crlf_markers_parse_identically() {
        let lf = format!("prefix\n{BEGIN}\nold\n{END}\nsuffix\n");
        let crlf = format!("prefix\r\n{BEGIN}\r\nold\r\n{END}\r\nsuffix\r\n");

        let lf_result = replace_delimited_section(&lf, BEGIN, END, "new\n")
            .expect("LF-delimited source must parse");
        let crlf_result = replace_delimited_section(&crlf, BEGIN, END, "new\n")
            .expect("CRLF-delimited source must parse");

        assert!(lf_result.contains("new\n"));
        assert!(crlf_result.contains("new\n"));
    }
}
