//! Named language items, enum variant order, prelude exports and runtime
//! capabilities extracted from embedded standard-library declarations.
//!
//! [`STDLIB_AUTHORITY`] is precomputed at build time in `build.rs` from the
//! substrate sources so CLI startup avoids parsing the stdlib declarations.

use std::collections::BTreeMap;
use std::sync::LazyLock;

use strum::{EnumIter, IntoEnumIterator};

use crate::LangItem;

pub(crate) mod codegen;
mod extract;

pub use extract::{
    AuthorityBinding, AuthorityDeclarationKind, AuthorityError, AuthorityErrorKind,
    AuthoritySource, EnumVariantOrder, ExternRuntimeCapability, ExternRuntimeCapabilityEntry,
    PreludeExport, StdlibRoot,
};

/// Ordinary standard-library modules implicitly attached to every program.
/// Frontend graph construction and dependency analysis share this floor;
/// physical sources must still prove their canonical stdlib provenance.
pub const IMPLICIT_PRELUDE_STD_SOURCES: [(&str, &str); 5] = [
    ("builtins", include_str!("../../../std/builtins.hew")),
    ("option", include_str!("../../../std/option.hew")),
    ("result", include_str!("../../../std/result.hew")),
    ("iter", include_str!("../../../std/iter.hew")),
    ("string", include_str!("../../../std/string.hew")),
];

include!(concat!(env!("OUT_DIR"), "/shipped_std.rs"));

/// Whether `text` is a standard-library source as this compiler was built
/// with it. An edited copy is not, so it gets a complete check.
pub(crate) fn is_shipped_std(text: &str) -> bool {
    use sha2::{Digest, Sha256};

    SHIPPED_STD
        .binary_search(&Sha256::digest(text).into())
        .is_ok()
}

/// Prelude declarations loaded through ordinary import resolution, including
/// their transitive modules. Empty selections expose no root bindings.
pub const IMPLICIT_PRELUDE_MODULE_LOADS: [&str; 2] = ["link_monitor", "stream"];

pub const SUBSTRATE_SOURCES: &[AuthoritySource<'static>] = &[
    AuthoritySource::embedded(
        StdlibRoot::Builtins,
        "std/builtins.hew",
        include_str!("../../../std/builtins.hew"),
    ),
    AuthoritySource::embedded(
        StdlibRoot::Option,
        "std/option.hew",
        include_str!("../../../std/option.hew"),
    ),
    AuthoritySource::embedded(
        StdlibRoot::Result,
        "std/result.hew",
        include_str!("../../../std/result.hew"),
    ),
    AuthoritySource::embedded(
        StdlibRoot::Failure,
        "std/failure.hew",
        include_str!("../../../std/failure.hew"),
    ),
    AuthoritySource::embedded(
        StdlibRoot::LinkMonitor,
        "std/link_monitor.hew",
        include_str!("../../../std/link_monitor.hew"),
    ),
    AuthoritySource::embedded(
        StdlibRoot::String,
        "std/string.hew",
        include_str!("../../../std/string.hew"),
    ),
    AuthoritySource::embedded(
        StdlibRoot::Fs,
        "std/fs.hew",
        include_str!("../../../std/fs.hew"),
    ),
    AuthoritySource::embedded(
        StdlibRoot::Io,
        "std/io.hew",
        include_str!("../../../std/io.hew"),
    ),
    AuthoritySource::embedded(
        StdlibRoot::Metrics,
        "std/metrics/metrics.hew",
        include_str!("../../../std/metrics/metrics.hew"),
    ),
    AuthoritySource::embedded(
        StdlibRoot::Net,
        "std/net/net.hew",
        include_str!("../../../std/net/net.hew"),
    ),
    AuthoritySource::embedded(
        StdlibRoot::NetDns,
        "std/net/dns/dns.hew",
        include_str!("../../../std/net/dns/dns.hew"),
    ),
    AuthoritySource::embedded(
        StdlibRoot::Process,
        "std/process.hew",
        include_str!("../../../std/process.hew"),
    ),
    AuthoritySource::embedded(
        StdlibRoot::Semaphore,
        "std/semaphore.hew",
        include_str!("../../../std/semaphore.hew"),
    ),
    AuthoritySource::embedded(
        StdlibRoot::Stream,
        "std/stream.hew",
        include_str!("../../../std/stream.hew"),
    ),
    AuthoritySource::embedded(
        StdlibRoot::Prelude,
        "std/prelude.hew",
        include_str!("../../../std/prelude.hew"),
    ),
];

#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash, EnumIter)]
pub enum Intrinsic {
    MathExp,
    MathLog,
    MathSqrt,
    MathSin,
    MathCos,
    MathFloor,
    MathCeil,
    MathAbs,
    MathPow,
    MathMax,
    MathMin,
    MathReplacesMin,
    MathReplacesMax,
    MathRound,
    MathTan,
    MathAsin,
    MathAcos,
    MathAtan,
    MathAtan2,
    MathSinh,
    MathCosh,
    MathTanh,
    MathExp2,
    MathLog2,
    MathLog10,
    MathLog1p,
    MathExpm1,
    MathCbrt,
    MathHypot,
    MathFmod,
    MathFma,
    MathTrunc,
    MathCopysign,
    MathPowi,
    MathFromBits,
    MemAlloc,
    MemRealloc,
    MemDealloc,
    MemPtrOffset,
    MemPtrCopy,
    CodecCborEncode,
    CodecCborDecode,
    CodecJsonEncode,
    CodecJsonDecode,
    CodecYamlEncode,
    CodecYamlDecode,
    CodecTomlEncode,
    CodecTomlDecode,
    CodecMsgpackEncode,
    CodecMsgpackDecode,
}

impl Intrinsic {
    #[must_use]
    pub const fn key(self) -> &'static str {
        match self {
            Self::MathExp => "math.exp",
            Self::MathLog => "math.log",
            Self::MathSqrt => "math.sqrt",
            Self::MathSin => "math.sin",
            Self::MathCos => "math.cos",
            Self::MathFloor => "math.floor",
            Self::MathCeil => "math.ceil",
            Self::MathAbs => "math.abs",
            Self::MathPow => "math.pow",
            Self::MathMax => "math.max",
            Self::MathMin => "math.min",
            Self::MathReplacesMin => "math.replaces_min",
            Self::MathReplacesMax => "math.replaces_max",
            Self::MathRound => "math.round",
            Self::MathTan => "math.tan",
            Self::MathAsin => "math.asin",
            Self::MathAcos => "math.acos",
            Self::MathAtan => "math.atan",
            Self::MathAtan2 => "math.atan2",
            Self::MathSinh => "math.sinh",
            Self::MathCosh => "math.cosh",
            Self::MathTanh => "math.tanh",
            Self::MathExp2 => "math.exp2",
            Self::MathLog2 => "math.log2",
            Self::MathLog10 => "math.log10",
            Self::MathLog1p => "math.log1p",
            Self::MathExpm1 => "math.expm1",
            Self::MathCbrt => "math.cbrt",
            Self::MathHypot => "math.hypot",
            Self::MathFmod => "math.fmod",
            Self::MathFma => "math.fma",
            Self::MathTrunc => "math.trunc",
            Self::MathCopysign => "math.copysign",
            Self::MathPowi => "math.powi",
            Self::MathFromBits => "math.from_bits",
            Self::MemAlloc => "mem.alloc",
            Self::MemRealloc => "mem.realloc",
            Self::MemDealloc => "mem.dealloc",
            Self::MemPtrOffset => "mem.ptr_offset",
            Self::MemPtrCopy => "mem.ptr_copy",
            Self::CodecCborEncode => "codec.cbor.encode",
            Self::CodecCborDecode => "codec.cbor.decode",
            Self::CodecJsonEncode => "codec.json.encode",
            Self::CodecJsonDecode => "codec.json.decode",
            Self::CodecYamlEncode => "codec.yaml.encode",
            Self::CodecYamlDecode => "codec.yaml.decode",
            Self::CodecTomlEncode => "codec.toml.encode",
            Self::CodecTomlDecode => "codec.toml.decode",
            Self::CodecMsgpackEncode => "codec.msgpack.encode",
            Self::CodecMsgpackDecode => "codec.msgpack.decode",
        }
    }

    /// The codec operation of a format module's `encode`/`decode`.
    #[must_use]
    pub fn codec(self) -> Option<crate::Codec> {
        use crate::CodecDirection::{Decode, Encode};
        use crate::CodecFormat as F;
        let (format, direction) = match self {
            Self::CodecCborEncode => (F::Cbor, Encode),
            Self::CodecCborDecode => (F::Cbor, Decode),
            Self::CodecJsonEncode => (F::Json, Encode),
            Self::CodecJsonDecode => (F::Json, Decode),
            Self::CodecYamlEncode => (F::Yaml, Encode),
            Self::CodecYamlDecode => (F::Yaml, Decode),
            Self::CodecTomlEncode => (F::Toml, Encode),
            Self::CodecTomlDecode => (F::Toml, Decode),
            Self::CodecMsgpackEncode => (F::Msgpack, Encode),
            Self::CodecMsgpackDecode => (F::Msgpack, Decode),
            _ => return None,
        };
        Some(crate::Codec { format, direction })
    }

    #[must_use]
    pub fn from_key(key: &str) -> Option<Self> {
        Self::iter().find(|intrinsic| intrinsic.key() == key)
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub enum OverloadGroup {
    Println,
    Print,
    ToString,
    Len,
}

impl OverloadGroup {
    pub const ALL: [Self; 4] = [Self::Println, Self::Print, Self::ToString, Self::Len];

    #[must_use]
    pub const fn key(self) -> &'static str {
        match self {
            Self::Println => "println",
            Self::Print => "print",
            Self::ToString => "to_string",
            Self::Len => "len",
        }
    }

    #[must_use]
    pub fn from_key(key: &str) -> Option<Self> {
        Self::ALL.into_iter().find(|group| group.key() == key)
    }
}

#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct StdlibAuthority {
    lang_items: BTreeMap<LangItem, AuthorityBinding>,
    extern_runtime_capabilities: BTreeMap<String, ExternRuntimeCapabilityEntry>,
    enum_variant_orders: BTreeMap<String, EnumVariantOrder>,
    prelude_exports: Vec<PreludeExport>,
}

impl StdlibAuthority {
    #[must_use]
    pub fn lang_items(&self) -> &BTreeMap<LangItem, AuthorityBinding> {
        &self.lang_items
    }

    #[must_use]
    pub fn extern_runtime_capabilities(&self) -> &BTreeMap<String, ExternRuntimeCapabilityEntry> {
        &self.extern_runtime_capabilities
    }

    #[must_use]
    pub fn extern_runtime_capability(
        &self,
        module_name: &str,
        declaration: &str,
    ) -> Option<ExternRuntimeCapability> {
        let relative_module = module_name.strip_prefix("std.")?;
        let qualified = format!("{}::{declaration}", relative_module.replace('.', "::"));
        self.extern_runtime_capabilities
            .get(&qualified)
            .map(|entry| entry.capability)
    }

    #[must_use]
    pub fn enum_variant_orders(&self) -> &BTreeMap<String, EnumVariantOrder> {
        &self.enum_variant_orders
    }

    #[must_use]
    pub fn prelude_exports(&self) -> &[PreludeExport] {
        &self.prelude_exports
    }
}

include!(concat!(env!("OUT_DIR"), "/stdlib_authority.rs"));

fn precomputed_stdlib_authority() -> StdlibAuthority {
    let lang_items = PRECOMPUTED_LANG_ITEMS
        .iter()
        .map(|&(item, root, declaration, kind)| {
            (
                item,
                AuthorityBinding {
                    root,
                    declaration: declaration.to_string(),
                    kind,
                },
            )
        })
        .collect();
    let extern_runtime_capabilities = PRECOMPUTED_EXTERN_RUNTIME_CAPABILITIES
        .iter()
        .map(|&(qualified, root, declaration, kind, capability)| {
            (
                qualified.to_string(),
                ExternRuntimeCapabilityEntry {
                    binding: AuthorityBinding {
                        root,
                        declaration: declaration.to_string(),
                        kind,
                    },
                    capability,
                },
            )
        })
        .collect();
    let enum_variant_orders = PRECOMPUTED_ENUM_VARIANT_ORDERS
        .iter()
        .map(|&(qualified, root, declaration, variants)| {
            (
                qualified.to_string(),
                EnumVariantOrder {
                    root,
                    declaration: declaration.to_string(),
                    variants: variants
                        .iter()
                        .map(|&variant| variant.to_string())
                        .collect(),
                },
            )
        })
        .collect();
    let prelude_exports = PRECOMPUTED_PRELUDE_EXPORTS
        .iter()
        .map(|&(module, name, alias)| PreludeExport {
            module: module.to_string(),
            name: name.to_string(),
            alias: alias.map(str::to_string),
        })
        .collect();
    StdlibAuthority {
        lang_items,
        extern_runtime_capabilities,
        enum_variant_orders,
        prelude_exports,
    }
}

pub static STDLIB_AUTHORITY: LazyLock<StdlibAuthority> =
    LazyLock::new(precomputed_stdlib_authority);

#[must_use]
pub fn authority() -> &'static StdlibAuthority {
    &STDLIB_AUTHORITY
}

/// Parse and validate a set of authority sources.
///
/// Recognized authority attributes on an [`AuthoritySource::external`] input
/// are rejected before their payload is considered.
///
/// # Errors
///
/// Returns an [`AuthorityError`] when a source does not parse, an authority
/// attribute is outside the known stdlib roots, or a recognized key/value is
/// malformed, unknown, misplaced, or duplicated.
pub fn load_stdlib_authority(
    sources: &[AuthoritySource<'_>],
) -> Result<StdlibAuthority, AuthorityError> {
    let extracted = extract::extract_stdlib_authority(sources, LangItem::from_key)?;
    Ok(StdlibAuthority {
        lang_items: extracted.lang_items,
        extern_runtime_capabilities: extracted.extern_runtime_capabilities,
        enum_variant_orders: extracted.enum_variant_orders,
        prelude_exports: extracted.prelude_exports,
    })
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn precomputed_stdlib_authority_matches_dynamic_load() {
        let specs: Vec<_> = SUBSTRATE_SOURCES
            .iter()
            .map(|source| (source.root.expect("embedded root"), source.path))
            .collect();
        assert_eq!(specs.as_slice(), extract::SUBSTRATE_SPECS);

        let dynamic = load_stdlib_authority(SUBSTRATE_SOURCES)
            .expect("embedded stdlib authority sources must load");
        assert_eq!(authority(), &dynamic);
    }

    #[test]
    fn every_intrinsic_key_round_trips() {
        for intrinsic in Intrinsic::iter() {
            assert_eq!(Intrinsic::from_key(intrinsic.key()), Some(intrinsic));
        }
    }

    #[test]
    fn embedded_substrate_populates_existing_authorities() {
        let authority = load_stdlib_authority(SUBSTRATE_SOURCES)
            .expect("embedded stdlib authority sources must load");

        for key in [
            LangItem::Add,
            LangItem::AddAdd,
            LangItem::Sub,
            LangItem::SubSub,
            LangItem::Neg,
            LangItem::NegNeg,
            LangItem::Mul,
            LangItem::MulMul,
            LangItem::Div,
            LangItem::DivDiv,
            LangItem::Rem,
            LangItem::RemRem,
            LangItem::MulBy,
            LangItem::MulByMulBy,
            LangItem::DivBy,
            LangItem::DivByDivBy,
            LangItem::Index,
            LangItem::IndexGet,
            LangItem::IndexAt,
            LangItem::Display,
            LangItem::DisplayFmt,
        ] {
            assert!(
                authority.lang_items().contains_key(&key),
                "missing existing lang item {}",
                key.key()
            );
        }
        assert!(
            authority
                .enum_variant_orders()
                .contains_key("builtins::SendError"),
            "builtins enum orders must be collected"
        );
        assert!(
            authority
                .enum_variant_orders()
                .contains_key("failure::CrashAction"),
            "failure enum orders must be collected"
        );
        assert_eq!(
            authority.extern_runtime_capabilities()["metrics::hew_metric_counter_register"]
                .capability,
            ExternRuntimeCapability::Metrics,
            "metrics externs must carry the authority that installs their RuntimeInner"
        );
    }

    #[test]
    fn synthetic_sources_populate_shared_authorities() {
        let sources = [
            AuthoritySource::embedded(
                StdlibRoot::Builtins,
                "std/builtins.hew",
                r#"#[lang_item("option")]
pub enum Maybe<T> {
    Some(T);
    None;
}

extern "C" {
    #[runtime_capability("metrics")]
    fn hew_connect();
}
"#,
            ),
            AuthoritySource::embedded(
                StdlibRoot::Prelude,
                "std/prelude.hew",
                "import std.builtins.{ Maybe as Option };\n",
            ),
        ];

        let authority =
            load_stdlib_authority(&sources).expect("synthetic authority sources must load");
        assert_eq!(
            authority.lang_items()[&LangItem::Option].declaration,
            "Maybe"
        );
        assert_eq!(
            authority.extern_runtime_capabilities()["builtins::hew_connect"].capability,
            ExternRuntimeCapability::Metrics
        );
        assert_eq!(
            authority.enum_variant_orders()["builtins::Maybe"].variants,
            vec!["Some".to_string(), "None".to_string()]
        );
        assert_eq!(
            authority.prelude_exports(),
            &[PreludeExport {
                module: "std.builtins".to_string(),
                name: "Maybe".to_string(),
                alias: Some("Option".to_string()),
            }]
        );
    }

    #[test]
    fn extern_runtime_capability_lookup_accepts_dotted_and_scoped_std_modules() {
        let authority = load_stdlib_authority(SUBSTRATE_SOURCES)
            .expect("embedded stdlib authority sources must load");

        assert_eq!(
            authority.extern_runtime_capability("std.metrics", "hew_metric_counter_register"),
            Some(ExternRuntimeCapability::Metrics)
        );
        assert_eq!(
            authority.extern_runtime_capability("user.metrics", "hew_metric_counter_register"),
            None
        );
    }

    #[test]
    fn shipped_prelude_manifest_covers_its_named_surfaces() {
        let exports = authority().prelude_exports();
        for (module, name) in [
            ("std.failure", "CrashInfo"),
            ("std.failure", "CrashAction"),
            ("std.failure", "CrashNotification"),
            ("std.failure", "CrashKind"),
            ("std.link_monitor", "MonitorRef"),
            ("std.link_monitor", "LinkPartition"),
        ] {
            assert!(exports
                .iter()
                .any(|export| { export.module == module && export.name == name }));
        }
    }

    #[test]
    fn prelude_module_import_is_a_pointed_build_error() {
        let source = AuthoritySource::embedded(
            StdlibRoot::Prelude,
            "std/prelude.hew",
            "import std.math as math;\n",
        );
        let error = load_stdlib_authority(&[source])
            .expect_err("a whole-module prelude import must fail closed");

        assert_eq!(
            error.kind,
            AuthorityErrorKind::PreludeModuleImport {
                module: "std.math".to_string(),
            }
        );
    }

    #[test]
    fn unknown_lang_item_key_is_a_pointed_build_error() {
        let source = AuthoritySource::embedded(
            StdlibRoot::Builtins,
            "std/builtins.hew",
            r#"#[lang_item("display_typo")] pub trait Display {}"#,
        );
        let error =
            load_stdlib_authority(&[source]).expect_err("unknown lang-item keys must fail closed");

        assert_eq!(error.source_path, "std/builtins.hew");
        assert_eq!(error.declaration.as_deref(), Some("Display"));
        assert_eq!(
            error.kind,
            AuthorityErrorKind::UnknownLangItem {
                key: "display_typo".to_string(),
            }
        );
        assert!(
            error.to_string().contains("display_typo"),
            "build error must name the rejected key: {error}"
        );
    }

    #[test]
    fn authority_attribute_outside_std_roots_is_rejected() {
        let source = AuthoritySource::external(
            "src/main.hew",
            r#"#[lang_item("display_fmt")] pub fn fmt() {}"#,
        );
        let error = load_stdlib_authority(&[source])
            .expect_err("authority attributes outside std roots must fail closed");

        assert_eq!(error.source_path, "src/main.hew");
        assert_eq!(error.declaration.as_deref(), Some("fmt"));
        assert_eq!(
            error.kind,
            AuthorityErrorKind::AttributeOutsideStdRoot {
                attribute: "lang_item".to_string(),
            }
        );
        assert!(
            error.to_string().contains("substrate-only"),
            "outside-root error must explain the privilege boundary: {error}"
        );
    }

    #[test]
    fn runtime_capability_on_non_extern_declaration_is_rejected() {
        let source = AuthoritySource::embedded(
            StdlibRoot::Net,
            "std/net/net.hew",
            r#"#[runtime_capability("metrics")] pub fn connect() {}"#,
        );
        let error = load_stdlib_authority(&[source])
            .expect_err("runtime capabilities must only decorate extern declarations");

        assert_eq!(error.declaration.as_deref(), Some("connect"));
        assert_eq!(
            error.kind,
            AuthorityErrorKind::InvalidAttributePlacement {
                attribute: "runtime_capability".to_string(),
            }
        );
    }

    #[test]
    fn runtime_capability_outside_std_roots_is_rejected() {
        let source = AuthoritySource::external(
            "src/main.hew",
            r#"
extern "C" {
    #[runtime_capability("metrics")]
    fn connect();
}
"#,
        );
        let error = load_stdlib_authority(&[source])
            .expect_err("runtime capabilities outside std roots must fail closed");

        assert_eq!(error.declaration.as_deref(), Some("connect"));
        assert_eq!(
            error.kind,
            AuthorityErrorKind::AttributeOutsideStdRoot {
                attribute: "runtime_capability".to_string(),
            }
        );
    }

    #[test]
    fn unknown_runtime_capability_is_rejected() {
        let source = AuthoritySource::embedded(
            StdlibRoot::Net,
            "std/net/net.hew",
            r#"
extern "C" {
    #[runtime_capability("blocking_forever")]
    fn connect();
}
"#,
        );
        let error = load_stdlib_authority(&[source])
            .expect_err("unknown runtime capabilities must fail closed");

        assert_eq!(
            error.kind,
            AuthorityErrorKind::UnknownRuntimeCapability {
                key: "blocking_forever".to_string(),
            }
        );
    }

    #[test]
    fn intrinsic_and_runtime_outside_std_roots_are_rejected() {
        for (expected, snippet) in [
            (
                "intrinsic",
                r#"#[intrinsic("math.sqrt")] pub fn sqrt(x: f64) -> f64;"#,
            ),
            (
                "runtime",
                "type T {} impl T { #[runtime(family = BytesLen)] fn len(self) -> i64 { 0 } }",
            ),
        ] {
            let source = AuthoritySource::external("src/main.hew", snippet);
            let error = load_stdlib_authority(&[source])
                .expect_err("substrate attributes outside std roots must fail closed");
            assert_eq!(
                error.kind,
                AuthorityErrorKind::AttributeOutsideStdRoot {
                    attribute: expected.to_string(),
                }
            );
        }
    }
}
