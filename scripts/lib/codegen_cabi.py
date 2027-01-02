"""LLVM-facing ABI descriptions derived from the Rust definitions."""

import re

# Only records that emitted code reads, writes or allocates belong here.
# The registry selects definitions. The field names, types and order come
# from those definitions.
RECORDS = {
    "calendar_parts_result": ("runtime/hew-std/src/time/datetime.rs", "HewCalendarPartsResult"),
    "calendar_text_result": ("runtime/hew-std/src/time/datetime.rs", "HewCalendarTextResult"),
    "calendar_time_result": ("runtime/hew-std/src/time/datetime.rs", "HewCalendarTimeResult"),
    "child_lookup_result": ("runtime/hew-runtime/src/supervisor/mod.rs", "ChildLookupResult"),
    "duration": ("runtime/hew-runtime/src/duration.rs", "HewDuration"),
    "fs_metadata": ("runtime/hew-runtime/src/file_secure.rs", "HewFsMetadata"),
    "fs_space": ("runtime/hew-runtime/src/file_secure.rs", "HewFsSpace"),
    "snapshot_filter_event": (
        "runtime/hew-runtime/src/hew_node/observation.rs",
        "PublicationFilterEvent",
    ),
    "snapshot_member": ("runtime/hew-runtime/src/hew_node/observation.rs", "Member"),
    "snapshot_registration": (
        "runtime/hew-runtime/src/hew_node/observation.rs",
        "Registration",
    ),
    "string_cursor_step": ("runtime/hew-runtime/src/string.rs", "HewStringCursorStep"),
    "timer_handle": ("runtime/hew-runtime/src/timer_wheel.rs", "HewTimerHandle"),
    "tls_read_result": ("runtime/hew-std/src/tls.rs", "HewTlsReadResult"),
    "tls_write_result": ("runtime/hew-std/src/tls.rs", "HewTlsWriteResult"),
    "bytes_triple": ("runtime/hew-runtime/src/bytes_value.rs", "BytesTriple"),
    "callable_descriptor": ("runtime/hew-cabi/src/callable.rs", "HewCallableDescriptor"),
    "callable_value": ("runtime/hew-cabi/src/callable.rs", "HewCallableValue"),
    "caller_stamp": ("runtime/hew-runtime/src/actor_caller.rs", "HewCallerStamp"),
    "coro_frame_prefix": ("runtime/hew-runtime/src/cont.rs", "CoroFramePrefix"),
    "coro_invocation": ("runtime/hew-cabi/src/coro.rs", "HewCoroInvocation"),
    "down_message": ("runtime/hew-runtime/src/monitor.rs", "HewDownMessage"),
    "exit_message": ("runtime/hew-runtime/src/link.rs", "ExitMessage"),
    "live_leaf": ("runtime/hew-cabi/src/live.rs", "HewLiveLeaf"),
    "location": ("runtime/hew-runtime/src/node_identity.rs", "HewLocation"),
    "managed_frame": ("runtime/hew-cabi/src/managed.rs", "HewManagedFrame"),
    "managed_frame_operation": ("runtime/hew-cabi/src/managed.rs", "HewManagedFrameOperation"),
    "managed_frame_slot": ("runtime/hew-cabi/src/managed.rs", "HewManagedFrameSlot"),
    "managed_input": (
        "runtime/hew-runtime/src/owned_value_budget/materialize.rs",
        "HewManagedInput",
    ),
    "managed_value_descriptor": (
        "runtime/hew-cabi/src/managed.rs",
        "HewManagedValueDescriptor",
    ),
    "map_header": ("runtime/hew-runtime/src/hashmap.rs", "HewLayoutHashMap"),
    "map_probe": ("runtime/hew-cabi/src/map.rs", "HewLayoutMapProbe"),
    "string_header": ("runtime/hew-cabi/src/string.rs", "HewStringHeader"),
    "map_key_layout": ("runtime/hew-cabi/src/map.rs", "HewMapKeyLayout"),
    "native_child_spec": (
        "runtime/hew-runtime/src/supervisor/declaration.rs",
        "HewNativeChildSpec",
    ),
    "native_crash_context": (
        "runtime/hew-runtime/src/actor_native_cleanup.rs",
        "HewNativeCrashContext",
    ),
    "native_periodic_handler": (
        "runtime/hew-runtime/src/actor/spawn.rs",
        "HewNativePeriodicHandler",
    ),
    "node_id": ("runtime/hew-runtime/src/node_identity.rs", "HewNodeId"),
    "notification_target": ("runtime/hew-runtime/src/monitor.rs", "HewNotificationTarget"),
    "poll": ("runtime/hew-cabi/src/lib.rs", "HewPoll"),
    "timestamp": ("runtime/hew-cabi/src/time.rs", "HewTimestamp"),
    "trait_object": ("runtime/hew-runtime/src/trait_object.rs", "HewTraitObject"),
    "value_layout": ("runtime/hew-cabi/src/value.rs", "HewValueLayout"),
    "value_frame": ("runtime/hew-runtime/src/value_walk.rs", "HewValueFrame"),
    "vector_header": ("runtime/hew-cabi/src/vec.rs", "HewVec"),
    "vtable": ("runtime/hew-runtime/src/trait_object.rs", "HewVtable"),
    "wire_member": ("runtime/hew-codec/src/table.rs", "Member"),
    "wire_table": ("runtime/hew-codec/src/table.rs", "Table"),
}

SCALARS = {
    "bool": "Bool",
    "i8": "I8",
    "u8": "U8",
    "i16": "I16",
    "u16": "U16",
    "i32": "I32",
    "u32": "I32",
    "c_int": "I32",
    "i64": "I64",
    "u64": "I64",
    "isize": "Word",
    "usize": "Word",
    "f32": "F32",
    "f64": "F64",
}

# Audited runtime exports whose return value is always either null or a freshly
# allocated heap object that aliases no previously accessible object.
# Never include functions that may return retained, shared or immortal pointers.
NOALIAS_RETURN_SYMBOLS = frozenset(
    {
        "hew_actor_payload_alloc",
        "hew_actor_payload_try_alloc",
        "hew_alloc",
        "hew_fault_from_cancellation",
        "hew_fault_new",
        "hew_fault_new_assertion",
        "hew_fault_new_bounds",
        "hew_fault_new_linked_exit",
        "hew_fault_new_panic",
        "hew_fault_new_unhandled_failure",
        "hew_hashmap_new_with_layout",
        "hew_hashmap_new_with_layout_checked",
        "hew_string_builder_new",
        "hew_vec_new",
        "hew_vec_new_f64",
        "hew_vec_new_i64",
        "hew_vec_new_str",
        "hew_vec_new_with_elem_layout",
        "hew_vec_new_with_elem_layout_capacity",
        "hew_vec_new_with_elem_size",
        "hew_vec_new_with_layout",
        "hew_vec_try_new_with_elem_layout_capacity",
    }
)

# Audited pure read-only, non-trapping, always-terminating runtime queries that
# never mutate global state, TLS, locks or refcounts.
READONLY_WILLRETURN_SYMBOLS = frozenset(
    {
        "hew_bytes_hash",
        "hew_bytes_len",
        "hew_hashmap_find",
        "hew_string_byte_length",
        "hew_string_compare",
        "hew_string_contains",
        "hew_string_ends_with",
        "hew_string_equals",
        "hew_string_find_from",
        "hew_string_hash",
        "hew_string_is_empty",
        "hew_string_length",
        "hew_string_starts_with",
    }
)


# Rust guarantees the nullable-pointer optimization for Option<extern fn>.
# Resolve callback aliases, transparent carriers and integer reprs from source
# so a change to their underlying C ABI is visible to the generator.
def abi_type(ty, definitions, *, record=False):
    if ty.startswith(("*mut ", "*const ", "&mut ", "&")):
        return "Pointer"
    if re.match(r'(?:unsafe )?extern "C(?:-unwind)?" fn\(', ty):
        return "Pointer"
    if ty.startswith("Option<") and ty.endswith(">"):
        inner = ty[7:-1]
        # Option<raw pointer> has a separate discriminant.
        result = None if inner.startswith(("*", "&")) else abi_type(inner, definitions)
        if result == "Pointer":
            return result
        raise ValueError(f"unsupported optional ABI carrier {ty}")
    name = ty.split("::")[-1]
    if name in SCALARS:
        return SCALARS[name]
    if name in definitions:
        kind, underlying = definitions[name]
        if kind == "scalar":
            return abi_type(underlying, definitions, record=record)
        if kind == "alias" and underlying.split("::")[-1] != name:
            return abi_type(underlying, definitions, record=record)
    if record:
        array = re.fullmatch(r"\[([^;]+); (\d+)\]", ty)
        if array:
            return f"Array(&FieldKind::{abi_type(array[1], definitions, record=True)}, {array[2]})"
        if ty.startswith("AtomicPtr<"):
            return "Pointer"
        if name.startswith("Atomic"):
            return abi_type(name[6:].lower(), definitions, record=True)
        if ty.startswith("PhantomData<"):
            return "Marker"
        for module, (_, rust_name) in RECORDS.items():
            if name == rust_name:
                return f"Record(&super::{module}::RECORD)"
        raise ValueError(f"unsupported C record field type {ty}")
    if name in ("", "!", "()"):
        return "Void"
    # By-value aggregates require target ABI classification (sret/byval,
    # register splitting, etc.). Codegen must refuse them until supported.
    return "Unsupported"


def type_definitions(sources):
    definitions = {}
    for path in sorted(sources):
        text = path.read_text()
        for name, ty in re.findall(
            r"^\s*(?:pub(?:\([^\n)]*\))?\s+)?type\s+(\w+)\s*=\s*([^;]+);", text, re.M
        ):
            # Keeping paths while parsing generic types prevents selecting a
            # suffix of a qualified Option or callback signature.
            definitions[name] = ("alias", " ".join(ty.split()))
        for ty, name in re.findall(r"(?m)^pub use ([\w:]+) as (\w+);", text):
            definitions[name] = ("alias", ty)
        for ty, name in re.findall(
            r"#\[repr\((i\d+|u\d+)\)\](?:\s*#\[[^\n]*\])*\s*pub enum (\w+)", text
        ):
            definitions[name] = ("scalar", ty)
        for name, ty in re.findall(
            r"#\[repr\(transparent\)\](?:\s*#\[[^\]]*\])*\s*pub struct (\w+)\((?:pub )?([iu]\w+)\);",
            text,
        ):
            definitions[name] = ("scalar", ty)
    return definitions


def signature_text(symbol, row, definitions, split_arguments, balanced_end):
    if row is None:
        return "None"
    signature = row["signature"]
    start = signature.index("(")
    end = balanced_end(signature, start, "(", ")")
    params = split_arguments(signature[start + 1 : end])
    ret = signature[end + 1 :].strip().removeprefix("-> ").strip()
    types = [abi_type(ty, definitions) for ty in params]
    result = abi_type(ret, definitions)
    if "Unsupported" in types:
        raise ValueError(f"unsupported C parameter in {signature}")
    encoded = {
        "Void": "v",
        "Bool": "b",
        "I8": "c",
        "U8": "C",
        "I16": "s",
        "U16": "S",
        "I32": "i",
        "I64": "l",
        "Word": "w",
        "F32": "f",
        "F64": "d",
        "Pointer": "p",
    }
    shape = "".join(encoded[ty] for ty in types)
    noalias_return = symbol in NOALIAS_RETURN_SYMBOLS
    readonly_willreturn = symbol in READONLY_WILLRETURN_SYMBOLS
    if noalias_return and result != "Pointer":
        raise ValueError(
            f"noalias return attribute requires pointer result in {symbol}: {signature}"
        )
    if readonly_willreturn and (row["unwind"] or ret == "!"):
        raise ValueError(
            f"readonly+willreturn attribute forbids unwind/noreturn in {symbol}: {signature}"
        )
    flags = (
        ("u" if row["unwind"] else "")
        + ("n" if ret == "!" else "")
        + ("c" if row["cold"] else "")
        + ("a" if noalias_return else "")
        + ("r" if readonly_willreturn else "")
    )
    if result == "Unsupported":
        matching = [
            module
            for module, (path, name) in RECORDS.items()
            if ret.split("::")[-1] == name
            and (name != "Member" or row["source"].startswith(path + ":"))
        ]
        if len(matching) != 1:
            raise ValueError(f"unsupported C result in {signature}")
        return f'Some(Abi::RecordResult("{shape}", "{flags}", &c_records::{matching[0]}::RECORD))'
    return f'Some(Abi::Scalar("{shape}{encoded[result]}", "{flags}"))'


def codegen_abi_text(root, functions, split_arguments, balanced_end):
    sources = {
        path
        for crate in ("runtime/hew-runtime", "runtime/hew-cabi", "runtime/hew-std")
        for path in (root / crate / "src").rglob("*.rs")
    }
    definitions = type_definitions(sources)
    lines = [
        "// Generated by scripts/generate-cabi-surface.py; do not edit.",
        "use super::Abi;",
        "use hew_mir::physical::c_records;",
        "",
        "#[rustfmt::skip]",
        "pub(super) const FUNCTIONS: &[(&str, Option<Abi>, Option<Abi>)] = &[",
    ]
    native, wasi = (functions[target] for target in ("native", "wasm32-wasip1"))
    all_symbols = native.keys() | wasi.keys()
    missing_attrs = (NOALIAS_RETURN_SYMBOLS | READONLY_WILLRETURN_SYMBOLS) - all_symbols
    if missing_attrs:
        raise ValueError(
            f"C ABI optimizer attributes reference unknown exports: {sorted(missing_attrs)}"
        )
    for symbol in sorted(all_symbols):
        rows = [
            signature_text(
                symbol, exports.get(symbol), definitions, split_arguments, balanced_end
            )
            for exports in (native, wasi)
        ]
        lines.append(f'    ("{symbol}", {rows[0]}, {rows[1]}),')
    lines += ["];"]
    records = [
        "// Generated by scripts/generate-cabi-surface.py; do not edit.",
        "use super::{CFieldKind as FieldKind, CRecord as Record};",
    ]
    for module, (path, rust_name) in sorted(RECORDS.items()):
        source = re.sub(r"(?m)^\s*//[^\n]*", "", (root / path).read_text())
        match = re.search(
            rf"#\[repr\(C\)\](?:\s*#\[[^\]]*\])*\s*(?:pub )?struct {rust_name}(?:<([^>]*)>)?\s*\{{",
            source,
        )
        if not match:
            raise ValueError(f"{path}: cannot find repr(C) record {rust_name}")
        end = balanced_end(source, match.end() - 1, "{", "}")
        fields = []
        field_types = definitions.copy()
        if match[1] and "=" in match[1]:
            for parameter in split_arguments(match[1]):
                name, _, default = parameter.partition("=")
                field_types[name.strip()] = ("alias", default.strip())
        for field in split_arguments(source[match.end() : end]):
            field_match = re.fullmatch(
                r"(?:pub(?:\([^)]*\))?\s+)?(\w+)\s*:\s*(.*)", field, re.S
            )
            if not field_match:
                raise ValueError(f"{path}: cannot describe {rust_name} field {field!r}")
            name, ty = field_match.groups()
            carrier = abi_type(" ".join(ty.split()), field_types, record=True)
            if carrier != "Marker":
                fields.append((name, carrier))
        records += [
            "",
            f"/// Runtime `{rust_name}` record.",
            f"pub mod {module} {{",
            "    use super::{FieldKind, Record};",
            "",
            "    /// Field names and carriers in C declaration order.",
            "    #[rustfmt::skip]",
            f'    pub const RECORD: Record = Record::new("{rust_name}", &[',
        ]
        records += [f'        ("{name}", FieldKind::{kind}),' for name, kind in fields]
        records += ["    ]);", ""]
        records += [
            f"    /// Index of `{name}`.\n    pub const {name.upper()}: u32 = {i};"
            for i, (name, _) in enumerate(fields)
        ]
        records += ["}"]
    records += [
        "",
        "/// All runtime C records available to lowering.",
        "pub const RECORDS: &[Record] = &[",
        *(f"    {name}::RECORD," for name in sorted(RECORDS)),
        "];",
    ]
    return "\n".join(lines) + "\n", "\n".join(records) + "\n"
