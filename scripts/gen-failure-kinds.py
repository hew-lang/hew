#!/usr/bin/env python3
"""Generate the runtime's failure-kind list.

This table is the one source for every failure kind the runtime reports: the
trap codes codegen stamps, the names in `hew: failure:` lines, the `trap_kind`
label values of `actors_crashes_total` and the supervisor give-up counter. Edit
the table here, then run this script; `--check` fails when the generated file
is stale.

    python3 scripts/gen-failure-kinds.py          # rewrite the generated files
    python3 scripts/gen-failure-kinds.py --write  # rewrite the generated files
    python3 scripts/gen-failure-kinds.py --check  # verify they are current
"""

import pathlib
import sys

ROOT = pathlib.Path(__file__).resolve().parent.parent
OUTPUT = ROOT / "hew-runtime" / "src" / "failure_kinds.rs"
FAILURE_SOURCE = ROOT / "std" / "failure.hew"
VM_OUTPUT = (
    ROOT
    / "hew-sandbox-vm"
    / "src"
    / "interpreter"
    / "v1"
    / "failure-limits.generated.ts"
)
INTERNAL_TYPES_SOURCE = ROOT / "hew-runtime" / "src" / "internal" / "types.rs"
FAILURE_TEXT_LIMIT = 4096
FAILURE_TRUNCATED_SUFFIX = " [truncated]"
# Bytes a `#[max_heap(N)]` account admits beyond `N` while a fault's cleanup
# runs: a formatted line of about 256 bytes, its pieces and a small collection.
CLEANUP_RESERVE_BYTES = 512
TRAP_BEGIN = "// BEGIN GENERATED TRAP KINDS\n"
TRAP_END = "// END GENERATED TRAP KINDS\n"
CRASH_KIND_BEGIN = "// BEGIN GENERATED CRASH KIND\n"
CRASH_KIND_END = "// END GENERATED CRASH KIND\n"
EXIT_REASON_BEGIN = "// BEGIN GENERATED EXIT REASON\n"
EXIT_REASON_END = "// END GENERATED EXIT REASON\n"

# Single ordered source for CrashKind across std/failure.hew,
# hew-runtime/src/internal/types.rs, and hew-sandbox-vm.
# Declaration order defines the ABI discriminant (0..N-1).
# (hew_name, rust_name, ts_role, hew_doc_lines, rust_doc)
CRASH_KINDS = [
    (
        "Fault",
        "Crashed",
        "CrashKindFault",
        (
            "Generic crash from `panic(...)`, `hew_panic()`, or an",
            "unclassified trap (SEGV / BUS / FPE / ILL / TRAP).",
        ),
        "Generic crash from `panic(...)`, `hew_panic()`, or an unclassified trap.",
    ),
    (
        "HeapExceeded",
        "HeapExceeded",
        "CrashKindHeapExceeded",
        ("The actor's owned managed values exceeded its byte budget.",),
        "Per-actor `#[max_heap]` owned-value budget exceeded.",
    ),
    (
        "PartitionDetected",
        "PartitionDetected",
        "CrashKindPartitionDetected",
        (
            "A remote link's peer was ruled unreachable: declared dead, gone, or",
            "restarted (see `LinkPartition`).",
        ),
        "A remote link's peer was ruled unreachable (dead, left, or restarted).",
    ),
    (
        "HandlerFailed",
        "HandlerFailed",
        "CrashKindHandlerFailed",
        ("A mailbox handler returned a declared error without a waiting caller.",),
        "A mailbox handler returned a declared error without a waiting caller.",
    ),
    (
        "TimerOverdue",
        "TimerOverdue",
        "CrashKindTimerOverdue",
        ("An actor-owned timer was discarded or missed its handler-start deadline.",),
        "An actor-owned timer missed its handler-start deadline.",
    ),
    (
        "StackOverflow",
        "StackOverflow",
        "CrashKindStackOverflow",
        ("A call exhausted the actor's stack.",),
        "A call exhausted the actor's stack.",
    ),
    (
        "WaitCycle",
        "WaitCycle",
        "CrashKindWaitCycle",
        ("A turn's wait closed a cycle of actor waits that can never finish.",),
        "A turn's wait closed a cycle of actor waits.",
    ),
]

# Map public CrashKind enum variant name -> runtime CrashKind Rust variant and TS role.
CRASH_KIND_CLASSES = {
    hew_name: (rust_name, ts_role)
    for hew_name, rust_name, ts_role, _hew_doc, _rust_doc in CRASH_KINDS
}

# (code, constant suffix, kind name, public CrashKind variant, one-line meaning)
KINDS = [
    (
        200,
        "HEAP_EXCEEDED",
        "HeapExceeded",
        "HeapExceeded",
        "An actor exceeded its `#[max_heap]` owned-value budget.",
    ),
    (
        201,
        "INTEGER_OVERFLOW",
        "IntegerOverflow",
        "Fault",
        "Checked integer arithmetic overflowed.",
    ),
    (
        202,
        "DIVIDE_BY_ZERO",
        "DivideByZero",
        "Fault",
        "`/` or `%` with a zero divisor.",
    ),
    (
        203,
        "SIGNED_MIN_DIV_NEG_ONE",
        "SignedMinDivNegOne",
        "Fault",
        "Signed `MIN / -1`, which is not representable.",
    ),
    (
        204,
        "SHIFT_OUT_OF_RANGE",
        "ShiftOutOfRange",
        "Fault",
        "A shift count outside `[0, width)`.",
    ),
    (
        205,
        "INDEX_OUT_OF_BOUNDS",
        "IndexOutOfBounds",
        "Fault",
        "An index or range outside its sequence.",
    ),
    (
        206,
        "ACTOR_SEND_FAILED",
        "ActorSendFailed",
        "Fault",
        "A send to an actor that cannot accept it.",
    ),
    (
        207,
        "MACHINE_DISPATCH_UNREACHABLE",
        "MachineDispatchUnreachable",
        "Fault",
        "A machine step reached a state and event pair with no transition.",
    ),
    (
        208,
        "EXHAUSTIVENESS_FALLTHROUGH",
        "ExhaustivenessFallthrough",
        "Fault",
        "A `match` dispatch fell through every arm.",
    ),
    (
        209,
        "MODULE_INIT_REGEX_FAILED",
        "ModuleInitRegexFailed",
        "Fault",
        "A synthesized helper hit a compiler-invariant violation.",
    ),
    (
        210,
        "WIRE_DECODE_FAILED",
        "WireDecodeFailed",
        "Fault",
        "Bytes that are not a valid wire encoding of the type.",
    ),
    (
        211,
        "JOIN_BRANCH_FAILED",
        "JoinBranchFailed",
        "Fault",
        "A `join` branch resolved without a value.",
    ),
    (
        212,
        "USER_PANIC",
        "UserPanic",
        "Fault",
        "An explicit `panic`, `assert` or `expect`.",
    ),
    (
        213,
        "ACTOR_UNHANDLED_FAILURE",
        "ActorUnhandledFailure",
        "HandlerFailed",
        "A `fails` handler's error had no caller to receive it.",
    ),
    (
        214,
        "ACTOR_TIMER_OVERDUE",
        "ActorTimerOverdue",
        "TimerOverdue",
        "An actor-owned request missed its handler-start deadline.",
    ),
    (
        215,
        "STACK_OVERFLOW",
        "StackOverflow",
        "StackOverflow",
        "A call exhausted its stack, or a thread hit its stack guard.",
    ),
    (
        216,
        "FAILED",
        "Failed",
        "Fault",
        "A `fails` error escaped the program entry.",
    ),
    (
        217,
        "ACTOR_WAIT_CYCLE",
        "ActorWaitCycle",
        "WaitCycle",
        "A turn's wait closed a cycle of actor waits that can never finish.",
    ),
    (
        218,
        "METADATA_LIMIT",
        "MetadataLimit",
        "Fault",
        "A `with` binding exceeded the metadata entry or encoded value limit.",
    ),
]

# Kinds a crash can carry that have no trap code of their own.
UNCODED_KINDS = [
    ("Signal", "A hardware signal the runtime does not classify further."),
    ("UnknownFault", "A code that names no failure kind."),
    ("Cancelled", "Cooperative cancellation reported as a failure."),
    ("Deadline", "A deadline that elapsed and was reported as a failure."),
]

# Metrics derived from the kind list.
CRASH_SERIES = "actors_crashes_total"
CRASH_LABEL_KEYS = ["trap_kind", "actor_type"]
GIVEUP_SERIES = "supervisor_giveups_total"


def render() -> str:
    out = []
    w = out.append
    w(
        "// @generated by scripts/gen-failure-kinds.py; edit the table there, not this file.\n"
    )
    w("//! The failure kinds the runtime reports, and the metrics derived from them.\n")
    w("\n")
    w("use std::ffi::CStr;\n")
    w("\n")
    w("/// Maximum UTF-8 bytes retained for failure messages and source text.\n")
    w(f"pub const FAILURE_TEXT_LIMIT: usize = {FAILURE_TEXT_LIMIT};\n")
    w("/// Suffix included inside the maximum when a message is truncated.\n")
    w(f'pub const FAILURE_TRUNCATED_SUFFIX: &str = "{FAILURE_TRUNCATED_SUFFIX}";\n')
    w("/// Bytes a `#[max_heap(N)]` account admits beyond `N` during fault cleanup.\n")
    w(f"pub const CLEANUP_RESERVE_BYTES: u64 = {CLEANUP_RESERVE_BYTES};\n\n")
    for code, suffix, _name, _crash_kind, doc in KINDS:
        w(f"/// {doc}\n")
        w(f"pub const HEW_TRAP_{suffix}: i32 = {code};\n")
    w("\n")
    w("/// Every coded failure kind: `(code, name)`, in code order.\n")
    w("pub const FAILURE_KINDS: &[(i32, &str)] = &[\n")
    for code, _suffix, name, _crash_kind, _doc in KINDS:
        w(f'    ({code}, "{name}"),\n')
    w("];\n\n")
    w("/// Declaration-order tag of a public `TrapKind`, when known.\n")
    w(
        "#[must_use]\npub const fn trap_kind_tag(code: i32) -> Option<u32> {\n    match code {\n"
    )
    for tag, (code, _suffix, _name, _crash_kind, _doc) in enumerate(KINDS):
        w(f"        {code} => Some({tag}),\n")
    w("        _ => None,\n    }\n}\n\n")
    for name, doc in UNCODED_KINDS:
        w(f"/// {doc}\n")
        w(f'pub const KIND_{name.upper()}: &str = "{name}";\n')
    w("\n")
    w("/// The NUL-terminated name of a coded failure kind, readable from a core.\n")
    w("#[must_use]\n")
    w("pub const fn kind_cstr(code: i32) -> Option<&'static CStr> {\n")
    w("    match code {\n")
    for code, _suffix, name, _crash_kind, _doc in KINDS:
        w(f'        {code} => Some(c"{name}"),\n')
    w("        _ => None,\n")
    w("    }\n")
    w("}\n\n")
    for name, _doc in UNCODED_KINDS:
        w(f"/// NUL-terminated [`KIND_{name.upper()}`].\n")
        w(f'pub const KIND_{name.upper()}_CSTR: &CStr = c"{name}";\n')
    w("\n")
    w("/// Every value the `trap_kind` label of the crash counter can take.\n")
    w("pub const TRAP_KIND_LABEL_VALUES: &[&str] = &[\n")
    for _code, _suffix, name, _crash_kind, _doc in KINDS:
        w(f'    "{name}",\n')
    for name, _doc in UNCODED_KINDS:
        w(f'    "{name}",\n')
    w("];\n\n")
    w("/// Prometheus series counting actor crashes by kind and actor type.\n")
    w(f'pub const CRASH_SERIES: &str = "{CRASH_SERIES}";\n')
    w("/// Label keys of [`CRASH_SERIES`], in rendering order.\n")
    keys = ", ".join(f'"{key}"' for key in CRASH_LABEL_KEYS)
    w(f"pub const CRASH_LABEL_KEYS: [&str; {len(CRASH_LABEL_KEYS)}] = [{keys}];\n")
    w("/// Prometheus series counting supervisors that gave up on a child.\n")
    w(f'pub const GIVEUP_SERIES: &str = "{GIVEUP_SERIES}";\n')
    return "".join(out)


def render_vm_limits() -> str:
    out = [
        "// Generated by scripts/gen-failure-kinds.py; do not edit.\n",
        f"export const FAILURE_TEXT_LIMIT = {FAILURE_TEXT_LIMIT};\n",
        f'export const FAILURE_TRUNCATED_SUFFIX = "{FAILURE_TRUNCATED_SUFFIX}";\n',
        f"export const CLEANUP_RESERVE_BYTES = {CLEANUP_RESERVE_BYTES}n;\n",
        "\n",
        "export const HEW_TRAP_CODES = {\n",
    ]
    for code, _suffix, name, _crash_kind, _doc in KINDS:
        out.append(f"  {name}: {code},\n")
    out.append("} as const;\n")
    out.append("\n")
    out.append("export type HewTrapKindName = keyof typeof HEW_TRAP_CODES;\n")
    out.append("export type HewTrapCode = (typeof HEW_TRAP_CODES)[HewTrapKindName];\n")
    out.append("\n")
    out.append("export type HewCrashKindRole =\n")
    for _, ts_role in CRASH_KIND_CLASSES.values():
        out.append(f'  | "{ts_role}"\n')
    out[-1] = out[-1][:-1] + ";\n"
    out.append("\n")
    out.append("export interface HewFailureKindMeta {\n")
    out.append("  readonly name: HewTrapKindName;\n")
    out.append("  readonly crashKind: HewCrashKindRole;\n")
    out.append("  readonly trapTag: number;\n")
    out.append("}\n")
    out.append("\n")
    out.append(
        "export const HEW_FAILURE_KIND_BY_CODE: Readonly<\n"
        "  Record<number, HewFailureKindMeta>\n"
        "> = {\n"
    )
    for tag, (code, _suffix, name, crash_kind, _doc) in enumerate(KINDS):
        _, ts_role = CRASH_KIND_CLASSES[crash_kind]
        out.append(f"  {code}: {{\n")
        out.append(f'    name: "{name}",\n')
        out.append(f'    crashKind: "{ts_role}",\n')
        out.append(f"    trapTag: {tag},\n")
        out.append("  },\n")
    out.append("};\n")
    return "".join(out)


def render_failure_source(source: str) -> str:
    before, rest = source.split(TRAP_BEGIN, 1)
    _, after = rest.split(TRAP_END, 1)
    variants = "".join(f"    /// {doc}\n    {name};\n" for _, _, name, _, doc in KINDS)
    rendered = (
        before
        + TRAP_BEGIN
        + "/// A known runtime failure.\n#[open]\npub enum TrapKind {\n"
        + variants
        + "}\n"
        + TRAP_END
        + after
    )
    ck_before, ck_rest = rendered.split(CRASH_KIND_BEGIN, 1)
    _, ck_after = ck_rest.split(CRASH_KIND_END, 1)
    ck_out = [
        "/// Class of an actor crash, observed by crash and link hooks.\n",
        "///\n",
        "/// These variants are the crash classes exposed at the link boundary; more\n",
        "/// detailed runtime reasons remain private to the crashed actor and supervisor.\n",
        "#[open]\npub enum CrashKind {\n",
    ]
    for hew_name, _rust_name, _ts_role, hew_doc_lines, _rust_doc in CRASH_KINDS:
        for line in hew_doc_lines:
            ck_out.append(f"    /// {line}\n")
        ck_out.append(f"    {hew_name};\n")
    ck_out.append("}\n")
    return ck_before + CRASH_KIND_BEGIN + "".join(ck_out) + CRASH_KIND_END + ck_after


def render_internal_types_source(source: str) -> str:
    before, rest = source.split(EXIT_REASON_BEGIN, 1)
    _, after = rest.split(EXIT_REASON_END, 1)
    out = [
        "/// Named exit reason for a crashed actor.\n",
        "///\n",
        "/// Interprets the i32 `error_code` stored on a `HewActor` after a crash.\n",
        "/// Callers can use `ExitReason::from_error_code(hew_actor_get_error(actor))`\n",
        "/// to get a named reason.\n",
        "#[derive(Debug, Clone, Copy, PartialEq, Eq)]\n",
        "pub enum ExitReason {\n",
    ]
    for code, _suffix, name, _crash_kind, doc in KINDS:
        out.append(f"    /// {doc} (error code {code}).\n")
        out.append(f"    {name},\n")
    out.extend(
        [
            "    /// Actor crashed with a hardware signal or via `hew_panic`. The raw\n",
            "    /// signal number is preserved.\n",
            "    Signal(i32),\n",
            "    /// Actor stopped normally (`error_code` == 0).\n",
            "    Normal,\n",
            "}\n\n",
            "impl ExitReason {\n",
            "    /// Return the canonical slug name for this exit reason.\n",
            "    ///\n",
            "    /// Stable string identifiers consumed by the profiler/observe event\n",
            '    /// surface (`/api/crashes` JSON `trap_kind` field). The "Signal" variant\n',
            "    /// collapses every OS-signal exit into a single bucket; downstream\n",
            "    /// consumers can still inspect the raw `signal` field for the signal\n",
            '    /// number. "Normal" appears when an actor stops cleanly (no trap).\n',
            "    #[must_use]\n",
            "    pub const fn trap_kind_name(self) -> &'static str {\n",
            "        match self {\n",
        ]
    )
    for _code, _suffix, name, _crash_kind, _doc in KINDS:
        out.append(f'            ExitReason::{name} => "{name}",\n')
    out.extend(
        [
            '            ExitReason::Signal(_) => "Signal",\n',
            '            ExitReason::Normal => "Normal",\n',
            "        }\n",
            "    }\n\n",
            "    /// Convert a raw `error_code` from `hew_actor_get_error` into a named\n",
            "    /// `ExitReason`.\n",
            "    #[must_use]\n",
            "    pub const fn from_error_code(code: i32) -> Self {\n",
            "        match code {\n",
            "            0 => ExitReason::Normal,\n",
        ]
    )
    for _code, suffix, name, _crash_kind, _doc in KINDS:
        out.append(f"            HEW_TRAP_{suffix} => ExitReason::{name},\n")
    out.extend(
        [
            "            sig => ExitReason::Signal(sig),\n",
            "        }\n",
            "    }\n\n",
            "    /// Project this runtime `ExitReason` into the link-cascade `CrashKind`\n",
            "    /// surfaced to a linked actor.\n",
            "    ///\n",
            "    /// This match is intentionally exhaustive without a wildcard so adding an\n",
            "    /// `ExitReason` variant forces a deliberate `CrashKind` classification.\n",
            "    /// Remote observation loss carries `CrashKind::PartitionDetected` directly;\n",
            "    /// it has no actor-local `ExitReason` projection.\n",
            "    #[must_use]\n",
            "    pub const fn to_crash_kind(self) -> CrashKind {\n",
            "        match self {\n",
        ]
    )
    distinct = [
        (name, CRASH_KIND_CLASSES[crash_kind][0])
        for _code, _suffix, name, crash_kind, _doc in KINDS
        if crash_kind != "Fault"
    ]
    crashed = [
        name
        for _code, _suffix, name, crash_kind, _doc in KINDS
        if crash_kind == "Fault"
    ]
    for name, rust_ck in distinct:
        out.append(f"            ExitReason::{name} => CrashKind::{rust_ck},\n")
    first, *rest_crashed = crashed
    out.append(f"            ExitReason::{first}\n")
    for name in rest_crashed:
        out.append(f"            | ExitReason::{name}\n")
    out.extend(
        [
            "            | ExitReason::Signal(_)\n",
            "            | ExitReason::Normal => CrashKind::Crashed,\n",
            "        }\n",
            "    }\n",
            "}\n",
        ]
    )
    rendered = before + EXIT_REASON_BEGIN + "".join(out) + EXIT_REASON_END + after
    ck_before, ck_rest = rendered.split(CRASH_KIND_BEGIN, 1)
    _, ck_after = ck_rest.split(CRASH_KIND_END, 1)
    disc_list = ", ".join(
        f"`{hew_name} = {idx}`" for idx, (hew_name, *_rest) in enumerate(CRASH_KINDS)
    )
    ck_out = [
        "/// Class of a crash propagated to a linked actor — the runtime mirror of\n",
        "/// `std/failure.hew::CrashKind`.\n",
        "///\n",
        "/// The discriminants match the std enum's DECLARATION ORDER (the tagged-union\n",
        f"/// tag a Hew `CrashKind` value carries): {disc_list}.\n",
        "/// M-7 delivers this tag in a typed `CrashNotification { target, kind }` to a\n",
        "/// linked actor's exit hook; the `as i32` tag is the wire value.\n",
        "///\n",
        "/// Generated by `scripts/gen-failure-kinds.py`; edit `CRASH_KINDS` there.\n",
        "#[repr(i32)]\n",
        "#[derive(Debug, Clone, Copy, PartialEq, Eq)]\n",
        "pub enum CrashKind {\n",
    ]
    for idx, (_hew_name, rust_name, _ts_role, _hew_doc, rust_doc) in enumerate(
        CRASH_KINDS
    ):
        ck_out.append(f"    /// {rust_doc}\n")
        ck_out.append(f"    {rust_name} = {idx},\n")
    ck_out.append("}\n")
    return ck_before + CRASH_KIND_BEGIN + "".join(ck_out) + CRASH_KIND_END + ck_after


def main() -> int:
    text = render()
    source = FAILURE_SOURCE.read_text(encoding="utf-8")
    failure_text = render_failure_source(source)
    internal_types = INTERNAL_TYPES_SOURCE.read_text(encoding="utf-8")
    internal_types_text = render_internal_types_source(internal_types)
    if "--check" in sys.argv[1:]:
        current = OUTPUT.read_text(encoding="utf-8") if OUTPUT.exists() else ""
        if current != text:
            print(
                f"{OUTPUT.relative_to(ROOT)} is stale; run scripts/gen-failure-kinds.py",
                file=sys.stderr,
            )
            return 1
        if (
            not VM_OUTPUT.exists()
            or VM_OUTPUT.read_text(encoding="utf-8") != render_vm_limits()
        ):
            print(
                f"{VM_OUTPUT.relative_to(ROOT)} is stale; run scripts/gen-failure-kinds.py",
                file=sys.stderr,
            )
            return 1
        if source != failure_text:
            print(
                f"{FAILURE_SOURCE.relative_to(ROOT)} is stale; run scripts/gen-failure-kinds.py",
                file=sys.stderr,
            )
            return 1
        if internal_types != internal_types_text:
            print(
                f"{INTERNAL_TYPES_SOURCE.relative_to(ROOT)} is stale; run scripts/gen-failure-kinds.py",
                file=sys.stderr,
            )
            return 1
        return 0
    OUTPUT.write_text(text, encoding="utf-8")
    VM_OUTPUT.write_text(render_vm_limits(), encoding="utf-8")
    FAILURE_SOURCE.write_text(failure_text, encoding="utf-8")
    INTERNAL_TYPES_SOURCE.write_text(internal_types_text, encoding="utf-8")
    return 0


if __name__ == "__main__":
    sys.exit(main())
