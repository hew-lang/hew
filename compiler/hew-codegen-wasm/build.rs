//! Read discriminants from the same runtime the native emitter builds against.
//! The runtime itself requires WASI and cannot be linked into a web page.
use hew_runtime::internal::types::AskError;
use std::fmt::Write;
fn main() {
    let mut out = String::new();
    macro_rules! constants {
        ($module:path, $($key:ident),*) => {{
            use $module as source;
            $(
                let value = source::$key;
                let ty = std::any::type_name_of_val(&value);
                writeln!(out, "pub const {}: {ty} = {value};", stringify!($key)).unwrap();
            )*
        }};
    }

    macro_rules! variants {
        ($module:path, $ty:ident, $($variant:ident),*) => {{
            use $module as source;
            writeln!(out, "#[derive(Clone, Copy, Debug, PartialEq, Eq)]").unwrap();
            writeln!(out, "#[repr(i32)] pub enum {} {{", stringify!($ty)).unwrap();
            $(
                let code = source::$ty::$variant as i32;
                writeln!(out, "{} = {code},", stringify!($variant)).unwrap();
            )*
            out.push_str("}\n");
        }};
    }

    macro_rules! module {
        ($module:ident, $($key:ident),*) => {{
            writeln!(out, "pub mod {} {{", stringify!($module)).unwrap();
            constants!(hew_runtime::$module, $($key),*);
            out.push_str("}\n");
        }};
    }

    module!(
        actor_call_native,
        HEW_ACTOR_CALL_SLOT_BYTES,
        HEW_ACTOR_CALL_SLOT_ALIGN
    );
    module!(cow_envelope, INLINE_PAYLOAD_CAP);
    module!(stream_error, IO_ERROR_KIND_TIMED_OUT);
    module!(
        supervisor,
        STRATEGY_ONE_FOR_ONE,
        STRATEGY_ONE_FOR_ALL,
        STRATEGY_REST_FOR_ONE,
        ROLE_KIND_ACTOR,
        ROLE_KIND_SET,
        ROLE_KIND_SUPERVISOR,
        RESTART_PERMANENT,
        RESTART_TRANSIENT,
        RESTART_TEMPORARY,
        CRASH_ACTION_RESTART,
        CRASH_ACTION_ESCALATE,
        CRASH_ACTION_GIVE_UP
    );
    module!(
        fault,
        HEW_FAULT_CANCELLED,
        HEW_FAULT_DEADLINE,
        HEW_FAULT_REFUSED,
        BOUNDS_VECTOR_INDEX,
        BOUNDS_VECTOR_SWAP,
        BOUNDS_BYTES_INDEX,
        BOUNDS_STRING_INDEX,
        BOUNDS_SLICE,
        BOUNDS_STRING_SLICE,
        BOUNDS_STRING_SLICE_FROM,
        BOUNDS_STRING_RANGE,
        BOUNDS_MAP_INDEX
    );
    out.push_str("pub mod task_scope {pub mod checked {");
    constants!(
        hew_runtime::task_scope::checked,
        HEW_SELECT_POLL_CYCLE,
        HEW_SELECT_POLL_PENDING
    );
    out.push_str("}} pub mod internal { pub mod types {");
    constants!(
        hew_runtime::internal::types,
        HEW_TRAP_ACTOR_SEND_FAILED,
        HEW_TRAP_ACTOR_WAIT_CYCLE,
        HEW_TRAP_DIVIDE_BY_ZERO,
        HEW_TRAP_INDEX_OUT_OF_BOUNDS,
        HEW_TRAP_INTEGER_OVERFLOW,
        HEW_TRAP_SHIFT_OUT_OF_RANGE,
        HEW_TRAP_SIGNED_MIN_DIV_NEG_ONE,
        HEW_TRAP_STACK_OVERFLOW,
        HEW_TRAP_USER_PANIC,
        HEW_TRAP_HEAP_EXCEEDED
    );
    out.push_str("#[derive(Clone,Copy,Debug,PartialEq,Eq)]pub enum AskError {");
    for e in AskError::ALL {
        write!(out, "{e:?}={},", e as i32).unwrap()
    }
    writeln!(
        out,
        "}} impl AskError {{pub const ALL:[Self;{}]=[",
        AskError::ALL.len()
    )
    .unwrap();
    for e in AskError::ALL {
        write!(out, "Self::{e:?},").unwrap()
    }
    out.push_str("];pub fn public_role(self)->Option<ActorErrorRole>{match self{");
    for e in AskError::ALL {
        let role = e
            .public_role()
            .map_or_else(|| "None".into(), |r| format!("Some(ActorErrorRole::{r:?})"));
        write!(out, "Self::{e:?}=>{role},").unwrap()
    }
    out.push_str("}}}");
    variants!(
        hew_runtime::internal::types,
        ActorErrorRole,
        Refused,
        Trapped,
        Dead,
        Restarting,
        Full,
        TimedOut,
        NodeNotRunning,
        RoutingFailed,
        EncodeFailed,
        MessageTooLarge,
        ConnectionDropped,
        Partition
    );
    variants!(
        hew_runtime::internal::types,
        HewOverflowPolicy,
        Block,
        DropNew,
        DropOld,
        Fail,
        Coalesce
    );
    variants!(
        hew_runtime::internal::types,
        CrashKind,
        Crashed,
        HandlerFailed,
        HeapExceeded,
        PartitionDetected,
        StackOverflow,
        TimerOverdue,
        WaitCycle
    );
    out.push_str("}} pub mod monitor {");
    constants!(
        hew_runtime::monitor,
        DOWN_TARGET_LOCAL,
        DOWN_TARGET_REMOTE,
        DOWN_TARGET_ROLE,
        DOWN_TARGET_REMOTE_ROLE
    );
    variants!(
        hew_runtime::monitor,
        DownReason,
        Stopped,
        Terminated,
        Crashed,
        MonitorLost,
        LocalShutdown
    );
    out.push_str("}pub mod coro_state {");
    variants!(
        hew_runtime::coro_state,
        CoroStatus,
        Pending,
        Complete,
        Fault,
        Cancelled,
        Yielded
    );
    out.push_str("}pub mod turn_wait {");
    variants!(
        hew_runtime::turn_wait,
        HewTurnWait,
        Unnamed,
        Reply,
        Stream,
        Io,
        Task
    );
    out.push_str("}pub mod stream {");
    variants!(
        hew_runtime::stream,
        TransportPayload,
        Bytes,
        Message,
        NotFound,
        PermissionDenied,
        AlreadyExists,
        TimedOut,
        Unsupported,
        Cancelled
    );
    out.push_str("}pub mod actor_native {");
    variants!(
        hew_runtime::actor_native,
        HewSubmitStatus,
        Accepted,
        Discarded
    );
    out.push_str("}pub mod envelope {");
    variants!(hew_runtime::envelope, RequestKind, SendDeclared, SendReject);
    use hew_runtime::envelope::RequestKind;
    out.push_str(
        "impl RequestKind {pub fn submission_tag(self, immediate:bool)->u8 {(match self {",
    );
    for kind in [RequestKind::SendDeclared, RequestKind::SendReject] {
        writeln!(
            out,
            "Self::{kind:?} => [{}, {}],",
            kind.submission_tag(false),
            kind.submission_tag(true)
        )
        .unwrap();
    }
    out.push_str("})[immediate as usize]}}} pub mod mailbox_header {");
    use hew_runtime::mailbox_header::HewSysMsg;
    writeln!(
        out,
        "#[repr(i32)] pub enum HewSysMsg {{Exit={}, Down={}}}",
        HewSysMsg::Exit.as_i32(),
        HewSysMsg::Down.as_i32()
    )
    .unwrap();
    out.push_str("impl HewSysMsg {pub fn as_i32(self)->i32 {self as i32}}}");
    // Only the offset of the flags is observed by physical/runtime_calls.
    writeln!(
        out,
        "pub mod tracing {{#[repr(C)]pub struct HewTraceContext {{ prefix:[u8;{}],pub flags:u8}}}}",
        std::mem::offset_of!(hew_runtime::tracing::HewTraceContext, flags)
    )
    .unwrap();
    std::fs::write(
        std::path::PathBuf::from(std::env::var_os("OUT_DIR").unwrap()).join("abi.rs"),
        out,
    )
    .unwrap();
}
