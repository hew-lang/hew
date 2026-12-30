"""
LLDB Python extension for Hew programs.

Provides type summaries for Hew runtime types and convenience commands
for inspecting actor state. Load manually with:

    (lldb) command script import scripts/debug/hew_lldb.py

Or automatically via `hew debug <file.hew>`.
"""

import json

import lldb  # type: ignore[import-untyped]


# ---------------------------------------------------------------------------
# Type Summary Providers
# ---------------------------------------------------------------------------


def _unsigned_member(value, name):
    field = value.GetChildMemberWithName(name)
    result = field.GetValueAsUnsigned()
    if not field.IsValid() or field.GetError().Fail():
        raise ValueError("unavailable member: " + name)
    return result


def hew_string_summary(valobj, _internal_dict):
    """Read the managed UTF-8 allocation described by the compiler."""
    try:
        pointer = valobj.GetValueAsUnsigned()
        if not valobj.IsValid() or valobj.GetError().Fail():
            return "<unavailable Hew string>"
        if pointer == 0:
            return '""'
        header = valobj.Dereference()
        length = _unsigned_member(header, "byte_len")
        address = header.GetChildMemberWithName("data").GetLoadAddress()
        error = lldb.SBError()
        content = (
            valobj.GetProcess().ReadMemory(address, length, error) if length else b""
        )
        if error.Fail():
            return "<unavailable Hew string>"
        return json.dumps(content.decode("utf-8"), ensure_ascii=False)
    except (ValueError, UnicodeError):
        return "<unavailable Hew string>"


def hew_bytes_summary(valobj, _internal_dict):
    """Read only the active region of the canonical bytes triple."""
    try:
        length = _unsigned_member(valobj, "len")
        address = _unsigned_member(valobj, "ptr") + _unsigned_member(valobj, "offset")
        error = lldb.SBError()
        content = (
            valobj.GetProcess().ReadMemory(address, length, error) if length else b""
        )
        if error.Fail():
            return "<unavailable Hew bytes>"
        return "bytes[" + ", ".join(str(byte) for byte in content) + "]"
    except ValueError:
        return "<unavailable Hew bytes>"


def _vec_length(header):
    """The length of a vector, whose null pointer is an empty one."""
    return _unsigned_member(header, "len") if header.GetValueAsUnsigned() else 0


def _vec_element(header, index):
    data = header.GetChildMemberWithName("ptr")
    element = data.GetType().GetPointeeType()
    address = data.GetValueAsUnsigned() + index * element.GetByteSize()
    return data.CreateValueFromAddress(f"[{index}]", address, element)


def _inline(value):
    """One value on one line, or `{...}` for one that needs several."""
    return value.GetSummary() or value.GetValue() or "{...}"


# LLDB does not expand a pointer's children by itself, so the summary shows
# the first elements.
VEC_SUMMARY_ELEMENTS = 16


def hew_vec_summary(valobj, _internal_dict):
    """Show a vector's length and first elements."""
    try:
        header = valobj.GetNonSyntheticValue()
        length = _vec_length(header)
    except ValueError:
        return "<unavailable Hew Vec>"
    shown = [
        _inline(_vec_element(header, index))
        for index in range(min(length, VEC_SUMMARY_ELEMENTS))
    ]
    if length > len(shown):
        shown.append("...")
    return f"Vec({length}) {{{', '.join(shown)}}}"


class HewVecChildren:
    """Present a vector's elements in place of its header."""

    def __init__(self, valobj, _internal_dict):
        self.valobj = valobj
        self.update()

    def update(self):
        try:
            self.length = _vec_length(self.valobj)
        except ValueError:
            self.length = 0
        return False

    def has_children(self):
        return self.length > 0

    def num_children(self):
        return self.length

    def get_child_index(self, name):
        return int(name.strip("[]"))

    def get_child_at_index(self, index):
        if not 0 <= index < self.length:
            return None
        return _vec_element(self.valobj, index)


# ---------------------------------------------------------------------------
# Custom LLDB Commands
# ---------------------------------------------------------------------------


def hew_actors_command(debugger, command, result, _internal_dict):
    """List active Hew actors.

    Usage: hew-actors

    Reads the runtime's global actor count (if debug symbols are available).
    """
    target = debugger.GetSelectedTarget()
    if not target:
        result.AppendMessage("No target selected.")
        return

    # Try to evaluate the global actor count symbol
    sym_contexts = target.FindSymbols("hew_runtime_actor_count")
    if sym_contexts.GetSize() > 0:
        # Read the value from memory
        sym = sym_contexts.GetContextAtIndex(0).GetSymbol()
        addr = sym.GetStartAddress().GetLoadAddress(target)
        process = target.GetProcess()
        if process and addr != lldb.LLDB_INVALID_ADDRESS:
            error = lldb.SBError()
            # Actor count is typically a u64/usize
            ptr_size = target.GetAddressByteSize()
            count = process.ReadUnsignedFromMemory(addr, ptr_size, error)
            if error.Success():
                result.AppendMessage(f"Active actors: {count}")
                return
            else:
                result.AppendMessage(f"Could not read actor count: {error}")
                return

    result.AppendMessage("Actor introspection requires runtime debug symbols.")
    result.AppendMessage("The runtime was likely built in release mode.")
    result.AppendMessage("")
    result.AppendMessage("Tip: You can still debug your Hew program:")
    result.AppendMessage(
        "  - Set breakpoints on your functions: (lldb) break set -n main"
    )
    result.AppendMessage(
        "  - Break on actor dispatch: (lldb) break set -n hew_actor_send"
    )
    result.AppendMessage(
        "  - Break on actor creation: (lldb) break set -n hew_actor_spawn"
    )


def hew_break_receive_command(debugger, command, result, internal_dict):
    """Set a breakpoint on a Hew receive handler.

    Usage: hew-break-receive <actor_name> [method_name]
    """
    args = command.strip().split()
    if len(args) not in (1, 2):
        result.AppendMessage("Usage: hew-break-receive <actor_name> [method_name]")
        return
    if len(args) == 2:
        hew_break_command(debugger, ".".join(args), result, internal_dict)
        return

    target = debugger.GetSelectedTarget()
    if not target:
        result.AppendMessage("No target selected.")
        return

    actor = args[0]
    bp = target.BreakpointCreateByName(f"{actor}_dispatch")
    if bp.GetNumLocations():
        result.AppendMessage(f"Breakpoint set on {actor}_dispatch")
    else:
        target.BreakpointDelete(bp.GetID())
        result.AppendMessage(
            f"No named dispatch function for '{actor}'. "
            f"Try hew-break-receive {actor} <method_name>."
        )


def hew_break_command(debugger, command, result, _internal_dict):
    """Set a breakpoint by the Hew source name recorded in debug information.

    Usage: hew-break <name>  |  hew-break <TypeName>.<method>
    """
    name = command.strip()
    if not name:
        result.AppendMessage(
            "Usage: hew-break <name>  |  hew-break <TypeName>.<method>"
        )
        return

    target = debugger.GetSelectedTarget()
    if not target:
        result.AppendMessage("No target selected.")
        return

    # A dotted DWARF name identifies an imported function, method or
    # closure directly. Keep common names like "accept" out of system libraries.
    bp = target.BreakpointCreateByName(name, target.GetExecutable().GetFilename())

    n_locs = bp.GetNumLocations()
    if n_locs > 0:
        result.AppendMessage(f"Breakpoint {bp.GetID()}: {n_locs} location(s).")
        for i in range(n_locs):
            loc = bp.GetLocationAtIndex(i)
            addr = loc.GetAddress()
            line_entry = addr.GetLineEntry()
            if line_entry.IsValid():
                file_spec = line_entry.GetFileSpec()
                result.AppendMessage(
                    f"  where = {file_spec.GetFilename()}:{line_entry.GetLine()}"
                )
    else:
        target.BreakpointDelete(bp.GetID())
        result.AppendMessage(f"hew-break: no locations found for '{name}'.")
        if "." in name:
            result.AppendMessage(
                "Tip: check that the type and method names match the Hew source."
            )
        else:
            result.AppendMessage(
                "Tip: try 'image lookup -r -n <name>' to inspect symbols."
            )


def hew_bt_command(debugger, command, result, _internal_dict):
    """Show a Hew-focused backtrace, filtering out runtime internals.

    Usage: hew-bt
    """
    target = debugger.GetSelectedTarget()
    if not target:
        result.AppendMessage("No target selected.")
        return

    process = target.GetProcess()
    if not process:
        result.AppendMessage("No process running.")
        return

    thread = process.GetSelectedThread()
    if not thread:
        result.AppendMessage("No thread selected.")
        return

    skip_patterns = [
        "hew_runtime_",
        "__pthread",
        "__libc",
        "std::rt::",
        "core::ops::",
        "tokio::",
        "__GI_",
        "_start",
        "__libc_start",
    ]

    idx = 0
    for i in range(thread.GetNumFrames()):
        frame = thread.GetFrameAtIndex(i)
        name = frame.GetFunctionName() or "<unknown>"

        if any(skip in name for skip in skip_patterns):
            continue

        line_entry = frame.GetLineEntry()
        loc = ""
        if line_entry.IsValid():
            file_spec = line_entry.GetFileSpec()
            if file_spec.IsValid():
                loc = f" at {file_spec.GetFilename()}:{line_entry.GetLine()}"

        result.AppendMessage(f"  #{idx} {name}{loc}")
        idx += 1

    if idx == 0:
        result.AppendMessage("  (no user frames found -- try 'bt' for full backtrace)")


# ---------------------------------------------------------------------------
# Registration
# ---------------------------------------------------------------------------


def __lldb_init_module(debugger, _internal_dict):
    """Called by LLDB when this script is imported."""
    # Type summaries
    debugger.HandleCommand(
        'type summary add -v -F hew_lldb.hew_string_summary "hew_string *"'
    )
    debugger.HandleCommand('type summary add -F hew_lldb.hew_bytes_summary "bytes"')
    vec = '-x "^Vec<.*>\\.Header \\*$"'
    debugger.HandleCommand(f"type summary add -F hew_lldb.hew_vec_summary {vec}")
    debugger.HandleCommand(f"type synthetic add -l hew_lldb.HewVecChildren {vec}")

    # Custom commands
    debugger.HandleCommand(
        "command script add -f hew_lldb.hew_actors_command hew-actors"
    )
    debugger.HandleCommand(
        "command script add -f hew_lldb.hew_break_receive_command hew-break-receive"
    )
    debugger.HandleCommand("command script add -f hew_lldb.hew_bt_command hew-bt")
    debugger.HandleCommand("command script add -f hew_lldb.hew_break_command hew-break")

    print(
        "Hew LLDB extensions loaded. "
        "Commands: hew-actors, hew-break, hew-break-receive, hew-bt"
    )
