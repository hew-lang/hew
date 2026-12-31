"""
LLDB Python extension for Hew programs.

Provides type summaries for Hew runtime types and convenience commands
for inspecting actor state. Load manually with:

    (lldb) command script import scripts/debug/hew_lldb.py

Or automatically via `hew debug <file.hew>`.
"""

import json
import re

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


def _fields(value):
    return [value.GetChildAtIndex(index) for index in range(value.GetNumChildren())]


def _inline(value, depth=1):
    """One value on one line, with a record's fields down to `depth`."""
    if _is_enum(value.GetType()):
        fields = [
            _inline(field, depth)
            if re.fullmatch(r"_\d+", field.GetName())
            else f"{field.GetName()} = {_inline(field, depth)}"
            for field in _fields(value)
        ]
        return value.GetSummary() + (f"({', '.join(fields)})" if fields else "")
    text = value.GetSummary() or value.GetValue()
    if text or depth == 0:
        return text or "{...}"
    fields = [
        f"{field.GetName()} = {_inline(field, depth - 1)}" for field in _fields(value)
    ]
    return f"{{{', '.join(fields)}}}"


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


def _is_enum(value_type):
    """Whether the type is an enum that the Hew compiler described."""
    value_type = value_type.GetCanonicalType()
    return (
        value_type.GetNumberOfFields() == 2
        and value_type.GetFieldAtIndex(0).GetName() == "tag"
        and value_type.GetFieldAtIndex(1).GetName() == "payload"
        and value_type.GetFieldAtIndex(0).GetType().GetName().endswith(".Tag")
    )


def is_enum(value_type, _internal_dict):
    # A formatter for a type also applies to pointers to it.
    return not value_type.IsPointerType() and _is_enum(value_type)


def hew_enum_summary(valobj, _internal_dict):
    tag = valobj.GetNonSyntheticValue().GetChildMemberWithName("tag").GetValue()
    return tag or "<unavailable Hew enum>"


class HewEnumChildren:
    """Present the fields of the variant an enum holds."""

    def __init__(self, valobj, _internal_dict):
        self.valobj = valobj
        self.update()

    def update(self):
        tag = self.valobj.GetChildMemberWithName("tag").GetValue()
        payload = self.valobj.GetChildMemberWithName("payload")
        self.variant = payload.GetChildMemberWithName(tag) if tag else None
        return False

    def has_children(self):
        return self.num_children() > 0

    def num_children(self):
        return self.variant.GetNumChildren() if self.variant else 0

    def get_child_index(self, name):
        return self.variant.GetIndexOfChildWithName(name) if self.variant else -1

    def get_child_at_index(self, index):
        return self.variant.GetChildAtIndex(index) if self.variant else None


def _table_entries(header, limit):
    """The occupied entries of a map or set, in slot order."""
    if not _vec_length(header):
        return []
    entries = header.GetChildMemberWithName("entries")
    element = entries.GetType().GetPointeeType()
    found = []
    for slot in range(_unsigned_member(header, "cap")):
        if len(found) == limit:
            break
        entry = entries.CreateValueFromAddress(
            f"[{slot}]",
            entries.GetValueAsUnsigned() + slot * element.GetByteSize(),
            element,
        )
        if entry.GetChildMemberWithName("state").GetValue() == "OCCUPIED":
            found.append(entry)
    return found


def _is_map(header):
    return header.GetType().GetCanonicalType().GetName().startswith("HashMap<")


def hew_table_summary(valobj, _internal_dict):
    """Show a map's or set's length and first entries."""
    header = valobj.GetNonSyntheticValue()
    name = "HashMap" if _is_map(header) else "HashSet"
    try:
        length = _vec_length(header)
        entries = _table_entries(header, min(length, VEC_SUMMARY_ELEMENTS))
    except ValueError:
        return f"<unavailable Hew {name}>"
    shown = []
    for entry in entries:
        text = _inline(entry.GetChildMemberWithName("key"))
        if name == "HashMap":
            text += ": " + _inline(entry.GetChildMemberWithName("value"))
        shown.append(text)
    if length > len(shown):
        shown.append("...")
    return f"{name}({length}) {{{', '.join(shown)}}}"


class HewTableChildren:
    """Present a map's values by key, or a set's elements by position."""

    def __init__(self, valobj, _internal_dict):
        self.valobj = valobj
        self.update()

    def update(self):
        try:
            self.entries = _table_entries(self.valobj, _vec_length(self.valobj))
        except ValueError:
            self.entries = []
        return False

    def has_children(self):
        return bool(self.entries)

    def num_children(self):
        return len(self.entries)

    def get_child_index(self, name):
        for index in range(len(self.entries)):
            if self.get_child_at_index(index).GetName() == name:
                return index
        return -1

    def get_child_at_index(self, index):
        if not 0 <= index < len(self.entries):
            return None
        entry = self.entries[index]
        key = entry.GetChildMemberWithName("key")
        is_map = _is_map(self.valobj)
        name = f"[{_inline(key) if is_map else index}]"
        shown = entry.GetChildMemberWithName("value") if is_map else key
        return self.valobj.CreateValueFromAddress(
            name, shown.GetLoadAddress(), shown.GetType()
        )


def hew_function_summary(valobj, _internal_dict):
    """Show a function value as its type and the captures it holds."""
    environment = valobj.GetChildMemberWithName("env").GetValueAsUnsigned()
    name = valobj.GetType().GetCanonicalType().GetName()
    return f"{name} @ {environment:#x}" if environment else name


NANOSECONDS = {"h": 3_600_000_000_000, "m": 60_000_000_000, "s": 1_000_000_000}
NANOSECONDS |= {"ms": 1_000_000, "us": 1_000, "ns": 1}

# The Hew names of the types that an integer holds. Any other name over an
# integer is an actor's, whose handle it is.
INTEGERS = {
    *(f"{sign}{width}" for sign in "iu" for width in (8, 16, 32, 64, "size")),
    *("duration", "instant", "bool", "char"),
}


def hew_duration_summary(valobj, _internal_dict):
    """The value in the largest unit that needs no more than three decimals."""
    nanoseconds = valobj.GetValueAsSigned()
    size = abs(nanoseconds)
    for unit, scale in NANOSECONDS.items():
        if size >= scale and size * 1000 % scale == 0:
            return f"{nanoseconds / scale:.3f}".rstrip("0").rstrip(".") + unit
    return f"{nanoseconds}ns"


def is_hew_char(value_type, _internal_dict):
    return value_type.GetName() == "char" and value_type.GetByteSize() == 4


def hew_char_summary(valobj, _internal_dict):
    text = json.dumps(chr(valobj.GetValueAsUnsigned()), ensure_ascii=False)[1:-1]
    return "'" + text.replace('\\"', '"').replace("'", "\\'") + "'"


def is_actor_handle(value_type, _internal_dict):
    if not value_type.IsTypedefType() or value_type.GetName() in INTEGERS:
        return False
    # A C typedef such as `size_t` has the same shape. An actor is a type, whose
    # name is in upper case.
    actor = value_type.GetName().split("<")[0].split(".")[-1]
    unsigned = lldb.eBasicTypeUnsignedLong, lldb.eBasicTypeUnsignedLongLong
    return actor[:1].isupper() and (
        value_type.GetCanonicalType().GetBasicType() in unsigned
    )


def hew_actor_handle_summary(valobj, _internal_dict):
    return f"{valobj.GetTypeName()} {valobj.GetValueAsUnsigned():#x}"


# ---------------------------------------------------------------------------
# Frames
# ---------------------------------------------------------------------------


RUNTIME_SYMBOL = re.compile(
    r"_*(hew_|rust_|libc_start_call_main|libc_start_main|clone|start_thread$)"
    r"|_start$|start$|_pthread_"
)


def _source_of(frame):
    return frame.GetLineEntry().GetFileSpec().GetFilename() or ""


def _is_hew_frame(frame):
    """Whether the frame is Hew source, not code the compiler made for it."""
    name = frame.GetFunctionName() or ""
    return _source_of(frame).endswith(".hew") and not name.startswith("__hew_")


def _is_runtime_frame(frame):
    """Whether the frame belongs to the runtime rather than to the program."""
    if _is_hew_frame(frame):
        return False
    return _source_of(frame).endswith(".rs") or bool(
        RUNTIME_SYMBOL.match((frame.GetFunctionName() or "_start").lstrip(":"))
    )


def _select_hew_frame(thread):
    for frame in thread:
        if _is_hew_frame(frame):
            thread.SetSelectedFrame(frame.GetFrameID())
            return


class HewStop:
    """Keep a stop on the Hew line it belongs to.

    A stop in the raise of a failure selects the line that failed. A step that
    leaves Hew code goes on to the next Hew line that runs: between any two Hew
    functions lie the compiler's adapters and the runtime, where a step out of a
    handler or into a closure would otherwise end.
    """

    def __init__(self, target, _extra_args, _internal_dict):
        self.target = target
        self.stepped_from = None
        self.lines = None

    def handle_stop(self, context, _stream):
        thread = context.GetThread()
        frame = thread.GetFrameAtIndex(0)
        started, self.stepped_from = self.stepped_from, None
        if self.lines:
            self.lines.SetEnabled(False)
        in_hew = _is_hew_frame(frame)
        if (
            not in_hew
            and started == thread.GetThreadID()
            and thread.GetStopReason() == lldb.eStopReasonPlanComplete
        ):
            if self.lines:
                self.target.BreakpointDelete(self.lines.GetID())
            self.lines = _hew_lines(self.target)
            # A closure runs on the thread that calls it. Whatever follows a
            # handler can run on another one.
            if "_callable_" in (frame.GetFunctionName() or ""):
                self.lines.SetThreadID(started)
            return False
        if in_hew:
            self.stepped_from = thread.GetThreadID()
        # `step` then stops in an adapter, which has no lines, instead of
        # passing over the closure behind it.
        self.target.GetDebugger().HandleCommand(
            "settings set target.process.thread.step-in-avoid-nodebug "
            + ("false" if in_hew else "true")
        )
        if frame.GetFunctionName() == "hew_fault_raise":
            _select_hew_frame(thread)
        return True


def _hew_lines(target):
    """A breakpoint on each line with code in the program's own files.

    The line where a function that waits is declared is left out, because its
    second half is entered there.
    """
    files = lldb.SBFileSpecList()
    module = target.GetModuleAtIndex(0)
    for unit in module.compile_units:
        if not unit.GetFileSpec().GetFilename().endswith(".hew"):
            continue
        for index in range(unit.GetNumSupportFiles()):
            file = unit.GetSupportFileAtIndex(index)
            if (file.GetFilename() or "").endswith(".hew") and "/std/" not in (
                f"{file.GetDirectory()}/"
            ):
                files.AppendIfUnique(file)
    lines = target.BreakpointCreateBySourceRegex(".", lldb.SBFileSpecList(), files)
    for location in lines:
        address = location.GetAddress()
        function = address.GetFunction()
        start = function.GetStartAddress().GetLineEntry()
        if (function.GetName() or "").endswith(
            ".resume"
        ) and address.GetLineEntry().GetLine() == start.GetLine():
            location.SetEnabled(False)
    return lines


def _frame_text(frame):
    # Both halves of a function that waits are named after the function.
    name = (frame.GetFunctionName() or "<unknown>").removesuffix(".resume")
    arguments = ", ".join(
        f"{value.GetName()}={_inline(value)}"
        for value in frame.GetVariables(True, False, False, True)
    )
    entry = frame.GetLineEntry()
    place = ""
    if entry.IsValid():
        place = f" at {entry.GetFileSpec().GetFilename()}:{entry.GetLine()}"
    return f"#{frame.GetFrameID()}  {name} ({arguments}){place}"


# ---------------------------------------------------------------------------
# Custom LLDB Commands
# ---------------------------------------------------------------------------


def _stopped_frame(debugger, result):
    """The selected frame of a stopped program, or None after an error."""
    process = debugger.GetSelectedTarget().GetProcess()
    frame = process.GetSelectedThread().GetSelectedFrame()
    if frame.IsValid():
        return frame
    result.SetError("the program is not stopped")
    return None


def _ask_runtime(frame, call, result):
    """The address a runtime accessor returns, or None after an error."""
    options = lldb.SBExpressionOptions()
    options.SetIgnoreBreakpoints(True)
    options.SetLanguage(lldb.eLanguageTypeC99)
    value = frame.EvaluateExpression(f"(unsigned long long)({call})", options)
    if value.GetError().Fail():
        result.SetError(f"cannot ask the runtime: {value.GetError()}")
        return None
    return value.GetValueAsUnsigned()


def _actor_name(identity):
    return f"{identity.get('actor_type') or 'actor'} {identity['actor_id']}"


def hew_actors_command(debugger, command, result, _internal_dict):
    """List the program's actors: state, handler, wait and mailbox.

    Usage: hew-actors
    """
    frame = _stopped_frame(debugger, result)
    if frame is None:
        return
    text = _ask_runtime(frame, "((void *(*)(void)) hew_debug_dump_actors)()", result)
    if text is None:
        return
    if not text:
        result.SetError("the runtime is already listing its actors")
        return
    content = _read_text(frame.GetThread().GetProcess(), text)
    rows = [("ID", "ACTOR", "STATE", "HANDLER", "WAITING ON", "MAILBOX", "HANDLED")]
    for actor in json.loads(content):
        activity = actor.get("activity") or {}
        capacity = actor.get("mailbox", {}).get("capacity")
        depth = actor.get("mbox_depth", "0")
        waits = map(_actor_name, activity.get("waiting_for") or [])
        rows.append(
            (
                actor["id"],
                actor.get("actor_type") or "-",
                actor.get("state") or "-",
                activity.get("handler") or "-",
                ", ".join(filter(None, [activity.get("wait"), *waits])) or "-",
                f"{depth}/{capacity}" if capacity else depth,
                actor.get("msgs", "-"),
            )
        )
    rows = [tuple(map(str, row)) for row in rows]
    widths = [max(map(len, column)) for column in zip(*rows)]
    for row in rows:
        cells = (cell.ljust(width) for cell, width in zip(row, widths))
        result.AppendMessage("  ".join(cells).rstrip())


def _read_text(process, address):
    """The NUL-terminated UTF-8 text at `address`."""
    content = b""
    while b"\0" not in content:
        # A page at a time: the text can end just before unmapped memory.
        size = 4096 - (address + len(content)) % 4096
        error = lldb.SBError()
        part = process.ReadMemory(address + len(content), size, error)
        if error.Fail():
            break
        content += part
    return content.split(b"\0", 1)[0].decode("utf-8")


# What `hew_fiber_switch` leaves at a parked stack pointer, in 8-byte words.
PARKED_REGISTERS = {
    "x86_64": (["r15", "r14", "r13", "r12", "rbx", "rbp", "pc"], 1, 8),
    "arm64": ([f"x{number}" for number in range(19, 29)] + ["fp", "pc"], 0, 20),
}
PARKED_REGISTERS["aarch64"] = PARKED_REGISTERS["arm64"]


def hew_actor_command(debugger, command, result, internal_dict):
    """Run a command on the Hew line where a waiting actor is parked.

    Usage: hew-actor ID [COMMAND]

    ID is the actor's in `hew-actors`. COMMAND is `hew-bt` when left out.
    """
    actor, _, command = command.strip().partition(" ")
    if not actor.isdigit():
        result.SetError("usage: hew-actor ID [COMMAND]")
        return
    frame = _stopped_frame(debugger, result)
    if frame is None:
        return
    target = debugger.GetSelectedTarget()
    architecture = target.GetTriple().split("-")[0]
    if architecture not in PARKED_REGISTERS:
        result.SetError(f"parked turns can't be read on {architecture}")
        return
    stack = _ask_runtime(
        frame,
        f"((void *(*)(unsigned long long)) hew_debug_parked_stack)({actor})",
        result,
    )
    if stack is None:
        return
    if not stack:
        result.SetError(f"actor {actor} has no parked turn")
        return
    names, first, words = PARKED_REGISTERS[architecture]
    thread = frame.GetThread()
    selected = frame.GetFrameID()
    error = lldb.SBError()
    memory = thread.GetProcess().ReadMemory(stack, words * 8, error)
    if error.Fail():
        result.SetError(f"cannot read the parked turn: {error}")
        return
    saved = [
        int.from_bytes(memory[at : at + 8], "little") for at in range(0, words * 8, 8)
    ]
    parked = dict(zip(names, saved[first:]))
    parked["sp"] = stack + words * 8
    newest = thread.GetFrameAtIndex(0)
    current = {name: newest.FindRegister(name).GetValueAsUnsigned() for name in parked}

    interpreter = debugger.GetCommandInterpreter()

    def borrow(registers):
        # Unlike the API, the command also drops the frames lldb has unwound.
        thread.SetSelectedFrame(0)
        for name, value in registers.items():
            interpreter.HandleCommand(
                f"register write {name} {value:#x}", lldb.SBCommandReturnObject()
            )

    output = lldb.SBCommandReturnObject()
    try:
        borrow(parked)
        _select_hew_frame(thread)
        context = lldb.SBExecutionContext(thread.GetSelectedFrame())
        interpreter.HandleCommand(command or "hew-bt", context, output)
    finally:
        borrow(current)
        thread.SetSelectedFrame(selected)
    result.AppendMessage((output.GetOutput() or "").rstrip("\n"))
    if not output.Succeeded():
        result.SetError(output.GetError() or f"cannot run `{command}`")


def _break_on(debugger, pattern, wanted, result):
    """Break on each Hew function whose whole name matches `pattern`."""
    target = debugger.GetSelectedTarget()
    if not target.IsValid():
        result.SetError("no program is loaded")
        return
    # The runtime and system libraries also have names like `accept`.
    modules, units = lldb.SBFileSpecList(), lldb.SBFileSpecList()
    modules.Append(target.GetExecutable())
    for unit in target.FindModule(target.GetExecutable()).compile_units:
        if (unit.GetFileSpec().GetFilename() or "").endswith(".hew"):
            units.Append(unit.GetFileSpec())
    bp = target.BreakpointCreateByRegex(f"^{pattern}$", modules, units)
    if not bp.GetNumLocations():
        target.BreakpointDelete(bp.GetID())
        result.SetError(f"no Hew function matches `{wanted}`")
        return
    result.AppendMessage(f"Breakpoint {bp.GetID()}:")
    for location in bp:
        address = location.GetAddress()
        entry = address.GetLineEntry()
        result.AppendMessage(
            f"  {address.GetFunction().GetName()} at "
            f"{entry.GetFileSpec().GetFilename()}:{entry.GetLine()}"
        )


def hew_break_command(debugger, command, result, _internal_dict):
    """Break on a Hew function, in every form the compiler made of it.

    Usage: hew-break NAME

    NAME is a function (`area`), a method or handler (`Ledger.record`), or
    its last part (`record`).
    """
    name = command.strip()
    if not name:
        result.SetError("usage: hew-break NAME")
        return
    pattern = rf"(.+\.)?{re.escape(name)}(<.*>)?"
    _break_on(debugger, pattern, name, result)


def hew_break_receive_command(debugger, command, result, _internal_dict):
    """Break on one of an actor's functions, or on all of them.

    Usage: hew-break-receive ACTOR [HANDLER]
    """
    parts = command.replace(".", " ").split()
    if len(parts) not in (1, 2):
        result.SetError("usage: hew-break-receive ACTOR [HANDLER]")
        return
    handler = re.escape(parts[1]) if len(parts) == 2 else r"[A-Za-z0-9_]+"
    pattern = rf"(.+\.)?{re.escape(parts[0])}(<.*>)?\.{handler}(<.*>)?"
    _break_on(debugger, pattern, ".".join(parts), result)


def hew_bt_command(debugger, command, result, _internal_dict):
    """Show the stack without the runtime's frames.

    Usage: hew-bt
    """
    selected = _stopped_frame(debugger, result)
    if selected is None:
        return
    frames = list(selected.GetThread())
    whole = not any(map(_is_hew_frame, frames))
    resumed = None
    for level, frame in enumerate(frames):
        name = frame.GetFunctionName() or ""
        if not whole and level and (_is_runtime_frame(frame) or name == resumed):
            continue
        # The first half of a function that waited calls the other.
        resumed = name.removesuffix(".resume") if name.endswith(".resume") else None
        result.AppendMessage(_frame_text(frame))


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

    table = '-x "^Hash(Map|Set)<.*>\\.Header \\*$"'
    enum = "--recognizer-function hew_lldb.is_enum"
    for formatter in (
        f"summary add -F hew_lldb.hew_table_summary {table}",
        f"synthetic add -l hew_lldb.HewTableChildren {table}",
        f"summary add -e -F hew_lldb.hew_enum_summary {enum}",
        f"synthetic add -l hew_lldb.HewEnumChildren {enum}",
        'summary add -F hew_lldb.hew_function_summary -x "^fn\\("',
        "summary add -v -F hew_lldb.hew_duration_summary duration",
        "summary add -v -F hew_lldb.hew_char_summary"
        " --recognizer-function hew_lldb.is_hew_char",
        "summary add -v -F hew_lldb.hew_actor_handle_summary"
        " --recognizer-function hew_lldb.is_actor_handle",
    ):
        debugger.HandleCommand(f"type {formatter}")

    debugger.HandleCommand("target stop-hook add -P hew_lldb.HewStop")

    commands = ["actors", "actor", "break", "break_receive", "bt"]
    names = [f"hew-{command.replace('_', '-')}" for command in commands]
    for command, name in zip(commands, names):
        debugger.HandleCommand(
            f"command script add -f hew_lldb.hew_{command}_command {name}"
        )
    print("Hew: " + ", ".join(names))
