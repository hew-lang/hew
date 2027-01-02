"""
GDB Python extension for Hew programs.

Provides pretty-printers for Hew runtime types and convenience commands
for inspecting actor state. Load manually with:

    (gdb) source scripts/debug/hew-gdb.py

Or automatically via `hew debug <file.hew>`.
"""

import json
import re
import sys

import gdb  # type: ignore[import-untyped]
import gdb.FrameDecorator  # type: ignore[import-untyped]


# ---------------------------------------------------------------------------
# Pretty-printers
# ---------------------------------------------------------------------------


class HewStringPrinter:
    """Read the managed UTF-8 allocation described by the compiler."""

    def __init__(self, val):
        self.val = val

    def to_string(self):
        try:
            if int(self.val) == 0:
                return '""'
            header = self.val.dereference()
            length = int(header["byte_len"])
            content = (
                bytes(
                    gdb.selected_inferior().read_memory(header["data"].address, length)
                )
                if length
                else b""
            )
            return json.dumps(content.decode("utf-8"), ensure_ascii=False)
        except (gdb.error, UnicodeError):
            return "<unavailable Hew string>"


class HewBytesPrinter:
    """Read only the active region of the canonical bytes triple."""

    def __init__(self, val):
        self.val = val

    def to_string(self):
        try:
            length = int(self.val["len"])
            address = int(self.val["ptr"]) + int(self.val["offset"])
            content = (
                bytes(gdb.selected_inferior().read_memory(address, length))
                if length
                else b""
            )
            return "bytes[" + ", ".join(str(byte) for byte in content) + "]"
        except gdb.error:
            return "<unavailable Hew bytes>"


class HewVecPrinter:
    """Show a vector as its length and elements."""

    def __init__(self, val):
        self.val = val

    def to_string(self):
        try:
            length = int(self.val["len"]) if int(self.val) else 0
        except gdb.error:
            return "<unavailable Hew Vec>"
        return f"Vec({length})"

    def children(self):
        try:
            length = int(self.val["len"]) if int(self.val) else 0
            elements = self.val["ptr"]
        except gdb.error:
            return
        for index in range(length):
            yield str(index), elements[index]

    def display_hint(self):
        return "array"


class HewEnumPrinter:
    """Show the variant an enum holds and that variant's fields."""

    def __init__(self, val):
        self.val = val
        self.variant = str(val["tag"])
        self.fields = []
        try:
            payload = val["payload"][self.variant]
            self.fields = [
                (field.name, payload[field]) for field in payload.type.fields()
            ]
        except gdb.error:
            pass
        self.positional = all(re.fullmatch(r"_\d+", name) for name, _ in self.fields)

    def to_string(self):
        return self.variant

    def children(self):
        return iter(self.fields)

    def display_hint(self):
        return "array" if self.fields and self.positional else None


class HewMapPrinter:
    """Show a map or set as its length and entries, in slot order."""

    def __init__(self, val, name):
        self.val = val
        self.name = name

    def to_string(self):
        try:
            length = int(self.val["len"]) if int(self.val) else 0
        except gdb.error:
            return f"<unavailable Hew {self.name}>"
        return f"{self.name}({length})"

    def children(self):
        try:
            slots = int(self.val["cap"]) if int(self.val) else 0
            left = int(self.val["len"]) if slots else 0
            entries = self.val["entries"]
        except gdb.error:
            return
        for slot in range(slots):
            if not left:
                return
            entry = entries[slot]
            if str(entry["state"]) != "OCCUPIED":
                continue
            left -= 1
            yield f"{slot}.key", entry["key"]
            if self.name == "HashMap":
                yield f"{slot}.value", entry["value"]

    def display_hint(self):
        return "map" if self.name == "HashMap" else "array"


class HewFunctionValuePrinter:
    """Show a function value as its type and the captures it holds."""

    def __init__(self, val):
        self.val = val

    def to_string(self):
        name = self.val.type.strip_typedefs().tag
        try:
            environment = int(self.val["env"])
        except gdb.error:
            return "<unavailable Hew function>"
        return f"{name} @ {environment:#x}" if environment else name


class HewScalarPrinter:
    """Show a scalar that C has no literal for in its Hew spelling."""

    def __init__(self, text):
        self.text = text

    def to_string(self):
        return self.text


NANOSECONDS = {"h": 3_600_000_000_000, "m": 60_000_000_000, "s": 1_000_000_000}
NANOSECONDS |= {"ms": 1_000_000, "us": 1_000, "ns": 1}

# The Hew names of the types that an integer holds. Any other name over an
# integer is an actor's, whose handle it is.
INTEGERS = {
    *(f"{sign}{width}" for sign in "iu" for width in (8, 16, 32, 64, "size")),
    *("duration", "instant", "bool", "char"),
}


def duration_text(nanoseconds):
    """The value in the largest unit that needs no more than three decimals."""
    size = abs(nanoseconds)
    for unit, scale in NANOSECONDS.items():
        if size >= scale and size * 1000 % scale == 0:
            return f"{nanoseconds / scale:.3f}".rstrip("0").rstrip(".") + unit
    return f"{nanoseconds}ns"


def char_text(value):
    text = json.dumps(chr(value), ensure_ascii=False)[1:-1]
    return "'" + text.replace('\\"', '"').replace("'", "\\'") + "'"


def is_hew(value_type):
    """Whether the type is one that the Hew compiler described."""
    names = [field.name for field in value_type.fields()]
    return names == ["tag", "payload"] and str(value_type.fields()[0].type).endswith(
        ".Tag"
    )


def hew_lookup_function(val):
    """GDB pretty-printer lookup for Hew types."""
    name = val.type.unqualified().name
    value_type = val.type.strip_typedefs()

    if value_type.code == gdb.TYPE_CODE_PTR:
        target = value_type.target().strip_typedefs()
        tag = target.tag or ""
        if tag == "hew_string":
            return HewStringPrinter(val)
        if tag.endswith(".Header"):
            if tag.startswith("Vec<"):
                return HewVecPrinter(val)
            for table in ("HashMap", "HashSet"):
                if tag.startswith(f"{table}<"):
                    return HewMapPrinter(val, table)
        if target.code == gdb.TYPE_CODE_STRUCT and is_hew(target) and int(val):
            return HewEnumPrinter(val.dereference())
    elif value_type.code == gdb.TYPE_CODE_STRUCT:
        tag = value_type.tag or ""
        if tag == "bytes":
            return HewBytesPrinter(val)
        if tag.startswith("fn("):
            return HewFunctionValuePrinter(val)
        if is_hew(value_type):
            return HewEnumPrinter(val)
    elif val.type.code == gdb.TYPE_CODE_TYPEDEF and name:
        if name == "duration":
            return HewScalarPrinter(duration_text(int(val)))
        if name == "char" and value_type.sizeof == 4:
            return HewScalarPrinter(char_text(int(val)))
        if (
            str(value_type) == "uint64_t"
            and name not in INTEGERS
            and is_hew_frame(gdb.selected_frame())
        ):
            return HewScalarPrinter(f"{name} {int(val):#x}")

    return None


# ---------------------------------------------------------------------------
# Custom GDB commands
# ---------------------------------------------------------------------------


def source_of(frame):
    symtab = frame.find_sal().symtab
    return symtab.filename if symtab else ""


def is_hew_frame(frame):
    """Whether the frame is Hew source, not code the compiler made for it."""
    name = frame.name() or ""
    return source_of(frame).endswith(".hew") and not name.startswith("__hew_")


RUNTIME_SYMBOL = re.compile(
    r"_*(hew_|rust_|libc_start_call_main|libc_start_main|clone|start_thread$)|_start$"
)


def is_runtime_frame(frame):
    """Whether the frame belongs to the runtime rather than to the program."""
    if is_hew_frame(frame):
        return False
    return source_of(frame).endswith(".rs") or bool(
        RUNTIME_SYMBOL.match(frame.name() or "_start")
    )


class HewFrame(gdb.FrameDecorator.FrameDecorator):
    """Name both halves of a function that waits after the function."""

    def function(self):
        name = super().function()
        if isinstance(name, str):
            return name.removesuffix(".resume")
        return name


class HewFrameFilter:
    """Leave the runtime's frames out of a stack that has Hew frames.

    `bt -no-filters` shows every frame.
    """

    def __init__(self):
        self.name = "hew"
        self.enabled = True
        self.priority = 100
        gdb.frame_filters[self.name] = self

    def filter(self, frames):
        frames = list(frames)
        if not any(is_hew_frame(entry.inferior_frame()) for entry in frames):
            return iter(frames)
        # The selected point of execution stays, whatever it belongs to.
        shown, resumed = [], None
        for level, entry in enumerate(frames):
            frame = entry.inferior_frame()
            name = frame.name() or ""
            if level and (is_runtime_frame(frame) or name == resumed):
                continue
            shown.append(entry)
            # The first half of a function that waited calls the other.
            resumed = name.removesuffix(".resume") if ".resume" in name else None
        return (HewFrame(entry) for entry in shown)


def show_failing_line(event):
    """Select the Hew line that failed when a stop is in the raise itself."""
    if not isinstance(event, gdb.BreakpointEvent):
        return
    frame = gdb.newest_frame()
    if frame.name() != "hew_fault_raise":
        return
    while frame is not None and not is_hew_frame(frame):
        frame = frame.older()
    if frame is not None:
        frame.select()
        gdb.execute("frame")


def table(rows):
    widths = [max(map(len, column)) for column in zip(*rows)]
    for row in rows:
        print("  ".join(cell.ljust(width) for cell, width in zip(row, widths)).rstrip())


def ask_runtime(call):
    """The result of a runtime accessor, which runs in the stopped program."""
    try:
        return gdb.parse_and_eval(call)
    except gdb.error as error:
        raise gdb.GdbError(f"cannot ask the runtime: {error}")


def live_actors():
    """The runtime's own list of actors."""
    text = ask_runtime("((unsigned char *(*)(void)) &hew_debug_dump_actors)()")
    if not int(text):
        raise gdb.GdbError("the runtime is already listing its actors")
    return json.loads(text.string("utf-8"))


def actor_name(identity):
    return f"{identity.get('actor_type') or 'actor'} {identity['actor_id']}"


# What `hew_fiber_switch` leaves at a parked stack pointer, in 8-byte words.
PARKED_REGISTERS = {
    "x86-64": (["r15", "r14", "r13", "r12", "rbx", "rbp", "pc"], 1, "sp", 8),
    "aarch64": ([f"x{number}" for number in range(19, 30)] + ["pc"], 0, "sp", 20),
}


def parked_registers(stack):
    """The registers of the turn whose parked stack is at `stack`."""
    architecture = gdb.newest_frame().architecture().name()
    for family, (names, first, pointer, words) in PARKED_REGISTERS.items():
        if family in architecture:
            break
    else:
        raise gdb.GdbError(f"parked turns can't be read on {architecture}")
    memory = bytes(gdb.selected_inferior().read_memory(stack, words * 8))
    saved = [
        int.from_bytes(memory[at : at + 8], "little") for at in range(0, words * 8, 8)
    ]
    registers = dict(zip(names, saved[first:]))
    registers[pointer] = stack + words * 8
    return registers


class HewActorCommand(gdb.Command):
    """Run a command on the Hew line where a waiting actor is parked.

    Usage: hew-actor ID [COMMAND]

    ID is the actor's in `hew-actors`. COMMAND is `bt` when left out.
    """

    def __init__(self):
        super().__init__("hew-actor", gdb.COMMAND_STACK, gdb.COMPLETE_COMMAND)

    def invoke(self, arg, from_tty):
        actor, _, command = arg.strip().partition(" ")
        if not actor.isdigit():
            raise gdb.GdbError("usage: hew-actor ID [COMMAND]")
        stack = int(
            ask_runtime(
                "((unsigned long long (*)(unsigned long long))"
                f" &hew_debug_parked_stack)({actor})"
            )
        )
        if not stack:
            raise gdb.GdbError(f"actor {actor} has no parked turn")
        selected = gdb.selected_frame()
        gdb.newest_frame().select()
        parked = parked_registers(stack)
        current = {
            name: int(gdb.parse_and_eval(f"(long long) ${name}")) for name in parked
        }
        try:
            for name, value in parked.items():
                gdb.execute(f"set ${name} = {value}")
            frame = gdb.newest_frame()
            while frame is not None and not is_hew_frame(frame):
                frame = frame.older()
            if frame is not None:
                frame.select()
            gdb.execute(command or "bt")
        finally:
            for name, value in current.items():
                gdb.execute(f"set ${name} = {value}")
            if selected.is_valid():
                selected.select()


class HewActorsCommand(gdb.Command):
    """List the program's actors: state, handler, wait and mailbox.

    Usage: hew-actors
    """

    def __init__(self):
        super().__init__("hew-actors", gdb.COMMAND_DATA, gdb.COMPLETE_NONE)

    def invoke(self, arg, from_tty):
        rows = [("ID", "ACTOR", "STATE", "HANDLER", "WAITING ON", "MAILBOX", "HANDLED")]
        for actor in live_actors():
            activity = actor.get("activity") or {}
            capacity = actor.get("mailbox", {}).get("capacity")
            depth = actor.get("mbox_depth", "0")
            waits = map(actor_name, activity.get("waiting_for") or [])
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
        table(rows)


def hew_functions(pattern):
    """The (file, line, name) of each Hew function whose name has `pattern`."""
    listing = gdb.execute(f"info functions -q -n {pattern}", to_string=True)
    found, file = [], ""
    for line in listing.splitlines():
        if line.startswith("File "):
            file = line[len("File ") :].rstrip(":")
        elif file.endswith(".hew"):
            match = re.match(r"(\d+):\s+(?:static )?void (.+?)\(.*\);$", line)
            if match:
                found.append((file, match[1], match[2]))
    return found


def break_on(functions, wanted):
    if not functions:
        raise gdb.GdbError(f"no Hew function matches `{wanted}`")
    # gdb can't look up a name with type arguments. All the forms of a generic
    # function share its declaration line, so that line stands for them.
    places = [
        f"{file}:{line}" if "<" in name else f"-source {file} -function {name}"
        for file, line, name in functions
        if not name.endswith(".resume")
    ]
    for place in dict.fromkeys(places):
        gdb.execute(f"break {place}")


class HewBreakCommand(gdb.Command):
    """Break on a Hew function, in every form the compiler made of it.

    Usage: hew-break NAME

    NAME is a function (`area`), a method or handler (`Ledger.record`), or
    its last part (`record`).
    """

    def __init__(self):
        super().__init__("hew-break", gdb.COMMAND_BREAKPOINTS, gdb.COMPLETE_SYMBOL)

    def invoke(self, arg, from_tty):
        name = arg.strip()
        if not name:
            raise gdb.GdbError("usage: hew-break NAME")
        whole = re.compile(rf"(.+\.)?{re.escape(name)}(<.*>)?")
        found = hew_functions(re.escape(name.split("<")[0]))
        break_on([entry for entry in found if whole.fullmatch(entry[2])], name)


class HewBreakReceiveCommand(gdb.Command):
    """Break on one of an actor's functions, or on all of them.

    Usage: hew-break-receive ACTOR [HANDLER]
    """

    def __init__(self):
        super().__init__(
            "hew-break-receive", gdb.COMMAND_BREAKPOINTS, gdb.COMPLETE_SYMBOL
        )

    def invoke(self, arg, from_tty):
        parts = arg.replace(".", " ").split()
        if len(parts) not in (1, 2):
            raise gdb.GdbError("usage: hew-break-receive ACTOR [HANDLER]")
        actor = re.escape(parts[0])
        handler = re.escape(parts[1]) if len(parts) == 2 else r"\w+"
        whole = re.compile(rf"(.+\.)?{actor}(<.*>)?\.{handler}(<.*>)?")
        found = hew_functions(actor)
        break_on(
            [entry for entry in found if whole.fullmatch(entry[2])], ".".join(parts)
        )


class HewBacktraceCommand(gdb.Command):
    """Show the Hew frames of the current stack with their variables.

    Usage: hew-bt [LIMIT]
    """

    def __init__(self):
        super().__init__("hew-bt", gdb.COMMAND_STACK, gdb.COMPLETE_NONE)

    def invoke(self, arg, from_tty):
        gdb.execute(f"backtrace -full {arg}")


class HewSteps:
    """End a step that leaves Hew code on the next Hew line that runs.

    Between any two Hew functions lie the compiler's adapters and the runtime. A
    step out of a handler, into a closure or into a call to an actor would
    otherwise end in one of them. `stepi` still goes there.
    """

    def __init__(self):
        self.lines = {}
        self.thread = None
        self.stop = None
        self.passing_over = False
        for command in ("step", "next", "finish"):
            gdb.execute(
                f"define hook-{command}\npython hew_steps.start()\nend\n"
                f"define hookpost-{command}\npython hew_steps.finish()\nend"
            )

    def start(self):
        """A step begins. Let it stop in an adapter, which has no lines."""
        if self.passing_over:
            return
        self.thread = None
        if gdb.selected_thread() and is_hew_frame(gdb.newest_frame()):
            self.thread = gdb.selected_thread()
            gdb.execute("set step-mode on")
            if STEPS_CAN_BE_LOST:
                hold_other_threads(True)

    def finish(self):
        """A step has ended. Go on to a Hew line if it left Hew code."""
        if self.passing_over:
            return
        started, self.thread = self.thread, None
        if started is None:
            return
        gdb.execute("set step-mode off")
        if STEPS_CAN_BE_LOST:
            hold_other_threads(False)
        if (
            isinstance(self.stop, (gdb.BreakpointEvent, gdb.SignalEvent))
            or not started.is_valid()
            or gdb.selected_thread() != started
            or is_hew_frame(gdb.newest_frame())
        ):
            return
        # A closure runs on the thread that calls it. Whatever follows a handler
        # can run on another one.
        called = "_callable_" in (gdb.newest_frame().name() or "")
        lines = self.breakpoints()
        for line in lines:
            line.thread = started.global_num if called else None
            line.enabled = True
        try:
            gdb.execute("continue")
        finally:
            for line in lines:
                line.enabled = False
        if isinstance(self.stop, gdb.BreakpointEvent) and all(
            stop in lines for stop in self.stop.breakpoints
        ):
            gdb.execute("frame")

    def next(self):
        """Step to the next line. Whether it got there undisturbed."""
        if not gdb.selected_thread():
            raise gdb.GdbError("The program is not being run.")
        frame = gdb.newest_frame()
        self.passing_over = True
        try:
            while self.quietly("with step-mode on -- step", hold=True):
                while called_from(frame):
                    if not self.quietly("finish", hold=False):
                        break
                    if gdb.newest_frame() == frame:
                        break
                else:
                    # As gdb does, name the function only when it has changed.
                    shown = "source-line" if gdb.newest_frame() == frame else "auto"
                    gdb.execute(f"with print frame-info {shown} -- frame")
                    return True
                if not self.arrived():
                    break
        finally:
            self.passing_over = False
            hold_other_threads(False)
        if gdb.selected_thread():
            if isinstance(self.stop, gdb.BreakpointEvent):
                # gdb has already deleted a temporary one.
                for stop in self.stop.breakpoints:
                    if stop.is_valid():
                        gdb.write(f"Breakpoint {stop.number}\n")
            elif isinstance(self.stop, gdb.SignalEvent):
                gdb.write(f"Program received signal {self.stop.stop_signal}\n")
            gdb.execute("frame")
        return False

    def quietly(self, command, hold):
        """Run a stepping command. Whether it got where it was going."""
        hold_other_threads(hold)
        gdb.execute(f"with suppress-cli-notifications on -- {command}", to_string=True)
        return self.arrived()

    def arrived(self):
        return gdb.selected_thread() is not None and not isinstance(
            self.stop, (gdb.BreakpointEvent, gdb.SignalEvent)
        )

    def stopped(self, event):
        self.stop = event

    def breakpoints(self):
        """A disabled breakpoint on each line of the program's own files."""
        program = gdb.current_progspace().filename
        if program not in self.lines:
            self.lines[program] = [
                breakpoint_on(file, line) for file, line in hew_lines()
            ]
        return self.lines[program]


def hew_lines():
    """The (file, line) of each line with code in the program's own files.

    The line where a function that waits is declared is left out, because its
    second half is entered there.
    """
    listing = gdb.execute(
        r"with width unlimited -- info sources -- \.hew$", to_string=True
    )
    lines, entered = set(), set()
    for row in listing.splitlines():
        for file in row.split(", "):
            if not file.endswith(".hew") or "/std/" in file:
                continue
            for table in {
                place.symtab for place in gdb.decode_line(f"{file}:1")[1] or ()
            }:
                for entry in table.linetable():
                    lines.add((file, entry.line))
                    block = gdb.block_for_pc(entry.pc)
                    while block and not block.function:
                        block = block.superblock
                    name = block.function.name if block else ""
                    if name.endswith(".resume") and not name.endswith(".spawn.resume"):
                        entered.add((file, block.function.line))
    return sorted(place for place in lines - entered if place[1])


def called_from(frame):
    """Whether the newest frame is of a function that `frame` has called."""
    caller = gdb.newest_frame().older() if frame.is_valid() else None
    while caller and caller != frame:
        caller = caller.older()
    return caller is not None


def breakpoint_on(file, line):
    place = gdb.Breakpoint(source=file, line=line, internal=True)
    place.silent = True
    place.enabled = False
    return place


# gdb on FreeBSD, 17.2 included, forgets that it is stepping when a thread starts
# during the step, and the program runs on. A step that holds the other threads
# back can't lose its way, but must not run a function that waits for them.
STEPS_CAN_BE_LOST = sys.platform.startswith("freebsd")


def hold_other_threads(hold):
    """Keep the other threads still during a step, unless the user already does."""
    if gdb.selected_thread() and gdb.parameter("scheduler-locking") != "on":
        gdb.execute(f"set scheduler-locking {'step' if hold else 'replay'}")


class HewNextCommand(gdb.Command):
    """Step the program to the next line, passing over the functions it calls.

    Usage: next [N]

    It steps with the other threads held back, and lets them run only while a
    called function does.
    """

    def __init__(self):
        super().__init__("next", gdb.COMMAND_RUNNING)

    def invoke(self, arg, from_tty):
        for _ in range(int(gdb.parse_and_eval(arg)) if arg else 1):
            if not hew_steps.next():
                return


# A program built with `-g` names this file, so gdb may load it twice.
if "hew" not in gdb.frame_filters:
    gdb.pretty_printers.append(hew_lookup_function)
    gdb.events.stop.connect(show_failing_line)
    hew_steps = HewSteps()
    gdb.events.stop.connect(hew_steps.stopped)
    HewFrameFilter()
    HewActorsCommand()
    HewActorCommand()
    HewBreakCommand()
    HewBreakReceiveCommand()
    HewBacktraceCommand()
    if STEPS_CAN_BE_LOST:
        HewNextCommand()
    print("Hew: hew-actors, hew-actor, hew-break, hew-break-receive, hew-bt")
