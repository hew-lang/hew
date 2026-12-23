#!/usr/bin/env python3
"""Generate the acceptance cases for associated types in every position.

An associated type of a parameter (`W.Item`, `Self.Out`) can be written as an
impl's associated type, as a trait argument, in a bound, in a method signature
or in a default body, which can use the bounds the type declares directly or in
a closure. Each position is crossed with how the method is reached
(a concrete receiver, a generic bound or a trait object), whether the program
calls the trait's default, and whether the traits come from another module.
Every program implements its trait both for a generic adaptor and for a
concrete type, and its expected output is computed here from the values it
prints.

Usage: gen-projection-cases.py [DIRECTORY]

DIRECTORY defaults to tests/core-acceptance/cases.
"""

import itertools
import sys
from pathlib import Path

NAMED = "trait Named {\n    fn name(self) -> string;\n}\n"
SOURCE = "trait Source {\n    type Item%s;\n    fn get(self) -> Self.Item;\n}\n"

LOCAL = """type Id {
    n: i64;
}

impl Named for Id {
    fn name(self) -> string {
        f"i{self.n}"
    }
}

type Count {
    n: i64;
}

impl Source for Count {
    type Item = Id;
    fn get(self) -> Id {
        Id { n: self.n }
    }
}

type Pass<W> {
    inner: W;
}
"""

# Each position: the traits, the impls, the trait's name, the object type, the
# call of a required method, and what the default makes of a name.
POSITIONS = {
    "associated-type": {
        "traits": [
            NAMED,
            SOURCE % ": Named",
            """trait Mapped {
    type Out: Named;
    fn out(self) -> Self.Out;
    fn label(self) -> string {
        f"<{self.out().name()}>"
    }
}
""",
        ],
        "names": ["Mapped", "Named", "Source"],
        "impls": """impl<W: Source> Mapped for Pass<W> {
    type Out = W.Item;
    fn out(self) -> W.Item {
        self.inner.get()
    }
}

impl Mapped for Count {
    type Out = Id;
    fn out(self) -> Id {
        Id { n: self.n + 1 }
    }
}
""",
        "generic": "<T: Mapped>",
        "object": "dyn Mapped<Out = Id>",
        "required": "out().name()",
        "label": "<{}>",
    },
    "trait-argument": {
        "traits": [
            NAMED,
            SOURCE % ": Named",
            """trait Keyed<K: Named> {
    fn key(self) -> K;
    fn label(self) -> string {
        let key: K = self.key();
        f"[{key.name()}]"
    }
}
""",
        ],
        "names": ["Keyed", "Named", "Source"],
        "impls": """impl<W: Source> Keyed<W.Item> for Pass<W> {
    fn key(self) -> W.Item {
        self.inner.get()
    }
}

impl Keyed<Id> for Count {
    fn key(self) -> Id {
        Id { n: self.n + 1 }
    }
}
""",
        "generic": "<T: Keyed<Id>>",
        "object": "dyn Keyed<Id>",
        "required": "key().name()",
        "label": "[{}]",
    },
    "bound": {
        "traits": [
            NAMED,
            SOURCE % "",
            """trait Shown {
    fn shown(self) -> string;
    fn label(self) -> string {
        f"({self.shown()})"
    }
}
""",
        ],
        "names": ["Named", "Shown", "Source"],
        "impls": """impl<W: Source> Shown for Pass<W> where W.Item: Named {
    fn shown(self) -> string {
        self.inner.get().name()
    }
}

impl Shown for Count {
    fn shown(self) -> string {
        Id { n: self.n + 1 }.name()
    }
}
""",
        "generic": "<T: Shown>",
        "object": "dyn Shown",
        "required": "shown()",
        "label": "({})",
    },
    "signature": {
        "traits": [
            NAMED,
            SOURCE % ": Named",
            """trait Relay {
    type Out: Named;
    fn make(self) -> Self.Out;
    fn relay(self, values: Vec<Self.Out>) -> Vec<Self.Out>;
    fn label(self) -> string {
        let relayed = self.relay([self.make(), self.make()]);
        f"{relayed.len()}{relayed[2].name()}"
    }
}
""",
        ],
        "names": ["Named", "Relay", "Source"],
        "impls": """impl<W: Source> Relay for Pass<W> {
    type Out = W.Item;
    fn make(self) -> W.Item {
        self.inner.get()
    }
    fn relay(self, values: Vec<W.Item>) -> Vec<W.Item> {
        [values[0], values[1], self.make()]
    }
}

impl Relay for Count {
    type Out = Id;
    fn make(self) -> Id {
        Id { n: self.n + 1 }
    }
    fn relay(self, values: Vec<Id>) -> Vec<Id> {
        [values[0], values[1], self.make()]
    }
}
""",
        "generic": "<T: Relay>",
        "object": "dyn Relay<Out = Id>",
        "required": "make().name()",
        "label": "3{}",
    },
    "default-body": {
        "traits": [
            NAMED,
            SOURCE % ": Named",
            """fn first_name<S: Source>(source: S) -> string {
    source.get().name()
}

trait Listed: Source {
    fn wrap(self) -> Option<Self.Item>;
    fn label(self) -> string {
        let items: Vec<Self.Item> = [self.get(), self.get()];
        var text = first_name(self);
        for item in items {
            text = text + "," + item.name();
        }
        match self.wrap() {
            .Some(item) => text + "," + item.name(),
            .None => text,
        }
    }
}
""",
        ],
        "names": ["Listed", "Named", "Source"],
        "impls": """impl<W: Source> Source for Pass<W> {
    type Item = W.Item;
    fn get(self) -> W.Item {
        self.inner.get()
    }
}

impl<W: Source> Listed for Pass<W> {
    fn wrap(self) -> Option<W.Item> {
        .Some(self.inner.get())
    }
}

type Next {
    n: i64;
}

impl Source for Next {
    type Item = Id;
    fn get(self) -> Id {
        Id { n: self.n + 1 }
    }
}

impl Listed for Next {
    fn wrap(self) -> Option<Id> {
        .Some(self.get())
    }
}
""",
        "generic": "<T: Listed>",
        "object": "dyn Listed<Item = Id>",
        "required": "get().name()",
        "label": "{0},{0},{0},{0}",
        "concrete": "Next",
    },
    "default-bound": {
        "traits": [
            NAMED,
            SOURCE % "",
            """trait Rendered {
    type Out: Named + Display + Clone + Ord;
    fn out(self) -> Self.Out;
    fn label(self) -> string {
        let item = self.out();
        let copy = item.clone();
        if item <= copy { f"{item}={copy}" } else { "reordered" }
    }
}
""",
        ],
        "names": ["Named", "Rendered", "Source"],
        "impls": """impl Display for Id {
    fn fmt(self) -> string {
        self.name()
    }
}

impl<W: Source> Rendered for Pass<W> where W.Item: Named + Display + Clone + Ord {
    type Out = W.Item;
    fn out(self) -> W.Item {
        self.inner.get()
    }
}

impl Rendered for Count {
    type Out = Id;
    fn out(self) -> Id {
        Id { n: self.n + 1 }
    }
}
""",
        "generic": "<T: Rendered>",
        "object": "dyn Rendered<Out = Id>",
        "required": "out().name()",
        "label": "{0}={0}",
    },
    "default-closure": {
        "traits": [
            NAMED,
            SOURCE % "",
            """trait Deferred {
    type Out: Named + Display + Clone + Ord;
    fn out(self) -> Self.Out;
    fn label(self) -> string {
        let item = self.out();
        let copy = item.clone();
        let render = || {
            let ordered = || if item <= copy { item.name() } else { "reordered" };
            f"{item}:{copy.clone()}:{ordered()}"
        };
        render()
    }
}
""",
        ],
        "names": ["Named", "Deferred", "Source"],
        "impls": """impl Display for Id {
    fn fmt(self) -> string {
        self.name()
    }
}

impl<W: Source> Deferred for Pass<W> where W.Item: Named + Display + Clone + Ord {
    type Out = W.Item;
    fn out(self) -> W.Item {
        self.inner.get()
    }
}

impl Deferred for Count {
    type Out = Id;
    fn out(self) -> Id {
        Id { n: self.n + 1 }
    }
}
""",
        "generic": "<T: Deferred>",
        "object": "dyn Deferred<Out = Id>",
        "required": "out().name()",
        "label": "{0}:{0}:{0}",
    },
}
RECEIVERS = ["concrete", "generic", "dyn"]


def program(position, receiver, called, module):
    """The program's source, its module's source and its expected output."""
    shape = POSITIONS[position]
    call = "label()" if called else shape["required"]
    names = ["i7", "i4"]
    stdout = "".join(
        f"{shape['label'].format(name) if called else name}\n" for name in names
    )
    values = [
        "Pass { inner: Count { n: 7 } }",
        f"{shape.get('concrete', 'Count')} {{ n: 3 }}",
    ]
    helper = ""
    if receiver == "concrete":
        body = [f"println({value}.{call});" for value in values]
    elif receiver == "generic":
        helper = (
            f"fn via{shape['generic']}(value: T) -> string {{\n    value.{call}\n}}\n"
        )
        body = [f"println(via({value}));" for value in values]
    else:
        helper = (
            f"fn via(value: {shape['object']}) -> string {{\n    value.{call}\n}}\n"
        )
        body = [f"println(via({value}));" for value in values]
    main = "fn main() {\n" + "".join(f"    {line}\n" for line in body) + "}\n"
    traits = shape["traits"]
    library = None
    head = [
        f"// Generated by scripts/gen-projection-cases.py: an associated type in\n"
        f"// position `{position}`, reached through a {receiver} receiver.\n"
    ]
    if module:
        leaf = position.replace("-", "_")
        names = ", ".join(shape["names"])
        head = [
            head[0].rstrip("\n") + f"\nimport projection_traits.{leaf}.{{{names}}};\n"
        ]
        library = "\n".join(
            part.replace("trait ", "pub trait ", 1)
            if part.startswith("trait")
            else part.replace("trait Listed", "pub trait Listed")
            for part in traits
        )
    else:
        head += traits
    parts = [*head, LOCAL, shape["impls"], helper, main]
    return "\n".join(part for part in parts if part), library, stdout


def manifest(case, position, receiver, called, module, stdout):
    intent = (
        f"An associated type in position {position} works through a {receiver} receiver, "
        f"with the trait's default {'called' if called else 'uncalled'} and its traits in "
        f"{'another' if module else 'the same'} module"
    )
    # The playground compiles one file, and every WASI case must run in it, so
    # a case that imports a sibling module runs natively only.
    engines = "" if module else 'engines = ["threads", "wasi", "vm"]\n'
    return f"""[[case]]
id = "{case}"
intent = "{intent}"
source = "cases/{case}.hew"
suites = ["acceptance"]
timeout_seconds = 15
{engines}
[case.expected]
stdout = "{stdout.encode("unicode_escape").decode()}"
exit = 0
"""


def main():
    root = Path(__file__).resolve().parent.parent
    out = (
        Path(sys.argv[1]) if len(sys.argv) > 1 else root / "tests/core-acceptance/cases"
    )
    for position, receiver, called, module in itertools.product(
        POSITIONS, RECEIVERS, [True, False], [False, True]
    ):
        case = "-".join(
            [
                "projection",
                position,
                receiver,
                "called" if called else "uncalled",
                "module" if module else "local",
            ]
        )
        source, library, stdout = program(position, receiver, called, module)
        out.mkdir(parents=True, exist_ok=True)
        (out / f"{case}.hew").write_text(source)
        (out / f"{case}.toml").write_text(
            manifest(case, position, receiver, called, module, stdout)
        )
        if library:
            target = out / "projection_traits" / f"{position.replace('-', '_')}.hew"
            target.parent.mkdir(exist_ok=True)
            target.write_text(library)


if __name__ == "__main__":
    main()
