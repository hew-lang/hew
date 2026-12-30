### Source changes

#### Traits and generics

**A type declares each trait it meets.** Before, a type with every method of a
trait met it without an `impl`. Now it needs one, which uses the methods the
type already has:

```hew
trait Labelled { fn label(self) -> string; }

type Card { title: string; }

impl Card {
    fn label(self) -> string { self.title }
}

impl Labelled for Card {} // new

fn show<T: Labelled>(item: T) { println(item.label()); }

fn main() { show(Card { title: "Ace" }); }
```

Run `hew fix` to add the line where the type and the trait are in one file. A
method written in another trait's impl no longer counts: write it in this impl,
or move it to an `impl Card` block, where both impls find it. An actor whose
`receive fn`s handle a trait such as `TlsHandler` needs no impl, as before.

### Behaviour changes

#### Traits and generics

**An impl uses the type's own method over the trait's default.** With a default
`fn shout(self)` in the trait and a `shout` of the same signature in an
`impl Card` block, `impl Labelled for Card {}` used to run the default through a
bound, a `dyn Labelled` or `Labelled.shout(card)`, and the own method for
`card.shout()`. All four now run the own method. To keep the default there,
write that body in the impl, or rename the own method.
