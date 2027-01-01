### Source changes

#### Language

**Fields and aliases meet the bounds of the types they name.** With
`type Table<K: Hash + Eq> { … }`, the declarations
`type Names<K> { by_name: Table<K>; }` and `type Calls = Table<fn(i64) -> i64>;`
were accepted. Repeat the bound, `type Names<K: Hash + Eq> { … }`, or use a type
that implements the trait.
