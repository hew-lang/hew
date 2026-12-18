//! A compressed binary radix tree over addresses. Each branch tests a lower
//! bit than its parent, so even a worst-case insertion or removal takes at
//! most two pointer-width traversals. No resize copies unrelated timers.
//! Every branch has two children, keeping storage linear in live entries.

// Count actual timer and owner records inspected. Branches carry no records
// and each descent tests at most usize::BITS distinct bits.
#[cfg(test)]
thread_local! {
    pub(crate) static ENTRY_VISITS: std::cell::Cell<usize> = const { std::cell::Cell::new(0) };
}

#[derive(Debug, Default)]
pub(crate) enum Index<T> {
    #[default]
    Empty,
    Leaf(usize, T),
    Branch(usize, Box<[Self; 2]>),
}

impl<T> Index<T> {
    fn leaf(&self, key: usize) -> Option<(usize, &T)> {
        let mut node = self;
        while let Self::Branch(bit, children) = node {
            node = &children[usize::from(key & bit != 0)];
        }
        match node {
            Self::Leaf(found, value) => {
                #[cfg(test)]
                ENTRY_VISITS.set(ENTRY_VISITS.get() + 1);
                Some((*found, value))
            }
            _ => None,
        }
    }

    pub(crate) fn get(&self, key: usize) -> Option<&T> {
        self.leaf(key)
            .and_then(|(found, value)| (found == key).then_some(value))
    }

    pub(crate) fn get_mut(&mut self, key: usize) -> Option<&mut T> {
        let mut node = self;
        while let Self::Branch(bit, children) = node {
            node = &mut children[usize::from(key & *bit != 0)];
        }
        match node {
            Self::Leaf(found, value) => {
                #[cfg(test)]
                ENTRY_VISITS.set(ENTRY_VISITS.get() + 1);
                (*found == key).then_some(value)
            }
            _ => None,
        }
    }

    pub(crate) fn insert(&mut self, key: usize, value: T) {
        let Some((found, _)) = self.leaf(key) else {
            *self = Self::Leaf(key, value);
            return;
        };
        // Split at the highest differing bit. Every key below that point
        // takes the opposite branch to the new key.
        assert_ne!(found, key, "timer address already registered");
        let bit = 1 << (key ^ found).ilog2();
        let mut node = self;
        while matches!(node, Self::Branch(mask, _) if *mask > bit) {
            let Self::Branch(mask, children) = node else {
                unreachable!()
            };
            node = &mut children[usize::from(key & *mask != 0)];
        }
        let mut children = Box::new([std::mem::take(node), Self::Leaf(key, value)]);
        if key & bit == 0 {
            children.swap(0, 1);
        }
        *node = Self::Branch(bit, children);
    }

    pub(crate) fn remove(&mut self, key: usize) -> Option<T> {
        match self {
            Self::Leaf(found, _) => {
                #[cfg(test)]
                ENTRY_VISITS.set(ENTRY_VISITS.get() + 1);
                if *found != key {
                    return None;
                }
                let Self::Leaf(_, value) = std::mem::take(self) else {
                    unreachable!()
                };
                Some(value)
            }
            Self::Branch(bit, children) => {
                let side = usize::from(key & *bit != 0);
                let value = children[side].remove(key)?;
                if matches!(children[side], Self::Empty) {
                    *self = std::mem::take(&mut children[1 - side]);
                }
                Some(value)
            }
            Self::Empty => None,
        }
    }

    pub(crate) fn visit(&self, f: &mut impl FnMut(usize, &T)) {
        match self {
            Self::Empty => {}
            Self::Leaf(key, value) => {
                #[cfg(test)]
                ENTRY_VISITS.set(ENTRY_VISITS.get() + 1);
                f(*key, value);
            }
            Self::Branch(_, children) => {
                children[0].visit(f);
                children[1].visit(f);
            }
        }
    }
}
