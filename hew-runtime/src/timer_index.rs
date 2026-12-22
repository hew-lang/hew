//! A compressed binary radix tree over addresses. Each branch tests a lower
//! bit than its parent, so even a worst-case insertion or removal takes at
//! most two pointer-width traversals. No resize copies unrelated timers.
//! Every branch has two children, keeping storage linear in live entries.

use std::mem::ManuallyDrop;

// Count actual timer and owner records inspected. Branches carry no records
// and each descent tests at most usize::BITS distinct bits.
#[cfg(test)]
thread_local! {
    pub(crate) static ENTRY_VISITS: std::cell::Cell<usize> = const { std::cell::Cell::new(0) };
}

#[derive(Debug, Default)]
enum Node<T> {
    #[default]
    Empty,
    Leaf(usize, T),
    Branch(usize, ManuallyDrop<Box<[Self; 2]>>),
}

#[derive(Debug)]
pub(crate) struct RadixIndex<T>(Node<T>);

impl<T> Default for RadixIndex<T> {
    fn default() -> Self {
        Self::new()
    }
}

impl<T> RadixIndex<T> {
    pub(crate) const fn new() -> Self {
        Self(Node::Empty)
    }

    pub(crate) fn is_empty(&self) -> bool {
        matches!(self.0, Node::Empty)
    }

    fn leaf(&self, key: usize) -> Option<(usize, &T)> {
        let mut node = &self.0;
        while let Node::Branch(bit, children) = node {
            node = &children[usize::from(key & bit != 0)];
        }
        match node {
            Node::Leaf(found, value) => {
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
        let mut node = &mut self.0;
        while let Node::Branch(bit, children) = node {
            node = &mut children[usize::from(key & *bit != 0)];
        }
        match node {
            Node::Leaf(found, value) => {
                #[cfg(test)]
                ENTRY_VISITS.set(ENTRY_VISITS.get() + 1);
                (*found == key).then_some(value)
            }
            _ => None,
        }
    }

    pub(crate) fn insert(&mut self, key: usize, value: T) {
        let Some((found, _)) = self.leaf(key) else {
            self.0 = Node::Leaf(key, value);
            return;
        };
        // Split at the highest differing bit. Every key below that point
        // takes the opposite branch to the new key.
        assert_ne!(found, key, "timer address already registered");
        let bit = 1 << (key ^ found).ilog2();
        let mut node = &mut self.0;
        while matches!(node, Node::Branch(mask, _) if *mask > bit) {
            let Node::Branch(mask, children) = node else {
                unreachable!()
            };
            node = &mut children[usize::from(key & *mask != 0)];
        }
        let mut children = Box::new([std::mem::take(node), Node::Leaf(key, value)]);
        if key & bit == 0 {
            children.swap(0, 1);
        }
        *node = Node::Branch(bit, ManuallyDrop::new(children));
    }

    pub(crate) fn remove(&mut self, key: usize) -> Option<T> {
        let mut node = &mut self.0;
        loop {
            match node {
                Node::Empty => return None,
                Node::Leaf(found, _) => {
                    #[cfg(test)]
                    ENTRY_VISITS.set(ENTRY_VISITS.get() + 1);
                    if *found != key {
                        return None;
                    }
                    let Node::Leaf(_, value) = std::mem::take(node) else {
                        unreachable!()
                    };
                    return Some(value);
                }
                Node::Branch(bit, children) => {
                    let side = usize::from(key & *bit != 0);
                    if let Node::Leaf(found, _) = &children[side] {
                        #[cfg(test)]
                        ENTRY_VISITS.set(ENTRY_VISITS.get() + 1);
                        if *found != key {
                            return None;
                        }
                        let Node::Branch(_, children) = std::mem::take(node) else {
                            unreachable!()
                        };
                        let [c0, c1] = *ManuallyDrop::into_inner(children);
                        let (removed, sibling) = if side == 0 { (c0, c1) } else { (c1, c0) };
                        *node = sibling;
                        let Node::Leaf(_, value) = removed else {
                            unreachable!()
                        };
                        return Some(value);
                    }
                }
            }
            let Node::Branch(bit, children) = node else {
                unreachable!()
            };
            let side = usize::from(key & *bit != 0);
            node = &mut children[side];
        }
    }

    pub(crate) fn visit(&self, f: &mut impl FnMut(usize, &T)) {
        // Every branch tests a strictly lower bit than its parent, so the DFS
        // stack holds at most `usize::BITS` pending right subtrees.
        let mut pending = [&Node::Empty; usize::BITS as usize];
        let mut len = 0usize;
        let mut cur = &self.0;
        loop {
            match cur {
                Node::Branch(_, children) => {
                    pending[len] = &children[1];
                    len += 1;
                    cur = &children[0];
                }
                Node::Leaf(key, value) => {
                    #[cfg(test)]
                    ENTRY_VISITS.set(ENTRY_VISITS.get() + 1);
                    f(*key, value);
                    if len == 0 {
                        return;
                    }
                    len -= 1;
                    cur = pending[len];
                }
                Node::Empty => {
                    if len == 0 {
                        return;
                    }
                    len -= 1;
                    cur = pending[len];
                }
            }
        }
    }
}

impl<T> Drop for RadixIndex<T> {
    fn drop(&mut self) {
        let Node::Branch(_, children) = std::mem::take(&mut self.0) else {
            return;
        };
        // Every branch tests a strictly lower bit than its parent, so at most
        // `usize::BITS - 1` right-hand branches wait on the stack at once.
        let mut pending = [std::ptr::null_mut::<[Node<T>; 2]>(); usize::BITS as usize];
        let mut len = 0usize;
        let mut current = Box::into_raw(ManuallyDrop::into_inner(children));
        while !current.is_null() {
            // SAFETY: `current` was extracted from an owned `Box<[Node<T>; 2]>`
            // removed from `self` and is freed exactly once here.
            let [left, right] = *unsafe { Box::from_raw(current) };
            if let Node::Branch(_, next) = right {
                pending[len] = Box::into_raw(ManuallyDrop::into_inner(next));
                len += 1;
            }
            current = match left {
                Node::Branch(_, next) => Box::into_raw(ManuallyDrop::into_inner(next)),
                _ => {
                    if len > 0 {
                        len -= 1;
                        pending[len]
                    } else {
                        std::ptr::null_mut()
                    }
                }
            };
        }
    }
}

#[cfg(not(all(kani, hew_protocol_host)))]
pub(crate) type Index<T> = RadixIndex<T>;

/// Bounded flat address map used by Kani timer-wheel and timer-entry proofs.
///
/// The wheel and entry harnesses insert at most three entries and check bucket
/// links, generation identity and payload ownership. Modelling `Live` with a
/// fixed unrolled table avoids multiplying those pointer graphs by the radix
/// tree's heap-allocated branch nodes and 64-bit `ilog2` bit-splits in CBMC,
/// while preserving the exact map contract (including duplicate-key rejection
/// and fail-closed overflow). `RadixIndex` itself is verified separately
/// against this same contract over arbitrary 64-bit keys.
#[cfg(all(kani, hew_protocol_host))]
#[derive(Debug)]
pub(crate) struct Index<T> {
    slots: [Option<(usize, T)>; 4],
}

#[cfg(all(kani, hew_protocol_host))]
impl<T> Default for Index<T> {
    fn default() -> Self {
        Self::new()
    }
}

#[cfg(all(kani, hew_protocol_host))]
impl<T> Index<T> {
    pub(crate) const fn new() -> Self {
        Self {
            slots: [None, None, None, None],
        }
    }

    pub(crate) fn is_empty(&self) -> bool {
        self.slots[0].is_none()
            && self.slots[1].is_none()
            && self.slots[2].is_none()
            && self.slots[3].is_none()
    }

    pub(crate) fn get(&self, key: usize) -> Option<&T> {
        if let Some((k, v)) = &self.slots[0] {
            if *k == key {
                return Some(v);
            }
        }
        if let Some((k, v)) = &self.slots[1] {
            if *k == key {
                return Some(v);
            }
        }
        if let Some((k, v)) = &self.slots[2] {
            if *k == key {
                return Some(v);
            }
        }
        if let Some((k, v)) = &self.slots[3] {
            if *k == key {
                return Some(v);
            }
        }
        None
    }

    pub(crate) fn get_mut(&mut self, key: usize) -> Option<&mut T> {
        let [s0, s1, s2, s3] = &mut self.slots;
        if let Some((k, v)) = s0 {
            if *k == key {
                return Some(v);
            }
        }
        if let Some((k, v)) = s1 {
            if *k == key {
                return Some(v);
            }
        }
        if let Some((k, v)) = s2 {
            if *k == key {
                return Some(v);
            }
        }
        if let Some((k, v)) = s3 {
            if *k == key {
                return Some(v);
            }
        }
        None
    }

    pub(crate) fn insert(&mut self, key: usize, value: T) {
        assert!(self.get(key).is_none(), "timer address already registered");
        if self.slots[0].is_none() {
            self.slots[0] = Some((key, value));
        } else if self.slots[1].is_none() {
            self.slots[1] = Some((key, value));
        } else if self.slots[2].is_none() {
            self.slots[2] = Some((key, value));
        } else if self.slots[3].is_none() {
            self.slots[3] = Some((key, value));
        } else {
            panic!("kani timer index capacity exceeded");
        }
    }

    pub(crate) fn remove(&mut self, key: usize) -> Option<T> {
        if matches!(self.slots[0], Some((k, _)) if k == key) {
            return self.slots[0].take().map(|(_, v)| v);
        }
        if matches!(self.slots[1], Some((k, _)) if k == key) {
            return self.slots[1].take().map(|(_, v)| v);
        }
        if matches!(self.slots[2], Some((k, _)) if k == key) {
            return self.slots[2].take().map(|(_, v)| v);
        }
        if matches!(self.slots[3], Some((k, _)) if k == key) {
            return self.slots[3].take().map(|(_, v)| v);
        }
        None
    }

    pub(crate) fn visit(&self, f: &mut impl FnMut(usize, &T)) {
        if let Some((k, v)) = &self.slots[0] {
            f(*k, v);
        }
        if let Some((k, v)) = &self.slots[1] {
            f(*k, v);
        }
        if let Some((k, v)) = &self.slots[2] {
            f(*k, v);
        }
        if let Some((k, v)) = &self.slots[3] {
            f(*k, v);
        }
    }
}
