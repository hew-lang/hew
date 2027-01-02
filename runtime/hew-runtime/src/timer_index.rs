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

/// Detached branches still to free. Every branch tests a strictly lower bit
/// than its parent, so at most `usize::BITS` wait at once.
struct Pending<T> {
    branches: [*mut [Node<T>; 2]; usize::BITS as usize],
    len: usize,
}

impl<T> Pending<T> {
    /// Queue a branch; hand back anything else for its owner to drop.
    fn detach(&mut self, node: Node<T>) -> Node<T> {
        let Node::Branch(_, children) = node else {
            return node;
        };
        self.branches[self.len] = Box::into_raw(ManuallyDrop::into_inner(children));
        self.len += 1;
        Node::Empty
    }

    fn drain(&mut self) {
        /// A panicking value destructor still releases the other entries.
        struct Resume<'a, T>(&'a mut Pending<T>);
        impl<T> Drop for Resume<'_, T> {
            fn drop(&mut self) {
                self.0.drain();
            }
        }
        while self.len > 0 {
            self.len -= 1;
            // SAFETY: `detach` took this pointer from an owned box, and the
            // slot is popped before the box is rebuilt.
            let [left, right] = *unsafe { Box::from_raw(self.branches[self.len]) };
            let leaves = (self.detach(right), self.detach(left));
            let resume = Resume(self);
            drop(leaves);
            std::mem::forget(resume);
        }
    }
}

impl<T> Drop for RadixIndex<T> {
    fn drop(&mut self) {
        let mut pending = Pending {
            branches: [std::ptr::null_mut(); usize::BITS as usize],
            len: 0,
        };
        let leaf = pending.detach(std::mem::take(&mut self.0));
        pending.drain();
        drop(leaf);
    }
}

#[cfg(not(all(kani, hew_protocol_host)))]
pub(crate) type Index<T> = RadixIndex<T>;

/// Four-slot stand-in for the radix tree in the Kani timer wheel and entry
/// proofs. The runtime and the Loom models use `RadixIndex`.
///
/// Those proofs hold at most three entries and check bucket links, generation
/// identity and payload ownership; the tree's boxed branches and `ilog2` splits
/// would multiply each of their states. The stand-in is written to the same
/// contract, duplicate keys included, except that it visits entries in slot
/// order rather than key order and panics on a fifth. No proof relates the two:
/// separate harnesses check `RadixIndex` itself for up to three keys of any
/// width and four keys below eight (`proofs/runtime_protocols/README.md`).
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

#[cfg(test)]
mod tests {
    use super::Index;
    use std::cell::RefCell;
    use std::collections::BTreeMap;
    use std::panic::{catch_unwind, AssertUnwindSafe};
    use std::rc::Rc;

    /// Records its key on drop; the armed key panics after recording.
    struct Token {
        key: usize,
        armed: Option<usize>,
        log: Rc<RefCell<Vec<usize>>>,
        heap: Box<usize>,
    }
    impl Drop for Token {
        fn drop(&mut self) {
            assert_eq!(*self.heap, self.key);
            self.log.borrow_mut().push(self.key);
            assert!(
                self.armed != Some(self.key) || std::thread::panicking(),
                "armed drop"
            );
        }
    }
    fn build(keys: &[usize], armed: Option<usize>) -> (Index<Token>, Rc<RefCell<Vec<usize>>>) {
        let log = Rc::new(RefCell::new(Vec::new()));
        let mut index = Index::default();
        for &key in keys {
            index.insert(
                key,
                Token {
                    key,
                    armed,
                    log: Rc::clone(&log),
                    heap: Box::new(key),
                },
            );
        }
        (index, log)
    }
    fn sorted(keys: &[usize]) -> Vec<usize> {
        let mut k = keys.to_vec();
        k.sort_unstable();
        k
    }
    fn left_spine() -> Vec<usize> {
        std::iter::once(0)
            .chain((0..usize::BITS).map(|b| 1 << b))
            .collect()
    }
    fn full_right_branches() -> Vec<usize> {
        let mut k = vec![0, 1];
        for b in 1..usize::BITS {
            k.extend([1 << b, (1 << b) + 1]);
        }
        k
    }
    fn shapes() -> Vec<Vec<usize>> {
        vec![
            vec![],
            vec![7],
            vec![0, usize::MAX],
            vec![0, 1, 4],
            vec![4, 5, 0],
            vec![0, 1, 4, 5],
            vec![8, 9, 12, 0, 3, 1],
            left_spine(),
            full_right_branches(),
            full_right_branches().iter().map(|k| !k).collect(),
        ]
    }

    #[test]
    fn drop_releases_every_value_once() {
        for keys in shapes() {
            let (index, log) = build(&keys, None);
            let mut seen = Vec::new();
            index.visit(&mut |k, t| {
                assert_eq!(k, t.key);
                seen.push(k);
            });
            assert_eq!(seen, sorted(&keys));
            drop(index);
            assert_eq!(sorted(&log.borrow()), sorted(&keys));
        }
    }

    #[test]
    fn removal_moves_one_value_and_keeps_the_rest() {
        for keys in shapes() {
            for &gone in &keys {
                if cfg!(miri) && keys.len() > 10 && gone % 5 != 0 {
                    continue;
                }
                let (mut index, log) = build(&keys, None);
                let miss = (0..=keys.len()).find(|k| !keys.contains(k)).unwrap();
                assert!(index.remove(miss).is_none());
                let value = index.remove(gone).unwrap();
                assert_eq!(value.key, gone);
                assert!(log.borrow().is_empty());
                assert!(index.remove(gone).is_none());
                for &k in &keys {
                    assert_eq!(index.get(k).map(|t| t.key), (k != gone).then_some(k));
                    assert_eq!(index.get_mut(k).map(|t| t.key), (k != gone).then_some(k));
                }
                index.insert(gone, value);
                drop(index);
                assert_eq!(sorted(&log.borrow()), sorted(&keys));
            }
        }
    }

    #[test]
    fn duplicate_key_panics_and_keeps_the_index() {
        let (mut index, log) = build(&[0, 1, 4], None);
        let twin = Token {
            key: 4,
            armed: None,
            log: Rc::clone(&log),
            heap: Box::new(4),
        };
        assert!(catch_unwind(AssertUnwindSafe(|| index.insert(4, twin))).is_err());
        assert_eq!(*log.borrow(), [4]);
        drop(index);
        assert_eq!(sorted(&log.borrow()), [0, 1, 4, 4]);
    }

    #[test]
    fn panicking_visitor_leaves_the_index_intact() {
        let (index, log) = build(&[0, 1, 4, 5], None);
        assert!(catch_unwind(AssertUnwindSafe(
            || index.visit(&mut |k, _| assert_ne!(k, 4))
        ))
        .is_err());
        drop(index);
        assert_eq!(sorted(&log.borrow()), [0, 1, 4, 5]);
    }

    #[test]
    fn panicking_value_drop_still_releases_the_others() {
        let mut lost = Vec::new();
        for keys in shapes().into_iter().filter(|k| k.len() < 10) {
            for &armed in &keys {
                let (index, log) = build(&keys, Some(armed));
                assert!(catch_unwind(AssertUnwindSafe(|| drop(index))).is_err());
                let dropped = sorted(&log.borrow());
                if dropped != sorted(&keys) {
                    lost.push((keys.clone(), armed, dropped));
                }
            }
        }
        assert!(lost.is_empty(), "(keys, panicking key, dropped): {lost:?}");
    }

    #[test]
    fn removed_value_whose_drop_panics_leaves_the_index_intact() {
        let (mut index, log) = build(&[0, 1, 4], Some(1));
        assert!(catch_unwind(AssertUnwindSafe(|| drop(index.remove(1)))).is_err());
        assert!(index.get(1).is_none());
        assert_eq!(index.get(0).unwrap().key, 0);
        assert_eq!(index.get(4).unwrap().key, 4);
        drop(index);
        assert_eq!(sorted(&log.borrow()), [0, 1, 4]);
    }

    #[test]
    fn random_histories_match_an_ordered_map() {
        let rounds = if cfg!(miri) { 600 } else { 200_000 };
        let (mut index, mut map) = (Index::default(), BTreeMap::new());
        let mut s = 0x9e37_79b9_7f4a_7c15_u64;
        for n in 0..rounds {
            s ^= s << 13;
            s ^= s >> 7;
            s ^= s << 17;
            // Clustered low bits plus full-width spread.
            let key = if s & 1 == 0 {
                (s >> 8) as usize & 31
            } else {
                1usize << ((s >> 8) % u64::from(usize::BITS))
            };
            if map.contains_key(&key) && s & 6 != 0 {
                assert_eq!(index.remove(key), map.remove(&key));
            } else if let std::collections::btree_map::Entry::Vacant(e) = map.entry(key) {
                index.insert(key, Box::new(n));
                e.insert(Box::new(n));
            }
            assert_eq!(index.get(key), map.get(&key));
            if n % 50 == 0 {
                let mut seen = Vec::new();
                index.visit(&mut |k, v| seen.push((k, v.clone())));
                assert!(seen.iter().map(|(k, v)| (k, v)).eq(map.iter()));
            }
        }
    }
}
