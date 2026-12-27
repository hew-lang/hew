//! Address map for the one-, two- and three-entry timer histories.
#[derive(Debug)]
pub(crate) struct Live<T>([*mut T; 3]);

impl<T> Default for Live<T> {
    fn default() -> Self {
        Self([std::ptr::null_mut(); 3])
    }
}

impl<T> Live<T> {
    fn position(&self, key: usize) -> Option<usize> {
        if key == 0 {
            None
        } else if self.0[0] as usize == key {
            Some(0)
        } else if self.0[1] as usize == key {
            Some(1)
        } else if self.0[2] as usize == key {
            Some(2)
        } else {
            None
        }
    }

    pub(crate) fn insert(&mut self, key: usize, node: *mut T) {
        assert!(!node.is_null() && key == node as usize && self.position(key).is_none());
        let i = if self.0[0].is_null() {
            0
        } else if self.0[1].is_null() {
            1
        } else {
            2
        };
        assert!(self.0[i].is_null());
        self.0[i] = node;
    }

    pub(crate) fn get(&self, key: usize) -> Option<&*mut T> {
        Some(&self.0[self.position(key)?])
    }

    pub(crate) fn remove(&mut self, key: usize) -> Option<*mut T> {
        let i = self.position(key)?;
        Some(std::mem::replace(&mut self.0[i], std::ptr::null_mut()))
    }
}

// The index treats its generic values as opaque. Distinct tags distinguish
// every permutation of the three live pointers. Registration only inserts,
// the one-node and three-node removal histories erase at most one key.
#[cfg(feature = "timer")]
mod contract {
    use super::Live;
    use crate::timer_kernel::Index;
    use Index::{Branch, Leaf};

    fn unexpected_panic(_: std::fmt::Arguments<'_>) -> ! {
        assert!(false, "wheel: unexpected index panic");
        loop {}
    }

    // The wheel always registers a non-null, fresh Box under its own
    // address (timer_wheel_schedule_handle_inner). Live::insert also checks
    // those premises at every use. No address is dereferenced by either map.
    #[kani::proof]
    fn timer_index_projection() {
        let keys: [usize; 3] = kani::any();
        let [a, b, c] = keys;
        if a == 0 || b == 0 || c == 0 || a == b || b == c || a == c {
            return;
        }
        let mut m = Live::<u8>::default();
        let node = std::ptr::without_provenance_mut;
        m.insert(a, node(a));
        if kani::any() {
            assert_eq!(m.get(a), Some(&node(a)));
            assert_eq!(m.remove(a), Some(node(a)));
            assert_eq!(m.get(a), None);
            kani::cover!();
            return;
        }
        m.insert(b, node(b));
        assert_eq!(m.get(a), Some(&node(a)));
        assert_eq!(m.get(b), Some(&node(b)));
        m.insert(c, node(c));
        let key = keys[usize::from(kani::any::<u8>() % 3)];
        assert_eq!(m.get(key), Some(&node(key)));
        assert_eq!(m.remove(key), Some(node(key)));
        assert_eq!(m.get(key), None);
        kani::cover!();
    }

    #[kani::proof]
    #[kani::unwind(3)]
    #[kani::stub(core::panicking::panic_fmt, unexpected_panic)]
    fn timer_index_inserts() {
        let [a, b, c]: [usize; 3] = kani::any();
        let mut m = Index::default();
        m.insert(a, 1u8);
        assert_eq!(m.get(a), Some(&1));
        if a == b {
            return;
        }
        m.insert(b, 2);
        assert_eq!(m.get(a), Some(&1));
        assert_eq!(m.get(b), Some(&2));
        if b == c || a == c {
            return;
        }
        m.insert(c, 3);
        let target = kani::any::<u8>() % 3;
        let key = [a, b, c][target as usize];
        assert_eq!(m.get(key), Some(&(target + 1)));
        let Branch(top, ref pair) = m else {
            panic!("wheel: missing index branch")
        };
        let (sub, children) = match &**pair {
            [Branch(sub, children), Leaf(..)] | [Leaf(..), Branch(sub, children)] => {
                (*sub, children)
            }
            _ => panic!("wheel: expected one inner branch"),
        };
        assert!(matches!(&**children, [Leaf(..), Leaf(..)]));
        assert!(sub.is_power_of_two() && top.is_power_of_two() && sub < top);
        kani::cover!(target == 2);
    }

    #[kani::proof]
    #[kani::unwind(3)]
    #[kani::stub(core::panicking::panic_fmt, unexpected_panic)]
    fn timer_index_removes() {
        let [a, b, c]: [usize; 3] = kani::any();
        let bit = 1usize << (kani::any::<u8>() % usize::BITS as u8);
        let sub = 1usize << (kani::any::<u8>() % usize::BITS as u8);
        // Name the singleton a, then the zero and one children b and c.
        let left = a & bit == 0;
        if sub >= bit
            || (b & bit == 0) == left
            || (c & bit == 0) == left
            || b & sub != 0
            || c & sub == 0
        {
            return;
        }
        let branch = Branch(sub, Box::new([Leaf(b, 2u8), Leaf(c, 3)]));
        let pair = if left {
            [Leaf(a, 1), branch]
        } else {
            [branch, Leaf(a, 1)]
        };
        let mut m = Branch(bit, Box::new(pair));
        let target = kani::any::<u8>() % 3;
        let key = [a, b, c][target as usize];
        assert_eq!(m.remove(key), Some(target + 1));
        assert_eq!(m.get(key), None);
        kani::cover!(left && target == 2);
        kani::cover!(!left && target == 1);
    }

    #[kani::proof]
    #[kani::unwind(3)]
    #[kani::stub(core::panicking::panic_fmt, unexpected_panic)]
    fn timer_index_removes_only_entry() {
        let key: usize = kani::any();
        let mut m = Index::default();
        m.insert(key, 1u8);
        assert_eq!(m.remove(key), Some(1));
        assert_eq!(m.get(key), None);
    }
}
