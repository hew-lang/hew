//! External contracts for ordinary vectors. No vector operation is replaced.
use hew_cabi::value::HewValueLayout;
use std::{ffi::c_void, ptr};

pub mod code_owner {
    use hew_cabi::code::HewCodeLeaseSlot;
    pub struct CodeRoot;
    impl CodeRoot {
        pub unsafe fn retain_for_carrier(slot: *const HewCodeLeaseSlot) {
            assert!(
                slot.is_null(),
                "vector: executable leases outside this proof"
            );
        }
        pub unsafe fn take(slot: *const HewCodeLeaseSlot) -> Self {
            Self::retain_for_carrier(slot);
            Self
        }
        pub unsafe fn acquire(slot: *const HewCodeLeaseSlot) -> Self {
            Self::take(slot)
        }
    }
}

pub mod owned_value_budget {
    use super::*;
    #[derive(Clone)]
    pub struct ValueOwner;
    pub struct ManagedStorage {
        pub identity: usize,
        pub bytes: u64,
    }
    pub struct BackingChange;
    pub struct DetachPermit;
    pub struct SharedRelease;
    pub fn with_value_owner<R>(owner: &Option<ValueOwner>, run: impl FnOnce() -> R) -> R {
        assert!(owner.is_none(), "vector: quota path outside proof");
        run()
    }
    pub unsafe fn charge_built_vector(_: &ValueOwner, _: *const hew_cabi::vec::HewVec) {
        panic!("vector: quota path outside proof")
    }
    pub mod copying {
        use super::*;
        pub fn copying<R>(
            permit: &mut Option<materialize::MaterializationPermit>,
            copy: impl FnOnce() -> R,
        ) -> R {
            assert!(permit.is_none(), "vector: quota path outside proof");
            copy()
        }
        pub fn outside_copy<R>(run: impl FnOnce() -> R) -> R {
            run()
        }
        pub unsafe fn abandon_value(slot: *const c_void, layout: HewValueLayout) {
            crate::vec::release_abandoned_value(slot, layout);
        }
    }
    pub unsafe fn prepare_vector_detach(
        _: &ValueOwner,
        _: *const hew_cabi::vec::HewVec,
        _: usize,
    ) -> Result<DetachPermit, i32> {
        panic!("vector: quota path outside proof")
    }
    pub unsafe fn prepare_shared_vector_release(
        _: &ValueOwner,
        _: *const hew_cabi::vec::HewVec,
    ) -> SharedRelease {
        panic!("vector: quota path outside proof")
    }
    impl SharedRelease {
        pub fn commit(self) {
            panic!("vector: quota path outside proof")
        }
    }
    impl DetachPermit {
        pub fn copying<R>(&mut self, _: impl FnOnce() -> R) -> R {
            panic!("vector: quota path outside proof")
        }
        pub unsafe fn commit_vector(self, _: *const hew_cabi::vec::HewVec) -> Result<(), i32> {
            panic!("vector: quota path outside proof")
        }
    }
    pub struct ClonePermit;
    pub type StorageReservation = ClonePermit;
    pub fn has_live_owners() -> bool {
        false
    }
    pub fn current_owner() -> Option<ValueOwner> {
        None
    }
    impl ValueOwner {
        pub fn reserve_new(&self, _: u64) -> Result<StorageReservation, ()> {
            panic!("vector: quota path outside proof")
        }
        pub fn prepare_backing_change(
            &self,
            _: Option<ManagedStorage>,
            _: u64,
            _: bool,
        ) -> Result<BackingChange, ()> {
            panic!("vector: quota path outside proof")
        }
        pub fn release_backing(&self, _: *mut c_void, _: u64) {
            panic!("vector: quota path outside proof")
        }
        pub unsafe fn reserve_materialization(
            &self,
            _: u64,
            _: &[(&HewValueLayout, *const c_void, u64)],
        ) -> Result<ClonePermit, i32> {
            panic!("vector: quota path outside proof")
        }
        pub unsafe fn reserve_clone(
            &self,
            _: &HewValueLayout,
            _: *const c_void,
        ) -> Result<ClonePermit, i32> {
            panic!("vector: quota path outside proof")
        }
    }
    impl BackingChange {
        pub fn commit(self, _: usize) {
            panic!("vector: quota path outside proof")
        }
    }
    impl ClonePermit {
        pub fn commit(self, _: &[ManagedStorage]) {
            panic!("vector: quota path outside proof")
        }
        pub fn copying<R>(&mut self, _: impl FnOnce() -> R) -> R {
            panic!("vector: quota path outside proof")
        }
        pub unsafe fn commit_elements(
            self,
            _: *const hew_cabi::vec::HewVec,
            _: usize,
        ) -> Result<(), i32> {
            panic!("vector: quota path outside proof")
        }
        pub unsafe fn commit_copy(self, _: &HewValueLayout, _: *mut c_void) -> Result<(), i32> {
            panic!("vector: quota path outside proof")
        }
    }
    pub mod visit {
        pub fn slot_bytes(_: &super::HewValueLayout) -> Result<u64, i32> {
            panic!("vector: quota path outside proof")
        }
    }
    pub mod materialize {
        use super::*;
        pub struct HewManagedInput<'a> {
            pub layout: &'a HewValueLayout,
            pub slot: *const c_void,
            pub copies: u64,
            pub consume: u8,
        }
        pub struct MaterializationPermit;
        pub unsafe fn invocation_owner(
            state: *const crate::coro_state::HewCoroState,
        ) -> Option<ValueOwner> {
            assert!(state.is_null(), "vector: managed invocation outside proof");
            current_owner()
        }
        impl MaterializationPermit {
            pub fn copying<R>(&mut self, _: impl FnOnce() -> R) -> R {
                panic!("vector: quota path outside proof")
            }
            pub unsafe fn prepare(
                _: ValueOwner,
                _: u64,
                _: &[HewManagedInput<'_>],
            ) -> Result<Self, i32> {
                panic!("vector: quota path outside proof")
            }
            pub unsafe fn commit_copy(self, _: &HewValueLayout, _: *mut c_void) -> Result<(), i32> {
                panic!("vector: quota path outside proof")
            }
        }
    }
}

// Asynchronous `release_start` finalizers are outside this proof: `detached`
// refuses them, so the actor cleanup inbox and local driver fail closed.
pub struct NativeActor {
    pub cleanup: NativeCleanup,
}
pub struct NativeCleanup {
    pub value_owner: Option<owned_value_budget::ValueOwner>,
}
impl NativeCleanup {
    pub fn register(&self) -> bool {
        panic!("vector: asynchronous finalizer outside proof")
    }
    pub fn enqueue(&self, _: *mut release_walker::HewReleaseCursor) {
        panic!("vector: asynchronous finalizer outside proof")
    }
}

pub mod bytes {
    pub use crate::bytes_value::BytesTriple;
    pub unsafe fn release_owned(_: *mut u8, _: Option<&super::owned_value_budget::ValueOwner>) {
        panic!("vector: bytes release outside proof")
    }
}
pub mod string {
    use hew_cabi::string::HewString;
    pub unsafe fn release_owned(
        _: *mut HewString,
        _: Option<&super::owned_value_budget::ValueOwner>,
    ) {
        panic!("vector: String release outside proof")
    }
    pub unsafe fn hew_string_clone(_: *const HewString) -> *mut HewString {
        panic!("vector: String callbacks outside proof")
    }
    pub unsafe fn hew_string_drop(_: *mut HewString) {
        panic!("vector: String callbacks outside proof")
    }
    pub unsafe fn hew_string_equals(_: *const HewString, _: *const HewString) -> i32 {
        panic!("vector: String callbacks outside proof")
    }
}
pub mod layout_intrinsics {
    use hew_cabi::{
        string::HewString,
        value::{HewTypeOwnershipKind, HewValueLayout},
    };
    use std::ffi::c_void;

    unsafe extern "C-unwind" fn string_drop(_: *mut c_void) {
        panic!("vector: String layout drop outside proof")
    }

    unsafe extern "C" fn string_clone(_: *const c_void, _: *mut c_void) -> i32 {
        panic!("vector: String layout clone outside proof")
    }

    #[allow(non_upper_case_globals)]
    pub static hew_layout_val_string: HewValueLayout = HewValueLayout {
        code_owner: std::ptr::null(),
        managed: std::ptr::null(),
        release_start: None,
        size: std::mem::size_of::<*const HewString>(),
        align: std::mem::align_of::<*const HewString>(),
        ownership_kind: HewTypeOwnershipKind::String,
        release_flags: 0,
        drop_fn: Some(string_drop),
        clone_fn: Some(string_clone),
    };

    unsafe extern "C-unwind" fn bytes_drop(_: *mut c_void) {
        panic!("vector: bytes layout drop outside proof")
    }

    #[allow(non_upper_case_globals)]
    pub static hew_layout_val_bytes: HewValueLayout = HewValueLayout {
        code_owner: std::ptr::null(),
        managed: std::ptr::null(),
        release_start: None,
        size: std::mem::size_of::<crate::bytes_value::BytesTriple>(),
        align: std::mem::align_of::<crate::bytes_value::BytesTriple>(),
        ownership_kind: HewTypeOwnershipKind::LayoutManaged,
        release_flags: 0,
        drop_fn: Some(bytes_drop),
        clone_fn: None,
    };

    macro_rules! plain {
        ($name:ident, $ty:ty) => {
            #[allow(non_upper_case_globals)]
            pub static $name: HewValueLayout = HewValueLayout {
                code_owner: std::ptr::null(),
                managed: std::ptr::null(),
                release_start: None,
                size: std::mem::size_of::<$ty>(),
                align: std::mem::align_of::<$ty>(),
                ownership_kind: HewTypeOwnershipKind::Plain,
                release_flags: 0,
                drop_fn: None,
                clone_fn: None,
            };
        };
    }

    plain!(hew_layout_val_i32, i32);
    plain!(hew_layout_val_i64, i64);
    plain!(hew_layout_val_f64, f64);
}
pub mod trait_object {
    pub unsafe fn hew_dyn_box_free(_: *mut u8, _: usize, _: usize) {
        panic!("vector: closure pairs outside proof")
    }
}

// Cursor boundary: detach moves bytes into stable storage; join preserves
// owners; synchronous consumption drops each once. The runtime's generic
// release walker is outside this component proof. Unsupported paths fail.
pub mod release_walker {
    use super::*;
    pub(crate) use crate::direct_drop::{release_or_detach, StackSlot};
    use hew_cabi::{string::HewString, vec::HewVec};
    // The executed histories hold few elements, so a step takes fewer still.
    pub const STEP_ELEMENTS: usize = if cfg!(kani) { 64 } else { 2 };
    pub enum ReleaseItem {
        Vector {
            vec: *mut HewVec,
        },
        VectorStorage {
            vec: *mut HewVec,
        },
        VectorElements {
            vec: *mut HewVec,
            next: usize,
            end: usize,
        },
        Value {
            slot: *mut c_void,
            layout: HewValueLayout,
        },
        String {
            value: *mut HewString,
        },
    }
    #[repr(C)]
    #[derive(Clone, Copy)]
    struct Held {
        resource: *mut c_void,
        scalar: u64,
        // Executed histories also release an owner of this larger size.
        #[cfg(not(kani))]
        rest: [u8; 120],
    }
    // Kani's loop bound; executed histories hold more elements at once.
    const BOUND: usize = if cfg!(kani) { 4 } else { 64 };
    pub struct HewReleaseCursor {
        slots: [Held; BOUND],
        len: usize,
        #[cfg(not(kani))]
        drop_fn: Option<hew_cabi::value::HewValueDropThunk>,
    }
    impl HewReleaseCursor {
        fn empty() -> Self {
            Self {
                slots: [Held {
                    resource: ptr::null_mut(),
                    scalar: 0,
                    #[cfg(not(kani))]
                    rest: [0; 120],
                }; BOUND],
                len: 0,
                #[cfg(not(kani))]
                drop_fn: None,
            }
        }
        pub fn new(pending: Vec<ReleaseItem>) -> *mut Self {
            assert!(pending.is_empty(), "vector: unmodeled release cursor");
            ptr::null_mut()
        }
        pub unsafe fn detached(slot: *const c_void, layout: HewValueLayout) -> *mut Self {
            const OWNER: usize = std::mem::offset_of!(Held, scalar) + 8;
            assert!(
                layout.size == OWNER || layout.size == std::mem::size_of::<Held>(),
                "vector: unsupported release payload"
            );
            assert_eq!(
                layout.align,
                std::mem::align_of::<Held>(),
                "vector: unsupported release alignment"
            );
            assert!(
                layout.release_start.is_none(),
                "vector: asynchronous finalizer outside proof"
            );
            #[cfg(kani)]
            assert!(
                layout.drop_fn.is_some_and(|f| std::ptr::fn_addr_eq(
                    f,
                    crate::vec::formal_vectors::drop_element
                        as unsafe extern "C-unwind" fn(*mut c_void)
                )),
                "vector: wrong release recipe"
            );
            let mut cursor = Self::empty();
            #[cfg(kani)]
            {
                cursor.slots[0] = slot.cast::<Held>().read();
            }
            #[cfg(not(kani))]
            ptr::copy_nonoverlapping(
                slot.cast::<u8>(),
                (&raw mut cursor.slots[0]).cast(),
                layout.size,
            );
            cursor.len = 1;
            #[cfg(not(kani))]
            {
                cursor.drop_fn = layout.drop_fn;
            }
            Box::into_raw(Box::new(cursor))
        }
        pub unsafe fn join(cursors: Vec<*mut Self>) -> *mut Self {
            let mut result = Self::empty();
            for cursor in cursors {
                if !cursor.is_null() {
                    let cursor = Box::from_raw(cursor);
                    for i in 0..cursor.len {
                        assert!(result.len < BOUND, "vector: release scenario exceeds bound");
                        result.slots[result.len] = cursor.slots[i];
                        result.len += 1;
                    }
                    #[cfg(not(kani))]
                    {
                        result.drop_fn = cursor.drop_fn;
                    }
                }
            }
            if result.len == 0 {
                ptr::null_mut()
            } else {
                Box::into_raw(Box::new(result))
            }
        }
    }
    // Walker boundary: a step's items run last in, first out, and each value is
    // released once. The steps that expand a vector are the runtime's own.
    #[cfg(not(kani))]
    pub unsafe fn release_now(item: ReleaseItem) {
        let mut pending = vec![item];
        while let Some(item) = pending.pop() {
            match item {
                ReleaseItem::Vector { vec } => crate::vec::expand_vector(vec, &mut pending),
                ReleaseItem::VectorElements { vec, next, end } => {
                    crate::vec::release_element_chunk(vec, next, end, &mut pending);
                }
                ReleaseItem::VectorStorage { vec } => crate::vec::free_vector_storage(vec),
                ReleaseItem::Value { slot, layout } => {
                    layout.drop_fn.expect("vector: owned release recipe")(slot);
                }
                ReleaseItem::String { .. } => panic!("vector: String callbacks outside proof"),
            }
        }
    }
    #[cfg(kani)]
    pub unsafe fn release_now(_: ReleaseItem) {
        panic!("vector: generic release walker outside proof")
    }
    pub unsafe fn release_deferred(item: ReleaseItem) {
        release_now(item);
    }
    pub unsafe extern "C-unwind" fn hew_release_sync(cursor: *mut HewReleaseCursor) {
        if !cursor.is_null() {
            let mut cursor = Box::from_raw(cursor);
            for i in 0..cursor.len {
                #[cfg(kani)]
                let release = crate::vec::formal_vectors::drop_element;
                #[cfg(not(kani))]
                let release = cursor.drop_fn.expect("vector: owned release recipe");
                release((&raw mut cursor.slots[i]).cast());
            }
        }
    }
}

pub mod abandoned_release {
    use super::release_walker::HewReleaseCursor;

    pub unsafe fn release_abandoned(_: *mut HewReleaseCursor) {
        panic!("vector: asynchronous finalizer outside proof")
    }
}
