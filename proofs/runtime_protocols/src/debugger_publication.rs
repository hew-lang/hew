#[path = "../../../runtime/hew-runtime/src/runtime_sync.rs"]
mod production_sync;

use loom::{
    cell::UnsafeCell,
    sync::{
        atomic::{AtomicUsize, Ordering},
        Arc,
    },
    thread,
};
use production_sync::publication::SnapshotPublication;

struct Slot {
    publication: SnapshotPublication,
    record: UnsafeCell<usize>,
}

impl Slot {
    fn increment(&self, during_write: impl FnOnce()) -> usize {
        let mut published = 0;
        self.publication.try_publish(|| {
            during_write();
            self.record.with_mut(|p| {
                // SAFETY: the publisher holds the exclusive claim. Loom
                // checks this access against the competing publisher.
                unsafe { *p += 1 };
            });
            published = 1;
            true
        });
        published
    }
}

pub fn debugger_pointer_during_publication() {
    crate::loom_model(Some(2)).check(|| {
        let slot = Arc::new(Slot {
            publication: SnapshotPublication::default(),
            record: UnsafeCell::new(0),
        });
        let address = std::ptr::addr_of!(slot.record);
        assert!(slot.publication.published_ptr(address).is_null());
        assert_eq!(slot.increment(|| {}), 1);
        assert_eq!(slot.publication.published_ptr(address), address);

        let other = Arc::clone(&slot);
        // The independent phase counter advances monotonically. Two reads
        // of 1 bracket a query made while the writer holds its claim.
        let phase = Arc::new(AtomicUsize::new(0));
        let writer_phase = Arc::clone(&phase);
        let writer = thread::spawn(move || {
            other.increment(|| {
                writer_phase.store(1, Ordering::Release);
                writer_phase.store(2, Ordering::Release);
            })
        });
        let before = phase.load(Ordering::Acquire);
        let queried = slot.publication.published_ptr(address);
        if before == 1 && phase.load(Ordering::Acquire) == 1 {
            assert!(
                queried.is_null(),
                "debugger was offered storage during a write"
            );
        } else {
            assert!(queried.is_null() || queried == address);
        }
        let here = slot.increment(|| {});
        let there = writer.join().unwrap();
        assert!(here + there >= 1, "both publishers dropped their updates");
        assert_eq!(slot.publication.published_ptr(address), address);
        let copied = slot.publication.snapshot(|| {
            // SAFETY: the snapshot holds the exclusive claim.
            slot.record.with(|p| unsafe { *p })
        });
        assert_eq!(copied, 1 + here + there, "a publication was lost");

        slot.publication.try_publish(|| false);
        assert!(slot.publication.published_ptr(address).is_null());
    });
}
