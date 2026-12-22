use super::ChannelCore;
#[cfg(not(target_arch = "wasm32"))]
use std::sync::Arc;

impl ChannelCore {
    pub(crate) fn is_delivery(&self) -> bool {
        #[cfg(not(target_arch = "wasm32"))]
        {
            self.delivery.is_some()
        }
        #[cfg(target_arch = "wasm32")]
        {
            false
        }
    }

    /// A pipe whose content a native library delivers.
    #[cfg(not(target_arch = "wasm32"))]
    pub(crate) fn delivering(
        capacity: usize,
        delivery: Arc<crate::stream::library::Delivery>,
    ) -> Self {
        let mut core = Self::new(capacity);
        core.delivery = Some(delivery);
        core
    }

    /// The last sink of content a library delivers goes unfinished: the
    /// content ends after what was accepted of it, before its end.
    #[cfg(not(target_arch = "wasm32"))]
    pub(crate) fn leave_unfinished(&self) {
        if self.delivery.is_some() && self.locked().sink_handles == 1 {
            self.fault_close(0);
        }
    }

    /// An in-memory pipe finishes as soon as it closes. A library-backed pipe
    /// also waits for acknowledgement of its final delivery.
    #[cfg(not(target_arch = "wasm32"))]
    pub(crate) fn settle(&self, finish: &Arc<crate::async_io::HewAsyncIo>) {
        if let Some(delivery) = &self.delivery {
            if self.locked().sink_fault {
                delivery.release();
            }
            delivery.settle(finish);
        } else {
            finish.complete(Ok(crate::async_io::IoValue::Count(0)));
        }
    }
}
