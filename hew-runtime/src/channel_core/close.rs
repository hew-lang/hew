use super::ChannelCore;
#[cfg(not(target_arch = "wasm32"))]
use std::sync::Arc;

impl ChannelCore {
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

    /// How far a native library has come with this pipe's content.
    #[cfg(not(target_arch = "wasm32"))]
    pub(crate) fn delivery(&self) -> Option<&Arc<crate::stream::library::Delivery>> {
        self.delivery.as_ref()
    }

    /// The last sink of content a library delivers goes unfinished: the
    /// content ends after what was accepted of it, before its end.
    #[cfg(not(target_arch = "wasm32"))]
    pub(crate) fn leave_unfinished(&self) {
        if self.delivery.is_some() && self.locked().sink_handles == 1 {
            self.fault_close(0);
        }
    }

    /// Complete `finish` once the library delivered this finished pipe's
    /// content, or will deliver no more of it.
    #[cfg(not(target_arch = "wasm32"))]
    pub(crate) fn settle(&self, finish: &Arc<crate::async_io::HewAsyncIo>) {
        if let Some(delivery) = &self.delivery {
            if self.locked().sink_fault {
                delivery.release();
            }
            delivery.settle(finish);
        }
    }
}
