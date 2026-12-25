use std::sync::{Mutex, PoisonError};

use forge_provider_api::{EventSequence, ProviderError, lifecycle::ExecutionError};
use forge_provider_bindings::binding_events::{BindingEvents, WatermarkProgress};
use tokio::sync::Notify;

use super::super::events::EventSender;

/// Keep the event state and closure signal for one captured binding.
pub(super) struct BindingProgress {
    pub(super) state: Mutex<BindingEvents>,
    pub(super) changed: Notify,
    pub(super) sender: EventSender,
}

impl BindingProgress {
    /// Track consumption through the event stream on the original thread.
    pub(super) fn new(sender: EventSender) -> Self {
        Self {
            state: Mutex::default(),
            changed: Notify::new(),
            sender,
        }
    }

    /// Require the session to consume all events through the specified sequence.
    pub(super) async fn wait_for_watermark(
        &self,
        watermark: EventSequence,
    ) -> Result<(), ProviderError> {
        match self.wait_for_consumption(watermark).await? {
            WatermarkProgress::Consumed => Ok(()),
            WatermarkProgress::Abandoned => {
                Err(ProviderError::Execution(ExecutionError::EventStreamClosed))
            }
        }
    }

    /// Wait on the captured binding even after replacement.
    ///
    /// Return abandonment on rejection or receiver closure so a close holding the thread lock
    /// can proceed.
    pub(super) async fn wait_for_consumption(
        &self,
        watermark: EventSequence,
    ) -> Result<WatermarkProgress, ProviderError> {
        loop {
            let changed = self.changed.notified();
            tokio::pin!(changed);
            changed.as_mut().enable();
            {
                let state = self.state.lock().unwrap_or_else(PoisonError::into_inner);
                if let Some(progress) = state.watermark_progress(watermark)? {
                    return Ok(progress);
                }
                if self.sender.is_closed() {
                    return Ok(WatermarkProgress::Abandoned);
                }
            }
            tokio::select! {
                () = &mut changed => {}
                () = self.sender.closed() => {}
            }
        }
    }
}
