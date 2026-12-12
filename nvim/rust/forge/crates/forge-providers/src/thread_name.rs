//! Best-effort delivery for adapters whose native rename call is asynchronous.

use crate::error::LockUnpoisoned;
use std::sync::{Arc, Mutex};

/// Keep the most recent pending title while a native rename is in flight.
pub(crate) struct ThreadName {
    runtime: tokio::runtime::Handle,
    pending: Mutex<Option<String>>,
    sending: tokio::sync::Mutex<()>,
}

impl ThreadName {
    /// Capture the binding's runtime because synchronous metadata callers may run outside it.
    pub(crate) fn new() -> Arc<Self> {
        Arc::new(Self {
            runtime: tokio::runtime::Handle::current(),
            pending: Mutex::new(None),
            sending: tokio::sync::Mutex::new(()),
        })
    }

    /// Schedule one native call, skipping superseded or withdrawn names.
    pub(crate) fn request<F: Future<Output = ()> + Send + 'static>(
        self: &Arc<Self>,
        name: &str,
        send: impl FnOnce(String) -> F + Send + 'static,
    ) {
        *self.pending.lock_unpoisoned() = (!name.is_empty()).then(|| name.to_owned());
        if name.is_empty() {
            return;
        }
        let state = self.clone();
        self.runtime.spawn(async move {
            let _sending = state.sending.lock().await;
            let name = state.pending.lock_unpoisoned().take();
            if let Some(name) = name {
                send(name).await;
            }
        });
    }
}
