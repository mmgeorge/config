use std::sync::{
    Arc,
    atomic::{AtomicBool, Ordering},
};

/// Select the current invocation's cancellation signal; workers retain their captured signal.
pub(crate) struct TurnCancellation {
    current: std::sync::Mutex<Arc<TurnCancellationSignal>>,
}

/// Interrupt one invocation without allowing a later invocation to reset its signal.
pub(crate) struct TurnCancellationSignal {
    requested: Arc<AtomicBool>,
    submission_cancelled: Arc<AtomicBool>,
    state: tokio::sync::watch::Sender<bool>,
}

impl TurnCancellation {
    pub(super) fn new() -> Self {
        Self {
            current: std::sync::Mutex::new(Arc::new(TurnCancellationSignal::new())),
        }
    }

    /// Install a new signal without resetting any worker's retained cancellation state.
    pub(crate) fn arm(&self) {
        *self
            .current
            .lock()
            .expect("cancellation signal lock poisoned") = Arc::new(TurnCancellationSignal::new());
    }

    /// Capture the signal for work admitted to the current invocation.
    pub(crate) fn capture(&self) -> Arc<TurnCancellationSignal> {
        self.current
            .lock()
            .expect("cancellation signal lock poisoned")
            .clone()
    }

    /// Interrupt the current invocation and close its host callback admission.
    pub(crate) fn request(&self) {
        self.capture().request();
    }

    /// Close callback admission while retaining a live native worker for collection.
    pub(crate) fn block_submissions(&self) {
        self.capture()
            .submission_cancelled
            .store(true, Ordering::Release);
    }

    /// Observe interruption of the invocation selected when this subscription is created.
    pub(crate) fn subscribe(&self) -> tokio::sync::watch::Receiver<bool> {
        self.capture().subscribe()
    }

    /// Get the current invocation's synchronous interruption state.
    pub(crate) fn is_requested(&self) -> bool {
        self.capture().is_requested()
    }

    /// Capture a synchronous interruption flag for a background worker.
    pub(super) fn requested_flag(&self) -> Arc<AtomicBool> {
        self.capture().requested.clone()
    }

    /// Capture callback admission for one invocation's tool context.
    pub(super) fn submission_flag(&self) -> Arc<AtomicBool> {
        self.capture().submission_cancelled.clone()
    }

    /// Exercise native collection independently of local worker interruption.
    #[cfg(test)]
    pub(crate) fn request_native_cancel(&self) {
        let signal = self.capture();
        signal.submission_cancelled.store(true, Ordering::Release);
        signal.state.send_replace(true);
    }
}

impl TurnCancellationSignal {
    /// Create a fresh, open invocation signal.
    fn new() -> Self {
        Self {
            requested: Arc::new(AtomicBool::new(false)),
            submission_cancelled: Arc::new(AtomicBool::new(false)),
            state: tokio::sync::watch::channel(false).0,
        }
    }

    pub(super) fn is_requested(&self) -> bool {
        self.requested.load(Ordering::Acquire)
    }

    /// Stop local work during failure cleanup without interrupting the provider reader.
    pub(super) fn stop_work(&self) {
        self.requested.store(true, Ordering::Release);
    }

    /// Close host admission and wake every waiter for this invocation.
    pub(super) fn request(&self) {
        self.submission_cancelled.store(true, Ordering::Release);
        self.stop_work();
        self.state.send_replace(true);
    }

    /// Wait for this invocation's signal without observing a replacement invocation.
    pub(super) async fn cancelled(&self) {
        let mut receiver = self.subscribe();
        while !*receiver.borrow_and_update() {
            if receiver.changed().await.is_err() {
                return;
            }
        }
    }

    /// Observe only this invocation's cancellation state.
    pub(super) fn subscribe(&self) -> tokio::sync::watch::Receiver<bool> {
        self.state.subscribe()
    }
}
