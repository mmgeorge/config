use super::{CheckEventKind, CheckRun, CheckState};
use std::sync::{
    OnceLock,
    atomic::{AtomicBool, Ordering},
};

/// Coordinate cancellation, retirement and duplicate replacement through collection.
#[derive(Default)]
pub(super) struct CheckCancellation {
    requested: AtomicBool,
    retired: AtomicBool,
    replacement: OnceLock<Option<String>>,
    changed: tokio::sync::Notify,
}

impl CheckCancellation {
    /// Claim cancellation only before collection fixes the terminal outcome.
    pub(super) fn supersede(&self, replacement: &str) -> bool {
        if self.is_requested() || self.replacement.set(Some(replacement.to_owned())).is_err() {
            return false;
        }
        self.cancel();
        true
    }

    /// Fix the replacement outcome before publishing any findings for the command.
    pub(super) fn close_replacement_window(&self) -> Option<&str> {
        self.replacement.get_or_init(|| None).as_deref()
    }

    /// Include the replacement in both the timeline and the original caller's result.
    pub(super) fn apply_replacement(&self, mut run: CheckRun) -> CheckRun {
        let Some(replacement) = self.close_replacement_window() else {
            return run;
        };
        let reason =
            format!("Cancelled because a newer identical check was requested ({replacement})");
        run.state = CheckState::Interrupted;
        for command in run.commands.iter_mut().filter(|command| command.selected) {
            command.state = CheckState::Interrupted;
            command.error = Some(reason.clone());
        }
        if let Some(event) = run.lifecycle.last_mut()
            && matches!(event.kind, CheckEventKind::Interrupted)
        {
            event.text = reason;
        } else {
            run.record(CheckEventKind::Interrupted, None, reason);
        }
        run
    }

    /// Prevent late collection from contributing results to a stopped exchange.
    pub(super) fn retire(&self) {
        self.retired.store(true, Ordering::Release);
        self.cancel();
    }

    /// Report whether the requesting exchange has retired this run.
    pub(super) fn is_retired(&self) -> bool {
        self.retired.load(Ordering::Acquire)
    }

    /// Request an interrupt without releasing the run's collection slot.
    pub(super) fn cancel(&self) {
        self.requested.store(true, Ordering::Release);
        self.changed.notify_waiters();
    }

    /// Report whether cancellation has already been requested.
    pub(super) fn is_requested(&self) -> bool {
        self.requested.load(Ordering::Acquire)
    }

    /// Wait for cancellation of the check or its requesting invocation.
    pub(super) async fn wait_for_request(&self, external: Option<tokio::sync::watch::Receiver<bool>>) {
        let local = async {
            loop {
                let changed = self.changed.notified();
                tokio::pin!(changed);
                changed.as_mut().enable();
                if self.is_requested() {
                    return;
                }
                changed.await;
            }
        };
        let external = async {
            if let Some(mut cancelled) = external
                && cancelled.wait_for(|cancelled| *cancelled).await.is_ok()
            {
                return;
            }
            std::future::pending::<()>().await;
        };
        tokio::select! { _ = local => {}, _ = external => {} }
    }
}
