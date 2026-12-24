use std::sync::{Arc, Mutex};
use tokio::time::{Instant, sleep_until};

use forge_checks::adapter::INACTIVITY_LIMIT;

/// Track the deadline shared by a check's output readers and progress reporter.
#[derive(Clone)]
pub struct CheckWatchdog(Arc<Mutex<Instant>>);

impl Default for CheckWatchdog {
    fn default() -> Self {
        Self::new()
    }
}

impl CheckWatchdog {
    /// Start a fresh inactivity deadline.
    pub fn new() -> Self {
        Self(Arc::new(Mutex::new(Instant::now() + INACTIVITY_LIMIT)))
    }

    /// Extend a live check. Output arriving after expiry cannot revive the command.
    pub fn update(&self) {
        let mut deadline = self
            .0
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        let now = Instant::now();
        if now < *deadline {
            *deadline = now + INACTIVITY_LIMIT;
        }
    }

    /// Recheck the last update on wakeup so frequent output needs no timer allocation.
    pub async fn expired(&self) {
        loop {
            let deadline = {
                let current_deadline = self
                    .0
                    .lock()
                    .unwrap_or_else(std::sync::PoisonError::into_inner);
                if Instant::now() >= *current_deadline {
                    return;
                }
                *current_deadline
            };
            sleep_until(deadline).await;
        }
    }

    /// Cancel the check and wait for process cleanup before reporting a timeout.
    pub async fn supervise<T>(
        &self,
        operation: impl Future<Output = Result<T, super::AdapterError>>,
        stop: &tokio::sync::watch::Sender<bool>,
    ) -> Result<T, super::AdapterError> {
        tokio::pin!(operation);
        tokio::select! {
            biased;
            () = self.expired() => {
                if stop.send_replace(true) {
                    return operation.await;
                }
                match operation.await {
                    Ok(_) => Err(super::AdapterError::InactivityTimeout),
                    Err(error) => Err(super::AdapterError::InactivityTimeout.with_secondary(error)),
                }
            }
            result = &mut operation => result,
        }
    }
}
