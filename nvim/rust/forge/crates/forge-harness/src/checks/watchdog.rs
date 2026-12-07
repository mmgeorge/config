use std::sync::{Arc, Mutex};
use std::time::Duration;
use tokio::time::{Instant, sleep_until};

/// Maximum time between observations of check output or progress.
pub(super) const INACTIVITY_LIMIT: Duration = Duration::from_secs(300);

/// Track the deadline shared by a check's output readers and progress reporter.
#[derive(Clone)]
pub(super) struct CheckWatchdog(Arc<Mutex<Instant>>);

impl CheckWatchdog {
    pub(super) fn new() -> Self {
        Self(Arc::new(Mutex::new(Instant::now() + INACTIVITY_LIMIT)))
    }

    /// Extend a live check. Output arriving after expiry cannot revive the command.
    pub(super) fn update(&self) {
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
    pub(super) async fn expired(&self) {
        loop {
            let deadline = {
                let observed = self
                    .0
                    .lock()
                    .unwrap_or_else(std::sync::PoisonError::into_inner);
                if Instant::now() >= *observed {
                    return;
                }
                *observed
            };
            sleep_until(deadline).await;
        }
    }

    /// Signal the process owner and collect its operation before reporting a timeout.
    pub(super) async fn supervise<T>(
        &self,
        operation: impl Future<Output = Result<T, super::adapter::AdapterError>>,
        stop: &tokio::sync::watch::Sender<bool>,
    ) -> Result<T, super::adapter::AdapterError> {
        tokio::pin!(operation);
        tokio::select! {
            biased;
            () = self.expired() => {
                if stop.send_replace(true) {
                    return operation.await;
                }
                let _ = operation.await;
                Err(super::adapter::AdapterError::InactivityTimeout)
            }
            result = &mut operation => result,
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[tokio::test(start_paused = true)]
    async fn timeout_runs_from_the_last_update_and_collects_the_operation() {
        let clock = CheckWatchdog::new();
        let (stop, mut stopped) = tokio::sync::watch::channel(false);
        let operation = async {
            drop(stopped.wait_for(|value| *value).await.unwrap());
            Ok(())
        };
        let result = clock.supervise(operation, &stop);
        tokio::pin!(result);
        assert!(futures_util::poll!(&mut result).is_pending());
        let before_expiry = Duration::from_secs(299);
        tokio::time::advance(before_expiry).await;
        clock.update();
        tokio::time::advance(before_expiry).await;
        assert!(futures_util::poll!(&mut result).is_pending());
        tokio::time::advance(Duration::from_secs(1)).await;
        clock.update();
        assert!(matches!(
            result.await,
            Err(super::super::adapter::AdapterError::InactivityTimeout)
        ));
    }
}
