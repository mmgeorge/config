//! Serialize turns and suspend new work while the provider stops or restarts.
use crate::error::Result;
use std::sync::Arc;
use tokio::sync::{OwnedSemaphorePermit, Semaphore, TryAcquireError};

/// Hold the session’s provider slot until the turn settles.
#[derive(Debug)]
pub(crate) struct ProviderPermit {
    _permit: OwnedSemaphorePermit,
}

/// Availability of the provider slot.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum SlotState {
    /// New turns may start.
    Open,
    /// A stop or restart must finish before a new turn can start.
    Paused,
    /// An unrecoverable failure permanently closed admission for this session.
    Closed,
}

/// Report that execution admission was permanently closed.
#[derive(Debug, thiserror::Error)]
#[error("execution admission is permanently closed")]
pub(crate) struct ProviderSlotClosedError;

crate::error::external_sources!(ProviderSlotClosedError);

/// Allow one turn at a time for the lifetime of the session.
pub(crate) struct ProviderSlot {
    permits: Arc<Semaphore>,
    fence: tokio::sync::watch::Sender<SlotState>,
}

impl ProviderSlot {
    pub(crate) fn new() -> Self {
        Self {
            permits: Arc::new(Semaphore::new(1)),
            fence: tokio::sync::watch::channel(SlotState::Open).0,
        }
    }

    /// Wait for the slot, suspending while collection is pending and failing once fatally closed.
    pub(crate) async fn acquire(&self) -> Result<ProviderPermit, ProviderSlotClosedError> {
        let mut fence = self.fence.subscribe();
        loop {
            let current = *fence.borrow_and_update();
            match current {
                SlotState::Closed => return Err(ProviderSlotClosedError),
                SlotState::Open => {
                    let permit = tokio::select! {
                        biased;
                        changed = fence.changed() => {
                            changed.map_err(|_| ProviderSlotClosedError)?;
                            continue;
                        }
                        permit = self.permits.clone().acquire_owned() => {
                            permit.map_err(|_| ProviderSlotClosedError)?
                        }
                    };
                    // Linearize the grant against fence mutation after the asynchronous wait.
                    let current = self.fence.borrow();
                    match *current {
                        SlotState::Open => return Ok(ProviderPermit { _permit: permit }),
                        SlotState::Closed => return Err(ProviderSlotClosedError),
                        SlotState::Paused => continue,
                    }
                }
                SlotState::Paused => {}
            }
            if fence.changed().await.is_err() {
                return Err(ProviderSlotClosedError);
            }
        }
    }

    pub(crate) fn try_acquire(&self) -> Result<ProviderPermit, TryAcquireError> {
        let fence = self.fence.borrow();
        if *fence != SlotState::Open {
            return Err(TryAcquireError::Closed);
        }
        self.permits
            .clone()
            .try_acquire_owned()
            .map(|permit| ProviderPermit { _permit: permit })
    }

    /// Get execution availability after applying the collection and fatal-admission fences.
    pub(crate) fn available_permits(&self) -> usize {
        if *self.fence.borrow() == SlotState::Open {
            self.permits.available_permits()
        } else {
            0
        }
    }

    /// Get whether an unrecoverable failure permanently closed this session's execution admission.
    pub(crate) fn is_closed(&self) -> bool {
        *self.fence.borrow() == SlotState::Closed
    }

    /// Withhold admission until native collection completes; a fatal closure is never downgraded.
    pub(crate) fn pause(&self) {
        self.fence.send_if_modified(|fence| {
            let changed = *fence == SlotState::Open;
            if changed {
                *fence = SlotState::Paused;
            }
            changed
        });
    }

    /// Resume admission after collection proved quiescence, unless a fatal failure closed it.
    pub(crate) fn resume(&self) {
        self.fence.send_if_modified(|fence| {
            let changed = *fence == SlotState::Paused;
            if changed {
                *fence = SlotState::Open;
            }
            changed
        });
    }

    /// Permanently close admission after an unrecoverable failure.
    pub(crate) fn close(&self) {
        self.fence.send_replace(SlotState::Closed);
        self.permits.close();
    }
}
