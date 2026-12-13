//! Session command ownership, idempotent receipts, and execution capabilities.

use std::{
    collections::HashMap,
    sync::{Arc, Mutex},
};

use crate::error::{Context, Result, ensure};
use forge_protocol::message::{Request, Response};
use serde::{Deserialize, Serialize};
use tokio::sync::{OwnedSemaphorePermit, Semaphore, TryAcquireError};

/// Proves that a caller owns this session's provider execution slot.
#[derive(Debug)]
pub struct ExecutionPermit {
    _permit: OwnedSemaphorePermit,
}

/// Describe whether execution admission is available to new owners.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum ExecutionFence {
    /// Owners may acquire the execution slot.
    Open,
    /// Native collection has not proven quiescence; admission resumes when collection completes.
    CollectionPending,
    /// An unrecoverable failure permanently closed admission for this session.
    Fatal,
}

/// Report that execution admission was permanently closed.
#[derive(Debug, thiserror::Error)]
#[error("execution admission is permanently closed")]
pub(crate) struct ExecutionClosed;

/// Grant the single execution slot, withholding it while collection is pending or after fatal failure.
pub(crate) struct ExecutionAdmission {
    permits: Arc<Semaphore>,
    fence: tokio::sync::watch::Sender<ExecutionFence>,
}

impl ExecutionAdmission {
    fn new() -> Self {
        Self {
            permits: Arc::new(Semaphore::new(1)),
            fence: tokio::sync::watch::channel(ExecutionFence::Open).0,
        }
    }

    /// Wait for the slot, suspending while collection is pending and failing once fatally closed.
    pub(crate) async fn acquire(&self) -> Result<ExecutionPermit, ExecutionClosed> {
        let mut fence = self.fence.subscribe();
        loop {
            let current = *fence.borrow_and_update();
            match current {
                ExecutionFence::Fatal => return Err(ExecutionClosed),
                ExecutionFence::Open => {
                    let permit = tokio::select! {
                        biased;
                        changed = fence.changed() => {
                            changed.map_err(|_| ExecutionClosed)?;
                            continue;
                        }
                        permit = self.permits.clone().acquire_owned() => {
                            permit.map_err(|_| ExecutionClosed)?
                        }
                    };
                    // Linearize the grant against fence mutation after the asynchronous wait.
                    let current = self.fence.borrow();
                    match *current {
                        ExecutionFence::Open => return Ok(ExecutionPermit { _permit: permit }),
                        ExecutionFence::Fatal => return Err(ExecutionClosed),
                        ExecutionFence::CollectionPending => continue,
                    }
                }
                ExecutionFence::CollectionPending => {}
            }
            if fence.changed().await.is_err() {
                return Err(ExecutionClosed);
            }
        }
    }

    pub(crate) async fn acquire_owned(self: Arc<Self>) -> Result<ExecutionPermit, ExecutionClosed> {
        self.acquire().await
    }

    pub(crate) fn try_acquire(&self) -> Result<ExecutionPermit, TryAcquireError> {
        let fence = self.fence.borrow();
        if *fence != ExecutionFence::Open {
            return Err(TryAcquireError::Closed);
        }
        self.permits
            .clone()
            .try_acquire_owned()
            .map(|permit| ExecutionPermit { _permit: permit })
    }

    pub(crate) fn try_acquire_owned(self: Arc<Self>) -> Result<ExecutionPermit, TryAcquireError> {
        self.try_acquire()
    }

    /// Get execution availability after applying the collection and fatal-admission fences.
    pub(crate) fn available_permits(&self) -> usize {
        if *self.fence.borrow() == ExecutionFence::Open {
            self.permits.available_permits()
        } else {
            0
        }
    }

    /// Get whether an unrecoverable failure permanently closed this session's execution admission.
    pub(crate) fn is_closed(&self) -> bool {
        *self.fence.borrow() == ExecutionFence::Fatal
    }

    /// Withhold admission until native collection completes; a fatal closure is never downgraded.
    pub(crate) fn fence_collection_pending(&self) {
        self.fence.send_if_modified(|fence| {
            let changed = *fence == ExecutionFence::Open;
            if changed {
                *fence = ExecutionFence::CollectionPending;
            }
            changed
        });
    }

    /// Resume admission after collection proved quiescence, unless a fatal failure closed it.
    pub(crate) fn lift_collection_pending(&self) {
        self.fence.send_if_modified(|fence| {
            let changed = *fence == ExecutionFence::CollectionPending;
            if changed {
                *fence = ExecutionFence::Open;
            }
            changed
        });
    }

    /// Permanently close admission after an unrecoverable failure.
    pub(crate) fn close(&self) {
        self.fence.send_replace(ExecutionFence::Fatal);
        self.permits.close();
    }
}

/// Identifies one immutable client intent within a host lifetime.
#[derive(Clone, Debug, Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub struct CommandIdentity {
    pub id: String,
    pub runtime_epoch: Option<String>,
}

struct CommandRecord {
    attempt: uuid::Uuid,
    request: Request,
    response: Option<Response>,
    running: bool,
}

#[derive(Serialize)]
#[serde(tag = "state", rename_all = "snake_case")]
enum CommandReceiptStatus<'receipt> {
    NotAdmitted,
    Running { response: () },
    OutcomeUnknown { response: () },
    Completed { response: &'receipt Response },
}

/// Coordinates one session independently of every other session in the host.
pub(crate) struct SessionCoordinator {
    pub(crate) execution: Arc<ExecutionAdmission>,
    pub(crate) control: Arc<Semaphore>,
    pub(crate) submissions: Arc<crate::input::SessionInputQueue>,
    record: Mutex<HashMap<String, CommandRecord>>,
}

pub(crate) enum CommandAdmission {
    Execute(CommandLease),
    Recorded(Response),
    Pending,
}

pub(crate) struct CommandLease {
    pub(crate) attempt: uuid::Uuid,
    owner: Arc<SessionCoordinator>,
    id: String,
}

impl SessionCoordinator {
    pub(crate) fn new(submissions: Arc<crate::input::SessionInputQueue>) -> Arc<Self> {
        Arc::new(Self {
            execution: Arc::new(ExecutionAdmission::new()),
            control: Arc::new(Semaphore::new(1)),
            submissions,
            record: Mutex::new(HashMap::new()),
        })
    }

    /// Admit an intent or pair its completed receipt with the incoming request ID.
    pub(crate) fn admit(
        self: &Arc<Self>,
        identity: &CommandIdentity,
        request: &Request,
    ) -> Result<CommandAdmission> {
        ensure!(!identity.id.is_empty(), "command identity is empty");
        let mut record = self
            .record
            .lock()
            .map_err(|_| crate::error::HarnessError::Rejected(format!("command receipt lock poisoned")))?;
        if let Some(existing) = record.get(&identity.id) {
            ensure!(
                existing.request.method == request.method
                    && existing.request.params == request.params,
                "command identity was reused for a different intent"
            );
            if existing
                .response
                .as_ref()
                .and_then(Response::error)
                .is_none_or(|error| error.code != "not_admitted")
            {
                return Ok(match &existing.response {
                    Some(response) => CommandAdmission::Recorded(response.for_request(request.id)),
                    None => CommandAdmission::Pending,
                });
            }
        }
        let attempt = uuid::Uuid::new_v4();
        record.insert(
            identity.id.clone(),
            CommandRecord {
                attempt,
                request: request.clone(),
                response: None,
                running: true,
            },
        );
        Ok(CommandAdmission::Execute(CommandLease {
            attempt,
            owner: self.clone(),
            id: identity.id.clone(),
        }))
    }

    pub(crate) fn complete(
        &self,
        id: &str,
        attempt: uuid::Uuid,
        response: &Response,
    ) -> Result<()> {
        let mut record = self
            .record
            .lock()
            .map_err(|_| crate::error::HarnessError::Rejected(format!("command receipt lock poisoned")))?;
        let entry = record.get_mut(id).context("command receipt is missing")?;
        if entry.attempt != attempt {
            return Ok(());
        }
        if entry.response.is_none() {
            entry.response = Some(response.clone());
        }
        Ok(())
    }

    /// Encode the caller's status response directly from the original receipt.
    pub(crate) fn status_response(&self, id: &str, request_id: u64) -> Result<Response> {
        let record = self
            .record
            .lock()
            .map_err(|_| crate::error::HarnessError::Rejected(format!("command receipt lock poisoned")))?;
        let Some(entry) = record.get(id) else {
            return Ok(Response::success(
                request_id,
                CommandReceiptStatus::NotAdmitted,
            )?);
        };
        let status = match (&entry.response, entry.running) {
            (Some(response), _) => CommandReceiptStatus::Completed { response },
            (None, true) => CommandReceiptStatus::Running { response: () },
            (None, false) => CommandReceiptStatus::OutcomeUnknown { response: () },
        };
        Ok(Response::success(request_id, status)?)
    }
}

impl Drop for CommandLease {
    fn drop(&mut self) {
        if let Ok(mut record) = self.owner.record.lock()
            && let Some(entry) = record.get_mut(&self.id)
            && entry.attempt == self.attempt
        {
            entry.running = false;
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    #[derive(Serialize, Deserialize)]
    struct Conflict<'a> {
        owner: &'a str,
    }

    #[derive(Deserialize)]
    #[serde(tag = "state", rename_all = "snake_case")]
    enum Receipt {
        Running,
        Completed { response: Response },
    }

    #[test]
    fn replay_rebinds_the_first_response_of_the_current_attempt() -> Result<()> {
        let coordinator = SessionCoordinator::new(Arc::default());
        let identity = CommandIdentity {
            id: "apply".into(),
            runtime_epoch: None,
        };
        let mut request = Request::new(1, "session.example", ())?;
        let CommandAdmission::Execute(first) = coordinator.admit(&identity, &request)? else {
            panic!("fresh command must execute");
        };
        let rejected = Response::failure(1, "not_admitted", "retry");
        coordinator.complete(&identity.id, first.attempt, &rejected)?;

        request.id = 2;
        let CommandAdmission::Execute(retry) = coordinator.admit(&identity, &request)? else {
            panic!("a locally rejected command can retry");
        };
        coordinator.complete(&identity.id, first.attempt, &Response::success(1, ())?)?;
        let status = coordinator.status_response(&identity.id, 3)?;
        assert!(matches!(
            status.decode_result::<Receipt>()?.unwrap(),
            Receipt::Running
        ));

        let failure =
            Response::failure_with_details(2, "conflict", "lease held", Conflict { owner: "a" })?;
        coordinator.complete(&identity.id, retry.attempt, &failure)?;
        coordinator.complete(&identity.id, retry.attempt, &Response::success(2, ())?)?;

        request.id = 4;
        let CommandAdmission::Recorded(replay) = coordinator.admit(&identity, &request)? else {
            panic!("completed command must replay");
        };
        assert_eq!(replay.id, 4);
        let status = coordinator.status_response(&identity.id, 5)?;
        let Receipt::Completed { response } = status.decode_result::<Receipt>()?.unwrap() else {
            panic!("completed command must retain its receipt")
        };
        assert_eq!(response.id, 2);
        for response in [&replay, &response] {
            let error = response.error().context("missing conflict")?;
            assert_eq!(error.code, "conflict");
            assert_eq!(error.message, "lease held");
            assert_eq!(
                error
                    .details::<Conflict>()?
                    .context("missing lease holder")?
                    .owner,
                "a"
            );
        }
        Ok(())
    }
}
