//! Run manual context compaction after collecting the current turn.

use super::command::{CommandError, ContextCompactionError, ContextCompactionId};
use super::failure::OperationError;
use super::exchange_stop::{CheckCollectionPolicy, StoppedWork, StopError};
use crate::session::updates::SessionUpdate;
use crate::session::{CompactionResult, Session};

/// Own one manual compaction's preflight, native work, and confirmed terminal history.
pub(super) struct ContextCompactionRun {
    stage: CompactionStage,
}

impl ContextCompactionRun {
    /// Create a read-only preflight stage before exchange collection is authorized.
    pub(super) fn new() -> Self {
        Self {
            stage: CompactionStage::CheckAvailability,
        }
    }

    /// Advance only after native and host collection establish safe compaction admission.
    pub(super) fn collected(&mut self) {
        assert!(matches!(self.stage, CompactionStage::CollectingTurn));
        self.stage = CompactionStage::Starting;
    }

    /// Report how a committed attempt ended: its host identity once the provider confirmed the
    /// compaction, or the failure its caller reports when the provider answered without
    /// compacting.
    pub(super) fn outcome(&self) -> Result<&ContextCompactionId, CompactionAttemptError> {
        let CompactionStage::Settled { id, result } = &self.stage else {
            unreachable!("only a saved result can finish a compaction command");
        };
        if let Err(error) = result {
            tracing::warn!(?id, cause = %error.cause, "compaction failed");
        }
        result.as_ref().map(|_| id).map_err(Clone::clone)
    }

    /// Report whether the attempt has yet to start: the command is checking availability,
    /// collecting the exchange it stops, or preparing its job.
    pub(super) fn awaiting_start(&self) -> bool {
        matches!(
            self.stage,
            CompactionStage::CheckAvailability
                | CompactionStage::CollectingTurn
                | CompactionStage::Starting
        )
    }

    /// Await the retained worker without blocking command admission or provider event reduction.
    pub(super) async fn next(&mut self) -> CompactionEvent {
        match &mut self.stage {
            CompactionStage::CheckAvailability
            | CompactionStage::Starting
            | CompactionStage::Settled { .. } => CompactionEvent::Ready,
            CompactionStage::Running { task, deadline, .. } => tokio::select! {
                result = task => CompactionEvent::ProviderReturned(result.map(Box::new)),
                _ = tokio::time::sleep_until(*deadline) => CompactionEvent::Deadline,
            },
            CompactionStage::CollectingTurn
            | CompactionStage::UnsavedResult(_)
            | CompactionStage::WorkerLost(_)
            | CompactionStage::Consumed => std::future::pending().await,
        }
    }

    /// Check whether the next fact would start collection or reserve a new native request.
    pub(super) fn can_cancel_before_start(&self, event: &CompactionEvent) -> bool {
        matches!(event, CompactionEvent::Ready)
            && matches!(
                self.stage,
                CompactionStage::CheckAvailability | CompactionStage::Starting
            )
    }

    /// Apply a provider result or start the next compaction stage.
    ///
    /// `interrupted` is the exchange this command's collection stopped, which records the
    /// attempt and runs again after it.
    pub(super) fn update(
        &mut self,
        event: CompactionEvent,
        live: &mut Session,
        can_commit: bool,
        interrupted: Option<&crate::session::provider::ExchangeId>,
    ) -> Result<CompactionProgress, OperationError> {
        if matches!(event, CompactionEvent::Deadline) {
            return Err(OperationError::Compaction {
                failure: ContextCompactionError::TimedOut,
                cause: crate::session::provider::ProviderError::MutationUnconfirmed,
            });
        }
        let stage = std::mem::replace(&mut self.stage, CompactionStage::Consumed);
        if !can_commit {
            self.stage = match (stage, event) {
                (CompactionStage::Running { .. }, CompactionEvent::ProviderReturned(Ok(result))) => {
                    CompactionStage::UnsavedResult(result)
                }
                (CompactionStage::Running { id, .. }, CompactionEvent::ProviderReturned(Err(_))) => {
                    CompactionStage::WorkerLost(id)
                }
                (stage, _) => stage,
            };
            return Err(OperationError::StorageUncommitted);
        }
        match event {
            CompactionEvent::Ready => match stage {
                CompactionStage::CheckAvailability => {
                    live
                        .check_manual_compaction()
                        .map_err(|failure| {
                            OperationError::Stop(StopError::Rejected(
                                CommandError::Compaction(failure),
                            ))
                        })?;
                    self.stage = CompactionStage::CollectingTurn;
                    Ok(CompactionProgress::Collect(CheckCollectionPolicy::Preserve))
                }
                CompactionStage::Starting => {
                    let (job, started) = live
                        .begin_manual_compaction(interrupted)
                        .map_err(OperationError::Domain)?;
                    let id = ContextCompactionId::new(job.id())
                        .expect("host compaction UUIDs are nonempty");
                    self.stage = CompactionStage::Running {
                        id,
                        task: tokio::spawn(job.run()),
                        deadline: tokio::time::Instant::now() + std::time::Duration::from_secs(120),
                    };
                    Ok(CompactionProgress::Waiting {
                        updates: started.into_updates(),
                    })
                }
                // A saved result releases the provider for a restarted turn. The command
                // reports whether compaction succeeded through `outcome`.
                stage @ CompactionStage::Settled { .. } => {
                    self.stage = stage;
                    Ok(CompactionProgress::Settled)
                }
                CompactionStage::CollectingTurn
                | CompactionStage::Running { .. }
                | CompactionStage::UnsavedResult(_)
                | CompactionStage::WorkerLost(_)
                | CompactionStage::Consumed => {
                    unreachable!("only synchronous compaction stages produce ready facts")
                }
            },
            CompactionEvent::ProviderReturned(result) => {
                let CompactionStage::Running {
                    id,
                    task: _,
                    deadline: _,
                } = stage
                else {
                    unreachable!("compaction facts belong to the active retained job")
                };
                let result = match result {
                    Ok(result) => result,
                    Err(error) => {
                        self.stage = CompactionStage::WorkerLost(id);
                        return Err(OperationError::WorkerFailed(error));
                    }
                };
                let (pending_updates, error) =
                    match live.save_manual_compaction_result(&result) {
                        Ok(saved) => saved,
                        Err(error) => {
                            self.stage = CompactionStage::UnsavedResult(result);
                            return Err(OperationError::Domain(error));
                        }
                    };
                self.stage = CompactionStage::Settled {
                    id,
                    result: error.map_or(Ok(()), |error| Err(CompactionAttemptError {
                        failure: ContextCompactionError::from_error(&error),
                        cause: crate::session::provider::lifecycle_error::classify(
                            forge_provider_api::ProviderOperation::ThreadCompact,
                            error,
                        ),
                    })),
                };
                Ok(CompactionProgress::Waiting {
                    updates: pending_updates.into_updates(),
                })
            }
            CompactionEvent::Deadline => {
                unreachable!("deadline handling retains the actual native task above")
            }
        }
    }

    /// Transfer timed-out work or uncommitted facts without losing durable terminal history.
    pub(super) fn retain(self, work: &mut StoppedWork) {
        match self.stage {
            CompactionStage::Running { id, task, .. } => work.retain_compaction(id, task),
            CompactionStage::UnsavedResult(result) => {
                work.retain_compaction_result(*result)
            }
            CompactionStage::WorkerLost(id) => work.retain_lost_compaction(id),
            CompactionStage::CheckAvailability
            | CompactionStage::CollectingTurn
            | CompactionStage::Starting
            | CompactionStage::Settled { .. }
            | CompactionStage::Consumed => {}
        }
    }
}

/// Report that the command can advance, the provider returned, or the deadline expired.
pub(super) enum CompactionEvent {
    Ready,
    ProviderReturned(Result<Box<CompactionResult>, tokio::task::JoinError>),
    Deadline,
}

impl CompactionEvent {
    /// Get a bounded log label without native payloads or context content.
    pub(super) fn name(&self) -> &'static str {
        match self {
            Self::Ready => "compaction_ready",
            Self::ProviderReturned(_) => "compaction_result_received",
            Self::Deadline => "compaction_deadline",
        }
    }
}

/// Distinguish collection admission, committed publications, and terminal compaction history.
pub(super) enum CompactionProgress {
    Collect(CheckCollectionPolicy),
    Waiting {
        updates: Vec<SessionUpdate>,
    },
    /// The provider returned and its result is saved. Consult `outcome` for success or failure.
    Settled,
}

/// Carry why a committed attempt did not compact: the caller's failure and its classified cause.
#[derive(Clone)]
pub(super) struct CompactionAttemptError {
    pub(super) failure: ContextCompactionError,
    pub(super) cause: crate::session::provider::ProviderError,
}

impl From<CompactionAttemptError> for OperationError {
    fn from(error: CompactionAttemptError) -> Self {
        OperationError::Compaction {
            failure: error.failure,
            cause: error.cause,
        }
    }
}

enum CompactionStage {
    CheckAvailability,
    CollectingTurn,
    Starting,
    Running {
        id: ContextCompactionId,
        task: tokio::task::JoinHandle<CompactionResult>,
        deadline: tokio::time::Instant,
    },
    UnsavedResult(Box<CompactionResult>),
    WorkerLost(ContextCompactionId),
    Settled {
        id: ContextCompactionId,
        result: Result<(), CompactionAttemptError>,
    },
    Consumed,
}
