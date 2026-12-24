//! Record control decisions and file changes before callbacks reply.

use std::sync::{
    Arc, Mutex,
    atomic::{AtomicBool, Ordering},
};

use super::{TurnReport, ProviderError};

/// Retain ordered reports from callbacks and turn control.
#[derive(Default, Debug)]
pub(crate) struct TurnUpdates {
    state: Mutex<UpdateLog>,
}

#[derive(Default, Debug)]
struct UpdateLog {
    batches: Vec<TurnUpdate>,
    file_changes: Vec<crate::session::tools::lsp::HostFileChange>,
    revision: u64,
}

/// Retain one report and its revision across native and session processing.
#[derive(Clone, Debug)]
pub(crate) struct TurnUpdate {
    pub(crate) revision: u64,
    contents: Arc<UpdateContents>,
}

#[derive(Debug)]
struct UpdateContents {
    report: TurnReport,
    rejected: AtomicBool,
}

impl TurnUpdate {
    pub(crate) fn new(revision: u64, report: TurnReport) -> Self {
        Self {
            revision,
            contents: Arc::new(UpdateContents {
                report,
                rejected: AtomicBool::new(false),
            }),
        }
    }

    /// Borrow the report shared by every snapshot of this update.
    pub(crate) fn report(&self) -> &TurnReport {
        &self.contents.report
    }

    /// Move the report out when no other snapshot shares it.
    pub(crate) fn into_report(self) -> TurnReport {
        match Arc::try_unwrap(self.contents) {
            Ok(contents) => contents.report,
            Err(contents) => contents.report.clone(),
        }
    }

    /// Reject the pending callback across every snapshot before releasing its waiter.
    pub(crate) fn reject(&self) {
        self.contents.rejected.store(true, Ordering::Release);
    }

    pub(crate) fn is_rejected(&self) -> bool {
        self.contents.rejected.load(Ordering::Acquire)
    }

    pub(crate) fn merge_reports(updates: &[Self]) -> Option<TurnReport> {
        updates
            .iter()
            .filter(|update| !update.is_rejected())
            .map(|update| update.report().clone())
            .reduce(|mut report, next| {
                report.merge(next);
                report
            })
    }
}

impl TurnUpdates {
    /// Publish host results atomically before acknowledging the callback that produced them.
    pub(crate) fn record(&self, report: TurnReport) -> Result<(), ProviderError> {
        let mut log = self.state.lock().map_err(|_| publication_failure())?;
        log.push(report)?;
        Ok(())
    }

    /// Publish and return the exact immutable batch identity committed by a live callback.
    pub(crate) fn record_for_commit(
        &self,
        report: TurnReport,
    ) -> Result<TurnUpdate, ProviderError> {
        let mut log = self.state.lock().map_err(|_| publication_failure())?;
        log.push(report).map(Clone::clone)
    }

    /// Read file changes committed before callback updates were released.
    #[cfg(test)]
    pub(crate) fn collected_file_changes(&self) -> Vec<crate::session::tools::lsp::HostFileChange> {
        // A poisoned queue cannot revoke physical writes already retained before publication.
        self.state
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .file_changes
            .clone()
    }

    /// Keep earlier reports while starting another provider-authorized attempt.
    pub(crate) fn begin_attempt(&self) -> Result<(), ProviderError> {
        let mut state = self.state.lock().map_err(|_| publication_failure())?;
        let revision = state
            .revision
            .checked_add(1)
            .ok_or_else(publication_failure)?;
        state.revision = revision;
        Ok(())
    }

    /// Read the latest update revision.
    pub(crate) fn revision(&self) -> Result<u64, ProviderError> {
        let state = self.state.lock().map_err(|_| publication_failure())?;
        Ok(state.revision)
    }

    /// Read the revision and share its reports with the session.
    pub(crate) fn snapshot(&self) -> Result<(u64, Vec<TurnUpdate>), ProviderError> {
        let state = self.state.lock().map_err(|_| publication_failure())?;
        Ok((state.revision, state.batches.clone()))
    }

    /// Clear only the revision the session confirmed.
    pub(crate) fn take_revision(&self, revision: u64) -> Result<bool, ProviderError> {
        let mut state = self.state.lock().map_err(|_| publication_failure())?;
        if state.revision != revision {
            return Ok(false);
        }
        state.batches.clear();
        Ok(true)
    }
}

impl UpdateLog {
    fn push(&mut self, report: TurnReport) -> Result<&TurnUpdate, ProviderError> {
        let mut file_changes = Vec::new();
        for change in &report.host_file_changes {
            let previous = self.file_changes.iter()
                .chain(file_changes.iter().copied())
                .find(|previous| {
                    previous.scope == change.scope && previous.call_id == change.call_id
                });
            if let Some(previous) = previous {
                if previous != change {
                    return Err(ProviderError::from(
                        forge_provider_api::ProviderOperationError::new(
                            forge_provider_api::ProviderOperation::TurnStart,
                            forge_provider_api::ProviderErrorKind::Protocol,
                        ),
                    ));
                }
            } else {
                file_changes.push(change);
            }
        }
        let revision = self.revision.checked_add(1).ok_or_else(publication_failure)?;
        self.file_changes.extend(file_changes.into_iter().cloned());
        self.batches.push(TurnUpdate::new(revision, report));
        self.revision = revision;
        Ok(self.batches.last().expect("just appended the turn update"))
    }
}

fn publication_failure() -> ProviderError {
    ProviderError::from(forge_provider_api::ProviderOperationError::new(
        forge_provider_api::ProviderOperation::TurnStart,
        forge_provider_api::ProviderErrorKind::Runtime,
    ))
}
