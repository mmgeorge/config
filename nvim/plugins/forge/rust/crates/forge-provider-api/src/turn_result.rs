//! Retained native response-cycle evidence, independent of collection and host commit.

use std::{sync::Arc, time::Instant};

use serde::{Deserialize, Serialize};

use crate::turn::TurnOutcome;
use crate::{CheckpointId, SendAttemptId, SubmissionId, TurnUsageReport, UsageReportError};

/// Identify the exact journaled input attempt accounted for by native terminal evidence.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct CoveredInput {
    submission_id: SubmissionId,
    attempt_id: SendAttemptId,
}

impl CoveredInput {
    /// Create coverage from the journal's already validated identities.
    pub fn new(submission_id: SubmissionId, attempt_id: SendAttemptId) -> Self {
        Self {
            submission_id,
            attempt_id,
        }
    }

    /// Get the logical input whose receipt established acceptance.
    pub fn submission_id(&self) -> &SubmissionId {
        &self.submission_id
    }

    /// Get the delivery attempt covered by this response cycle.
    pub fn attempt_id(&self) -> &SendAttemptId {
        &self.attempt_id
    }
}

/// Share immutable terminal evidence. Live diagnostics and tool waits are local
/// to the consumers of this completion and have no bearing on replay identity.
#[derive(Clone, Debug, Deserialize)]
#[serde(try_from = "TurnRecord")]
pub struct TurnResult {
    record: Arc<TurnRecord>,
    native_tool_waits: Option<Arc<[(Instant, Instant)]>>,
    failure_message: Option<Arc<str>>,
}

impl Serialize for TurnResult {
    fn serialize<S: serde::Serializer>(&self, serializer: S) -> Result<S::Ok, S::Error> {
        self.record.serialize(serializer)
    }
}

impl PartialEq for TurnResult {
    fn eq(&self, other: &Self) -> bool {
        self.record == other.record
    }
}

impl Eq for TurnResult {}

/// Carry the retained native result after provider-owned turn cleanup succeeds.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct CompletedTurn {
    result: TurnResult,
    collected_at_ms: i64,
}

impl CompletedTurn {
    /// Record successful provider collection without changing the native result.
    pub(crate) fn new(result: TurnResult, collected_at_ms: i64) -> Self {
        Self {
            result,
            collected_at_ms,
        }
    }

    /// Get the original native outcome, accounting, and input coverage.
    pub fn result(&self) -> &TurnResult {
        &self.result
    }

    /// Keep only the evidence used to validate a late native completion.
    pub fn into_replay(mut self) -> Self {
        self.result.native_tool_waits = None;
        self.result.failure_message = None;
        self
    }
}

#[derive(Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(rename = "TurnResult")]
struct TurnRecord {
    outcome: TurnOutcome,
    completed_at_ms: i64,
    reported_duration_ms: Option<u64>,
    covered_inputs: Vec<CoveredInput>,
    final_usage: Vec<TurnUsageReport>,
    checkpoint_id: Option<CheckpointId>,
}

/// Reject contradictory native completion evidence before retaining or loading it.
#[derive(Clone, Debug, Eq, PartialEq, thiserror::Error)]
pub enum TurnResultError {
    /// One logical input cannot be accounted for by conflicting accepted attempts.
    #[error("turn result covers conflicting attempts for one input")]
    ConflictingInput,
    /// Repeated final accounting must agree with measurements already supplied.
    #[error(transparent)]
    Usage(#[from] UsageReportError),
}

impl TurnResult {
    /// Create terminal evidence while merging identical coverage and complementary accounting.
    pub fn new(
        outcome: TurnOutcome,
        completed_at_ms: i64,
        reported_duration_ms: Option<u64>,
        covered_inputs: Vec<CoveredInput>,
        final_usage: Vec<TurnUsageReport>,
        checkpoint_id: Option<CheckpointId>,
    ) -> Result<Self, TurnResultError> {
        let mut coverage: Vec<CoveredInput> = Vec::new();
        for input in covered_inputs {
            if let Some(retained) = coverage
                .iter()
                .find(|retained| retained.submission_id == input.submission_id)
            {
                if retained != &input {
                    return Err(TurnResultError::ConflictingInput);
                }
            } else {
                coverage.push(input);
            }
        }
        let mut reports: Vec<TurnUsageReport> = Vec::new();
        for report in final_usage {
            if let Some(retained) = reports
                .iter_mut()
                .find(|retained| retained.report_id() == report.report_id())
            {
                retained.merge(&report)?;
            } else {
                reports.push(report);
            }
        }
        Ok(Self {
            record: Arc::new(TurnRecord {
                outcome,
                completed_at_ms,
                reported_duration_ms,
                covered_inputs: coverage,
                final_usage: reports,
                checkpoint_id,
            }),
            native_tool_waits: None,
            failure_message: None,
        })
    }

    /// Keep nonblank provider text for a failed turn without changing receipt identity.
    pub fn with_failure_message(mut self, message: Option<String>) -> Self {
        if matches!(self.record.outcome, TurnOutcome::Failed { .. }) {
            self.failure_message = message.filter(|text| !text.trim().is_empty()).map(Arc::from);
        }
        self
    }

    /// Get the live explanation for this failure, if the provider supplied one.
    pub fn failure_message(&self) -> Option<&str> {
        self.failure_message.as_deref()
    }

    /// Convert a failed outcome to an operation error while retaining its original facts.
    pub fn failure_error(&self) -> Option<crate::ProviderError> {
        match self.record.outcome {
            TurnOutcome::Failed { error, .. } => Some(crate::ProviderError::from_failure(
                error,
                self.failure_message().map(str::to_owned),
            )),
            TurnOutcome::Completed { .. } | TurnOutcome::Unknown | TurnOutcome::Interrupted => None,
        }
    }

    /// Attach complete monotonic tool-wait observations without changing receipt identity.
    pub fn with_native_tool_waits(mut self, waits: Option<Vec<(Instant, Instant)>>) -> Self {
        self.native_tool_waits = waits.map(Arc::from);
        self
    }

    /// Get live wait intervals. An empty slice identifies an observed turn with no waits.
    pub fn native_tool_waits(&self) -> Option<&[(Instant, Instant)]> {
        self.native_tool_waits.as_deref()
    }

    /// Get the native outcome independently of provider collection or host success.
    pub fn outcome(&self) -> TurnOutcome {
        self.record.outcome
    }

    /// Get the timestamp retained when native completion was observed.
    pub fn completed_at_ms(&self) -> i64 {
        self.record.completed_at_ms
    }

    /// Get provider-reported duration without substituting host wall-clock elapsed time.
    pub fn reported_duration_ms(&self) -> Option<u64> {
        self.record.reported_duration_ms
    }

    /// Get the exact accepted input attempts covered by this cycle.
    pub fn covered_inputs(&self) -> &[CoveredInput] {
        &self.record.covered_inputs
    }

    /// Get identified final accounting without assigning it lifecycle authority.
    pub fn final_usage(&self) -> &[TurnUsageReport] {
        &self.record.final_usage
    }

    /// Get the native checkpoint boundary established by this result.
    pub fn checkpoint_id(&self) -> Option<&CheckpointId> {
        self.record.checkpoint_id.as_ref()
    }
}

impl TryFrom<TurnRecord> for TurnResult {
    type Error = TurnResultError;

    /// Validate loaded results through the same boundary used by native drivers.
    fn try_from(wire: TurnRecord) -> Result<Self, Self::Error> {
        Self::new(
            wire.outcome,
            wire.completed_at_ms,
            wire.reported_duration_ms,
            wire.covered_inputs,
            wire.final_usage,
            wire.checkpoint_id,
        )
    }
}
