//! Capture immutable rollback authority before the FIFO changes session history.
use crate::session::checkpoints::{RestoreJournal, RestorePreview};
use crate::session::{Exchange, HistoryDisposition};
use serde::{Deserialize, Serialize};

/// Name the native history position that matches a set of retained exchanges.
pub(crate) enum NativeBoundary {
    /// The newest retained provider turn reported this checkpoint.
    Checkpoint(String),
    /// A retained exchange ran provider turns and none of them reported a checkpoint.
    Unrecorded {
        /// The exchange whose turns have no checkpoint.
        ordinal: u64,
    },
    /// No retained exchange ran a provider turn.
    Empty,
}

impl NativeBoundary {
    /// Find the boundary after the newest retained exchange that ran a provider turn.
    ///
    /// Conversation rollback and forking select their native position by this one rule.
    pub(crate) fn after<'exchange>(
        retained: impl DoubleEndedIterator<Item = &'exchange Exchange>,
    ) -> Self {
        for exchange in retained.rev() {
            if let Some(checkpoint) = exchange.native_checkpoint() {
                return Self::Checkpoint(checkpoint.to_owned());
            }
            if exchange.stop_unrecorded_provider_work || !exchange.turn.is_empty() {
                return Self::Unrecorded {
                    ordinal: exchange.ordinal,
                };
            }
        }
        Self::Empty
    }
}

/// Describe the provider facts that decide whether its conversation can be rewound.
pub(crate) struct RewindProvider<'session> {
    pub(crate) label: &'session str,
    pub(crate) capability: &'session crate::session::provider::ProviderCapability,
    /// Whether the provider holds a conversation for this session at all.
    pub(crate) native_history: bool,
    /// When the newest compaction recorded as a session row, outside every exchange, started.
    ///
    /// A compaction that stopped a running exchange is a row of that exchange instead, so the
    /// exchange list carries it.
    pub(crate) newest_session_compaction_ms: Option<i64>,
}

/// Describe the native checkpoints available from one owner in the fork picker.
pub(crate) enum ForkCheckpoints {
    Unavailable(&'static str),
    Available { newest_compaction_ms: Option<i64> },
}

impl ForkCheckpoints {
    /// Get the reason this specific finished turn cannot supply a native fork boundary.
    pub(crate) fn unavailable(&self, turn: &forge_exchange::turn::Turn) -> Option<&'static str> {
        let newest_compaction_ms = match self {
            Self::Unavailable(reason) => return Some(reason),
            Self::Available {
                newest_compaction_ms,
            } => newest_compaction_ms,
        };
        let Some(finished_at) = turn.completed_at_ms() else {
            return Some("The selected turn has not finished");
        };
        if turn.provider_boundary().is_none() {
            return Some("The selected turn has no recorded provider checkpoint");
        }
        if newest_compaction_ms.is_some_and(|time| time >= finished_at) {
            return Some("The provider cannot fork before its context was compacted");
        }
        None
    }
}

/// Report whether a compaction may have replaced the provider's native history.
fn replaced_history(compaction: &crate::session::provider::Compaction) -> bool {
    matches!(
        compaction.state,
        crate::session::provider::CompactionState::Completed
            | crate::session::provider::CompactionState::Unconfirmed
    )
}

/// Select where a conversation rollback to `first_removed` truncates native history.
///
/// `Ok(None)` means the provider holds no conversation yet, so nothing needs rewinding, and
/// `Ok(Some(None))` empties the provider's conversation. Every refusal is known before any file or
/// history changes, so the interaction list reports it on the option and preparation rejects it.
pub(crate) fn rewind_target(
    exchanges: &[Exchange],
    first_removed: usize,
    provider: &RewindProvider<'_>,
) -> Result<Option<Option<String>>, RollbackError> {
    if !provider.capability.native_thread_rewind {
        return Err(RollbackError::Unsupported {
            reason: format!(
                "Conversation rollback is unsupported: {} cannot rewind its conversation",
                provider.label
            ),
        });
    }
    if !provider.native_history {
        return Ok(None);
    }
    let retained = || {
        exchanges[..first_removed]
            .iter()
            .filter(|exchange| exchange.disposition() == HistoryDisposition::Current)
    };
    match NativeBoundary::after(retained()) {
        NativeBoundary::Checkpoint(_)
            if provider.capability.thread_rewind_stops_at_compaction
                && retained()
                    .rev()
                    .find(|exchange| exchange.native_checkpoint().is_some())
                    .is_some_and(|kept| compacted_after(exchanges, kept, provider)) =>
        {
            Err(RollbackError::Unsupported {
                reason: format!(
                    "Conversation rollback is unsupported here: {} cannot rewind to before its context was compacted",
                    provider.label
                ),
            })
        }
        NativeBoundary::Checkpoint(checkpoint) => Ok(Some(Some(checkpoint))),
        NativeBoundary::Unrecorded { ordinal } => Err(RollbackError::Unsupported {
            reason: format!(
                "Conversation rollback is unsupported here: interaction {ordinal} has no recorded provider checkpoint"
            ),
        }),
        NativeBoundary::Empty if provider.capability.thread_rewind_requires_checkpoint => {
            Err(RollbackError::Unsupported {
                reason: format!(
                    "Conversation rollback is unsupported here: {} can rewind only to the end of an earlier interaction",
                    provider.label
                ),
            })
        }
        NativeBoundary::Empty => Ok(Some(None)),
    }
}

/// Report whether a compaction may have replaced the native history that ends at `kept`'s
/// checkpoint.
///
/// The checkpoint is the end of `kept`'s newest checkpointed turn, so a compaction that started
/// after that turn ended replaced it, whether it occurred between turns or inside a later
/// exchange. A compaction that stopped `kept` itself and after
/// which a turn ran again precedes the checkpoint and leaves it resumable. Every exchange counts
/// whatever its disposition, because a Harness rollback does not undo a compaction.
fn compacted_after(exchanges: &[Exchange], kept: &Exchange, provider: &RewindProvider<'_>) -> bool {
    let checkpoint_recorded_at_ms = kept
        .turn
        .iter()
        .rev()
        .find(|turn| turn.provider_boundary().is_some())
        .or(kept.turn.last())
        .and_then(forge_exchange::turn::Turn::completed_at_ms)
        .or_else(|| kept.completed_at_ms())
        .unwrap_or(kept.created_at_ms);
    compacted_after_time(exchanges, kept, checkpoint_recorded_at_ms, provider)
}

fn compacted_after_time(
    exchanges: &[Exchange],
    kept: &Exchange,
    checkpoint_recorded_at_ms: i64,
    provider: &RewindProvider<'_>,
) -> bool {
    let root_thread = crate::session::provider::ThreadIdentity::root(&kept.session_id)
        .thread_id()
        .to_string();
    let compacted_in_exchange = exchanges.iter().any(|exchange| {
        exchange.node_list.iter().any(|node| match node {
            crate::session::ExchangeNode::Compaction { compaction, .. }
                if compaction.thread_id == root_thread && replaced_history(compaction) =>
            {
                match compaction.started_at_ms.or(compaction.completed_at_ms) {
                    Some(started_at_ms) => started_at_ms >= checkpoint_recorded_at_ms,
                    None => exchange.ordinal > kept.ordinal,
                }
            }
            _ => false,
        })
    });
    compacted_in_exchange
        || provider
            .newest_session_compaction_ms
            .is_some_and(|started_at_ms| started_at_ms >= checkpoint_recorded_at_ms)
}

/// Present a finished exchange and the boundary of its final turn.
#[derive(Serialize)]
pub(crate) struct ForkTurnReview {
    /// Stable ID for the sidebar preview.
    pub(crate) id: String,
    /// Ordinal of the owning exchange in source history.
    pub(crate) ordinal: u64,
    /// Identity to send when confirming the fork.
    pub(crate) turn_id: String,
    /// Position within the exchange's admitted turns.
    pub(crate) turn_ordinal: usize,
    /// Typed exchange opening for task and delegation notices.
    pub(crate) opening: crate::session::ExchangeOpening,
    /// Exchange opening text for the row.
    pub(crate) prompt: String,
    /// Measured duration of the selected exchange.
    pub(crate) elapsed_ms: Option<u64>,
    /// Provider refusal when the saved turn has no usable checkpoint.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub(crate) fork_unavailable: Option<&'static str>,
}

/// Decide whether a task survives the rollback of `removed` exchanges.
///
/// A task's start opens the first exchange created after it, so the task belongs to the retained
/// history exactly when a retained exchange was created at or after the task. Rolling back an
/// interaction inside a goal keeps the goal; rolling back its start removes it.
pub(crate) fn rollback_keeps_task(
    exchanges: &[Exchange],
    removed: &[String],
    task_created_at_ms: i64,
) -> bool {
    exchanges.iter().any(|exchange| {
        exchange.disposition() == HistoryDisposition::Current
            && !removed.contains(&exchange.id)
            && exchange.created_at_ms >= task_created_at_ms
    })
}

/// Present one exchange together with the reason a rollback to it is unavailable.
#[derive(Serialize)]
pub(crate) struct ExchangeRollbackReview {
    #[serde(flatten)]
    pub(crate) exchange: Exchange,
    /// Active exchange time at the time of the review.
    elapsed_ms: u64,
    /// Net workspace changes from the exchange's completed checkpoint comparison.
    #[serde(skip_serializing_if = "Option::is_none")]
    edits: Option<forge_diff::patch::PatchStats>,
    /// Why rolling back to this exchange cannot rewind the provider; absent when it can.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub(crate) rollback_unavailable: Option<String>,
    /// The command that started this exchange's task, which a rollback of the start returns to
    /// the composer; absent for every other exchange.
    ///
    /// A task start's prompt is the notice Harness wrote, so the composer receives the command
    /// the user typed instead: `/goal <objective>`, whose objective is the goal's title, or
    /// `/plan <request>`, whose request the plan record keeps because the title holds only its
    /// first line. An execution start follows an accepted plan, which no command recreates.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub(crate) task_command: Option<String>,
    /// Whether the exchange is waiting: its state stays `running` in history while a paused task
    /// holds it open with no turn running, so the list names it paused instead.
    #[serde(skip_serializing_if = "std::ops::Not::not")]
    pub(crate) paused: bool,
}

impl ExchangeRollbackReview {
    /// Annotate every current, finished exchange of one ordered history with its rollback refusal
    /// and, for a task start, the command a rollback returns; `plan_list` is the session's plans.
    pub(crate) fn list(
        now_ms: i64,
        exchanges: Vec<Exchange>,
        plan_list: &[crate::session::planning::PlanRecord],
        provider: &RewindProvider<'_>,
    ) -> Vec<Self> {
        let unavailable = exchanges
            .iter()
            .enumerate()
            .map(|(position, exchange)| {
                (exchange.is_finished() && exchange.disposition() == HistoryDisposition::Current)
                    .then(|| rewind_target(&exchanges, position, provider).err())
                    .flatten()
                    .map(|failure| failure.to_string())
            })
            .collect::<Vec<_>>();
        exchanges
            .into_iter()
            .zip(unavailable)
            .map(|(exchange, rollback_unavailable)| Self {
                elapsed_ms: exchange.elapsed(now_ms),
                edits: captured_edit_stats(&exchange),
                task_command: task_command(&exchange, plan_list),
                paused: exchange.is_waiting(),
                exchange,
                rollback_unavailable,
            })
            .collect()
    }
}

/// Summarize the same display comparison as the timeline's Edits fold.
fn captured_edit_stats(exchange: &Exchange) -> Option<forge_diff::patch::PatchStats> {
    let super::ExchangeChangeResult::Captured(comparison) = exchange.change_result() else {
        return None;
    };
    let patch = forge_diff::patch::UnifiedPatch::parse(comparison.text()).ok()?;
    Some(patch.display().ok()?.stats())
}

/// Name the command that started a task start's task, as the user typed it.
///
/// A plan start opens right after its plan is created, so its plan is the newest one created at or
/// before the exchange.
fn task_command(
    exchange: &Exchange,
    plan_list: &[crate::session::planning::PlanRecord],
) -> Option<String> {
    let crate::session::ExchangeOpening::TaskStarted { start } = &exchange.opening else {
        return None;
    };
    match start.kind {
        crate::session::tasks::TaskKind::Goal => {
            (!start.title.is_empty()).then(|| format!("/goal {}", start.title))
        }
        crate::session::tasks::TaskKind::Plan => plan_list
            .iter()
            .filter(|plan| plan.created_at_ms <= exchange.created_at_ms)
            .max_by_key(|plan| plan.created_at_ms)
            .filter(|plan| !plan.request.trim().is_empty())
            .map(|plan| format!("/plan {}", plan.request)),
        crate::session::tasks::TaskKind::Implement => None,
    }
}

/// Select a checkpoint from the history shown to the caller.
#[derive(Clone, Debug, Deserialize, PartialEq, Serialize)]
pub(crate) struct RollbackSelection {
    pub(crate) exchange_id: String,
    pub(crate) latest_exchange_id: String,
    #[serde(default)]
    pub(super) history_digest: Option<String>,
}
impl RollbackSelection {
    /// Select the start of the rollback and the latest exchange shown by the editor.
    pub(crate) fn new(exchange_id: String, latest_exchange_id: String) -> Self {
        Self {
            exchange_id,
            latest_exchange_id,
            history_digest: None,
        }
    }
    /// Get the digest of the selected history and reject changes after admission.
    pub(super) fn checked_history_digest(
        &self,
        history: &[crate::session::Exchange],
    ) -> Result<String, RollbackError> {
        let checkpoints: Vec<_> = history
            .iter()
            .map(|exchange| {
                (
                    &exchange.id,
                    exchange.disposition(),
                    &exchange.checkpoint_before,
                )
            })
            .collect();
        let current = digest(&checkpoints)?;
        if self
            .history_digest
            .as_ref()
            .is_some_and(|expected| expected != &current)
        {
            return Err(RollbackError::SelectionChanged);
        }
        Ok(current)
    }
}
/// Bind application to an exact retained preview.
#[derive(Clone, Debug, Deserialize, PartialEq, Serialize)]
#[serde(tag = "scope", rename_all = "snake_case")]
pub(crate) enum PreparedRollbackToken {
    Workspace {
        preview_id: String,
        digest: String,
        recovery: Option<RestoreRevision>,
    },
    #[serde(rename = "conversation")]
    Thread {
        selection: RollbackSelection,
    },
}
impl PreparedRollbackToken {
    /// Capture all preview contents.
    pub(crate) fn capture(preview: &RestorePreview) -> Result<Self, RollbackError> {
        Ok(Self::Workspace {
            preview_id: preview.id.clone(),
            digest: digest(preview)?,
            recovery: None,
        })
    }
    /// Reject replacement after admission.
    pub(crate) fn validate(&self, preview: &RestorePreview) -> Result<(), RollbackError> {
        match self {
            Self::Workspace {
                preview_id,
                digest: expected,
                ..
            } if preview_id == &preview.id && expected == &digest(preview)? => Ok(()),
            Self::Workspace { .. } | Self::Thread { .. } => {
                Err(RollbackError::SelectionChanged)
            }
        }
    }
}
/// Bind recovery to its journal and preview.
#[derive(Clone, Debug, Deserialize, PartialEq, Serialize)]
pub(crate) struct RestoreRevision {
    pub(crate) preview_id: String,
    pub(crate) digest: String,
}
impl RestoreRevision {
    /// Capture progress without authorizing new restoration.
    pub(crate) fn capture(journal: &RestoreJournal) -> Result<Self, RollbackError> {
        Ok(Self {
            preview_id: journal.preview.id.clone(),
            digest: digest(journal)?,
        })
    }
    /// Reject a different journal or progress version.
    pub(crate) fn validate(&self, journal: &RestoreJournal) -> Result<(), RollbackError> {
        if self.preview_id != journal.preview.id || self.digest != digest(journal)? {
            return Err(RollbackError::SelectionChanged);
        }
        Ok(())
    }
}
/// Select a preview, a rollback, or a recovery action.
#[derive(Clone, Debug, Deserialize, PartialEq, Serialize)]
#[serde(tag = "action", content = "selection", rename_all = "snake_case")]
pub(crate) enum RollbackCommand {
    Prepare(RollbackSelection),
    Apply(PreparedRollbackToken),
    ResumeRestore(RestoreRevision),
    PrepareUndoRestore(RestoreRevision),
}
impl RollbackCommand {
    /// Get a stable trace name.
    pub(crate) fn name(&self) -> &'static str {
        match self {
            Self::Prepare(_) => "rollback_prepare",
            Self::Apply(_) => "rollback_apply",
            Self::ResumeRestore(_) => "rollback_resume_restore",
            Self::PrepareUndoRestore(_) => "rollback_prepare_undo_restore",
        }
    }
    /// Identify commands requiring execution collection.
    ///
    /// A files preview compares the workspace with the retained history's closing checkpoint, which
    /// a running or paused exchange has not written yet, so previewing collects active execution
    /// first, as applying does. Undoing a restore reads only its own journal.
    pub(crate) fn requires_collection(&self) -> bool {
        matches!(
            self,
            Self::Prepare(_) | Self::Apply(_) | Self::ResumeRestore(_)
        )
    }
}
/// Report the available preview or a successful restore.
#[derive(Clone, Debug, Deserialize, Serialize)]
#[serde(tag = "disposition", rename_all = "snake_case")]
pub(crate) enum RollbackOutcome {
    Prepared {
        token: PreparedRollbackToken,
        files: usize,
        warnings: Vec<String>,
    },
    Restored,
}
/// Preserve recovery decisions independently of display text.
#[derive(Clone, Debug, Deserialize, Serialize, thiserror::Error)]
pub enum RollbackError {
    #[error("rollback selection changed. Review the latest history and try again")]
    #[serde(rename = "StaleAuthority")]
    SelectionChanged,
    #[error("restore journal is missing")]
    JournalMissing,
    #[error("could not read or encode the rollback selection")]
    #[serde(rename = "AuthorityUnavailable")]
    SelectionUnavailable,
    #[error("could not preview rollback")]
    #[serde(rename = "PreparationFailed")]
    PreviewUnavailable,
    /// Report which operation failed to build the restore preview.
    #[error("rollback preparation failed while {operation}: {cause}")]
    #[serde(rename = "PreparationStepFailed")]
    PreviewStepFailed { operation: String, cause: String },
    /// File rollback needs a completed workspace boundary for each affected exchange.
    #[error("exchange {exchange_id} has no closing workspace checkpoint")]
    MissingClosingCheckpoint { exchange_id: String },
    #[error("restoration did not complete; inspect retained recovery status")]
    RecoveryRequired,
    /// Retains the restore worker's cause, which is otherwise invisible because a
    /// failed apply leaves only the journal state behind.
    #[error("restoration did not complete ({cause}); inspect retained recovery status")]
    RestoreIncomplete { cause: String },
    /// The files reached the rollback target but the provider conversation did not, so the
    /// journal stays incomplete; the message names both ways out of that state.
    #[error(
        "the files were restored, but the conversation was not rolled back ({cause}); open /undo and choose Continue interrupted restore to retry the conversation, or Restore pre-restore files to return the files to their state before the rollback"
    )]
    #[serde(rename = "ConversationNotRewound")]
    ThreadNotRewound { cause: String },
    /// The provider cannot rewind this conversation, so nothing changed.
    #[error("{reason}")]
    Unsupported { reason: String },
    /// Native rewind failed before host history changed; repeating the rollback is safe.
    #[error("{cause}; undo again to retry")]
    RewindFailed { cause: String },
}

impl From<RollbackError> for crate::error::HarnessError {
    fn from(error: RollbackError) -> Self {
        Self::External(Box::new(error))
    }
}

impl RollbackError {
    /// Get a stable transport failure code.
    pub(crate) fn code(&self) -> &'static str {
        match self {
            Self::SelectionChanged => "rollback_stale_authority",
            Self::JournalMissing => "restore_journal_missing",
            Self::SelectionUnavailable => "rollback_authority_unavailable",
            Self::PreviewUnavailable | Self::PreviewStepFailed { .. } => {
                "rollback_preparation_failed"
            }
            Self::MissingClosingCheckpoint { .. } => "rollback_missing_closing_checkpoint",
            Self::RecoveryRequired
            | Self::RestoreIncomplete { .. }
            | Self::ThreadNotRewound { .. } => "restore_recovery_required",
            Self::Unsupported { .. } => "rollback_unsupported",
            Self::RewindFailed { .. } => "rollback_rewind_failed",
        }
    }
}

/// Require a saved closing checkpoint for each current exchange with a workspace baseline.
pub(crate) fn require_workspace_checkpoints(exchanges: &[Exchange]) -> Result<(), RollbackError> {
    if let Some(exchange) = exchanges.iter().find(|exchange| {
        exchange.disposition() == HistoryDisposition::Current
            && exchange.checkpoint_before.is_some()
            && exchange.checkpoint_after.is_none()
    }) {
        return Err(RollbackError::MissingClosingCheckpoint {
            exchange_id: exchange.id.clone(),
        });
    }
    Ok(())
}
/// Fingerprint the selected record.
fn digest(value: &impl Serialize) -> Result<String, RollbackError> {
    forge_plan::digest_serialized(value).map_err(|_| RollbackError::SelectionUnavailable)
}

#[cfg(test)]
mod tests {
    use super::*;

    /// A provider whose compaction replaces the native history before it cannot resume at an
    /// earlier checkpoint, so the exchange list marks every rollback that would keep only
    /// pre-compaction history unavailable before confirmation, and preparation refuses it.
    /// A compaction that stopped an exchange which then ran again precedes that exchange's
    /// checkpoint, so rolling back to just after that exchange stays available.
    #[test]
    fn rewind_never_targets_history_a_compaction_replaced() {
        let completed_at = |id: &str, ordinal: u64, completed_at_ms: i64| {
            let mut exchange = finished_exchange(id, ordinal);
            exchange.phase = crate::session::ExchangePhase::fixture(
                crate::session::ExchangeState::Complete,
                Some(completed_at_ms),
                None,
            );
            exchange
        };
        let fixture = || {
            let mut compacted = completed_at("third", 3, 30);
            compacted.observe_compaction(
                crate::session::provider::Compaction {
                    id: "mid-turn".into(),
                    thread_id: crate::session::provider::ThreadIdentity::root("session")
                        .thread_id()
                        .to_string(),
                    state: crate::session::provider::CompactionState::Completed,
                    manual: true,
                    started_at_ms: Some(25),
                    completed_at_ms: Some(27),
                    result: Default::default(),
                },
                25,
            );
            vec![
                completed_at("first", 1, 10),
                completed_at("second", 2, 20),
                compacted,
                completed_at("fourth", 4, 40),
            ]
        };
        let exchanges = fixture();
        let capability = crate::session::provider::ProviderCapability {
            native_fork: true,
            native_thread_rewind: true,
            thread_rewind_requires_checkpoint: true,
            thread_rewind_stops_at_compaction: true,
            ..Default::default()
        };
        let provider = RewindProvider {
            label: "Claude Code",
            capability: &capability,
            native_history: true,
            newest_session_compaction_ms: None,
        };
        let refusal = rewind_target(&exchanges, 2, &provider).unwrap_err();
        assert_eq!(refusal.code(), "rollback_unsupported");
        assert!(refusal.to_string().contains("compacted"), "{refusal}");
        assert!(matches!(
            rewind_target(&exchanges, 3, &provider),
            Ok(Some(Some(checkpoint))) if checkpoint == "checkpoint-third"
        ));
        let review = ExchangeRollbackReview::list(0, fixture(), &[], &provider);
        let unavailable = review
            .iter()
            .map(|entry| entry.rollback_unavailable.is_some())
            .collect::<Vec<_>>();
        assert_eq!(unavailable, [true, true, true, false]);
        assert_eq!(review[2].rollback_unavailable, Some(refusal.to_string()));

        // A compaction recorded as a session row after the last exchange replaced it as well.
        let idle = RewindProvider {
            newest_session_compaction_ms: Some(45),
            ..provider
        };
        assert_eq!(
            rewind_target(&exchanges, 3, &idle).unwrap_err().to_string(),
            refusal.to_string()
        );
        assert!(compacted_after(&exchanges, &exchanges[3], &idle));

        // A provider that rewinds across a compaction offers every target after the first.
        let crosses = crate::session::provider::ProviderCapability {
            thread_rewind_stops_at_compaction: false,
            ..capability.clone()
        };
        let crosses = RewindProvider {
            capability: &crosses,
            ..idle
        };
        let review = ExchangeRollbackReview::list(0, exchanges, &[], &crosses);
        assert_eq!(
            review
                .iter()
                .map(|entry| entry.rollback_unavailable.is_some())
                .collect::<Vec<_>>(),
            [true, false, false, false]
        );

        let mut stopped = fixture();
        stopped[1].stop_unrecorded_provider_work = true;
        let refusal = rewind_target(&stopped, 2, &crosses).unwrap_err();
        assert_eq!(refusal.code(), "rollback_unsupported");
        assert!(refusal.to_string().contains("interaction 2"));
        assert!(matches!(
            rewind_target(&stopped, 1, &crosses),
            Ok(Some(Some(checkpoint))) if checkpoint == "checkpoint-first"
        ));
    }

    /// Build a finished primary exchange whose provider turn reported `checkpoint-<id>`.
    fn finished_exchange(id: &str, ordinal: u64) -> Exchange {
        let mut exchange = forge_exchange::test_support::running_exchange(id);
        exchange.ordinal = ordinal;
        exchange.created_at_ms = ordinal as i64;
        exchange.phase = crate::session::ExchangePhase::fixture(
            crate::session::ExchangeState::Complete,
            Some(ordinal as i64),
            None,
        );
        exchange.provider_checkpoint_id = Some(format!("checkpoint-{id}"));
        exchange
    }
}
