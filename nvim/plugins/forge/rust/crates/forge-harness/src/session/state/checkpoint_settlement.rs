use super::*;
use std::collections::BTreeSet;

/// Capture final workspace evidence without retaining mutable host state.
pub(crate) struct FinalCheckpointJob {
    edits: Option<reported_edits::EditCapture>,
    checkpoint: GitCheckpoint,
    objects: crate::history::objects::ObjectStore,
    repositories: Arc<forge_git::store::RepositoryStore>,
    diff: Arc<forge_diff::engine::DiffEngine>,
    session_id: String,
    exchange_id: String,
    owner: CaptureOwner,
    before: Option<Arc<crate::session::checkpoints::CheckpointRecord>>,
    paths: BTreeSet<String>,
    outcome: crate::session::ExchangeOutcome,
    captured_at_ms: i64,
}

enum CaptureOwner {
    BeforeSubmission,
    Invocation {
        scope: crate::session::provider::InvocationScope,
    },
}

impl FinalCheckpointJob {
    /// Collect checkpoint and diff evidence from the captured immutable inputs.
    pub(crate) async fn run(self) -> Result<FinalCheckpointResult> {
        let edits_revision = self.edits.as_ref().map(|edits| edits.revision);
        let ledger = match self.edits {
            Some(capture) => Some(capture.ledger().await),
            None => None,
        };
        let checkpoint = self
            .checkpoint
            .capture(
                &self.objects,
                &self.repositories,
                &self.session_id,
                self.captured_at_ms,
            )
            .await?;
        let expected_before = self.before.as_ref().map(|before| before.id.clone());
        let before = self.before.as_deref().unwrap_or(&checkpoint);
        let checkpoint_diff_text = checkpoint_diff(
            &self.objects,
            &self.repositories.reads,
            &self.diff,
            before,
            &checkpoint,
        )
        .await?;
        let attributed_diff_text = if self.paths.is_empty() {
            None
        } else {
            Some(
                checkpoint_diff_for_paths(
                    &self.objects,
                    &self.repositories.reads,
                    &self.diff,
                    before,
                    &checkpoint,
                    &self.paths,
                )
                .await?,
            )
        };
        let checkpoint = Arc::new(checkpoint);
        let reported_edits = match (ledger, self.before) {
            (Some(ledger), Some(_)) if edits_revision == Some(0) => {
                // With no operations the existing full checkpoint comparison is sufficient.
                use forge_exchange::change::replay::EditComparison;

                let mut view = ledger.view();
                Arc::make_mut(&mut view).comparison = if checkpoint_diff_text.is_empty() {
                    EditComparison::Matches
                } else {
                    EditComparison::Differs
                };
                Some(view)
            }
            (Some(ledger), Some(baseline)) => {
                let objects = self.objects.clone();
                let id = self.exchange_id.clone();
                let after = checkpoint.clone();
                let fallback = ledger.view();
                let work = self
                    .repositories
                    .reads
                    .submit_wait(
                        0,
                        move |_| Ok(ledger.seal(&objects, &baseline, &after, &id)),
                    )
                    .await;
                let result = match work {
                    Ok(task) => task.finish().await.ok(),
                    Err(_) => None,
                };
                Some(result.unwrap_or_else(|| {
                    let mut view = (*fallback).clone();
                    view.comparison = forge_exchange::change::replay::EditComparison::Incomplete;
                    Arc::new(view)
                }))
            }
            _ => None,
        };
        Ok(FinalCheckpointResult {
            edits_revision,
            reported_edits,
            session_id: self.session_id,
            exchange_id: self.exchange_id,
            owner: self.owner,
            expected_before,
            paths: self.paths,
            outcome: self.outcome,
            checkpoint: Arc::unwrap_or_clone(checkpoint),
            checkpoint_diff_text,
            attributed_diff_text,
        })
    }
}

/// Retain final workspace evidence until its authorizing host revision is validated.
pub(crate) struct FinalCheckpointResult {
    edits_revision: Option<usize>,
    reported_edits: Option<Arc<forge_exchange::change::replay::ReportedEdits>>,
    session_id: String,
    exchange_id: String,
    owner: CaptureOwner,
    expected_before: Option<String>,
    paths: BTreeSet<String>,
    outcome: crate::session::ExchangeOutcome,
    checkpoint: crate::session::checkpoints::CheckpointRecord,
    checkpoint_diff_text: String,
    attributed_diff_text: Option<String>,
}

/// Distinguish committed workspace evidence from a capture invalidated by newer work.
pub(crate) enum FinalCheckpointCommit {
    /// The captured checkpoint and complete exchange were committed together.
    Committed(String),
    /// Newer host or native state requires a fresh capture.
    Stale,
    /// Workspace capture failed before essential exchange or task state committed.
    Unavailable(String),
}

impl FinalCheckpointCommit {
    /// Carry workspace evidence loss separately from a failed exchange or task commit.
    pub(crate) fn from_capture(
        capture: Result<FinalCheckpointResult>,
        commit: impl FnOnce(FinalCheckpointResult) -> Result<Self>,
    ) -> Result<Self> {
        match capture {
            Ok(capture) => commit(capture),
            Err(error) => Ok(Self::Unavailable(
                crate::session::state::display_error_chain(&error),
            )),
        }
    }

    /// Describe lost workspace rollback without replacing the exchange outcome.
    pub(crate) fn unavailable_reason(self) -> Option<String> {
        let reason = match self {
            Self::Committed(_) => return None,
            Self::Stale => "closing checkpoint became stale".to_owned(),
            Self::Unavailable(reason) => reason,
        };
        Some(format!(
            "Workspace rollback is unavailable for this exchange: {reason}"
        ))
    }
}

struct CheckpointFields {
    reported_edits: Option<Arc<forge_exchange::change::replay::ReportedEdits>>,
    before: Option<String>,
    after: Option<String>,
    attributed_diff: Option<String>,
    checkpoint_diff: Option<String>,
    attributed_matches_checkpoint: bool,
    finalization_error: Option<String>,
}

impl CheckpointFields {
    fn swap_into(&mut self, exchange: &mut Exchange) {
        std::mem::swap(
            &mut self.reported_edits,
            &mut exchange.metrics.reported_edits,
        );
        std::mem::swap(&mut self.before, &mut exchange.checkpoint_before);
        std::mem::swap(&mut self.after, &mut exchange.checkpoint_after);
        std::mem::swap(
            &mut self.attributed_diff,
            &mut exchange.attributed_diff_text,
        );
        std::mem::swap(
            &mut self.checkpoint_diff,
            &mut exchange.checkpoint_diff_text,
        );
        std::mem::swap(
            &mut self.attributed_matches_checkpoint,
            &mut exchange.attributed_matches_checkpoint,
        );
        std::mem::swap(
            &mut self.finalization_error,
            &mut exchange.finalization_error,
        );
    }
}

impl HarnessBroker {
    /// Freeze the resident exchange before finalization prepares a workspace capture.
    pub(crate) fn persist_finalization_entry(
        &mut self,
        exchange: &mut Exchange,
        outcome: crate::session::ExchangeOutcome,
        now_ms: i64,
    ) -> Result<()> {
        exchange.commit_begin_finalization(outcome, now_ms, |_, _| Ok(()))
    }

    /// Capture final-checkpoint authority and inputs after initial checkpoint collection.
    pub(crate) fn prepare_final_checkpoint(
        &mut self,
        interaction: &Exchange,
        outcome: crate::session::ExchangeOutcome,
    ) -> Result<FinalCheckpointJob> {
        crate::error::ensure!(
            interaction.session_id == self.session.id,
            "checkpoint capture crosses session ownership"
        );
        crate::error::ensure!(
            interaction.finalization_outcome() == Some(outcome)
                || (interaction.cancellation_requested && interaction.state() == outcome.state()),
            "checkpoint capture requires the admitted finalization outcome"
        );
        let owner = match interaction
            .turn
            .last()
            .map(|turn| turn.provider().scope.clone())
        {
            Some(scope) => {
                crate::error::ensure!(
                    scope.owner().session_id().as_str() == self.session.id
                        && scope.owner().agent_id().as_str() == interaction.agent_id
                        && scope.exchange_id
                            == forge_provider_api::ExchangeId::from(interaction.id.as_str()),
                    "checkpoint capture crosses invocation ownership"
                );
                crate::error::ensure!(
                    interaction.turn.last().is_some_and(|turn| matches!(
                        turn.state(),
                        forge_exchange::turn::TurnState::Finished { .. }
                    )),
                    "checkpoint capture requires terminal native work"
                );
                CaptureOwner::Invocation { scope }
            }
            None => CaptureOwner::BeforeSubmission,
        };
        let before = if let Some(expected) = interaction.checkpoint_before.as_deref() {
            Some(
                self.resident_workspace_baseline
                    .as_ref()
                    .filter(|checkpoint| checkpoint.id == expected)
                    .context("resident exchange lost its initial checkpoint")?
                    .clone(),
            )
        } else {
            crate::error::ensure!(
                outcome != crate::session::ExchangeOutcome::Complete,
                "completed interaction has no initial checkpoint"
            );
            None
        };
        let job = FinalCheckpointJob {
            edits: self
                .reported_edits
                .as_ref()
                .filter(|edits| edits.owner == interaction.id)
                .map(reported_edits::RootEdits::capture),
            checkpoint: self
                .checkpoint
                .clone()
                .context("Git checkpoint adapter is missing")?,
            objects: self.store.objects.clone(),
            repositories: self.repositories.clone(),
            diff: self.diff.clone(),
            session_id: self.session.id.clone(),
            exchange_id: interaction.id.clone(),
            owner,
            before,
            paths: self
                .interaction_provider_change_index(interaction)
                .paths()
                .clone(),
            outcome,
            captured_at_ms: self.clock.now_ms(),
        };
        Ok(job)
    }

    /// Validate a provisional capture and assign its canonical manifest ID in memory.
    ///
    /// This leaves the exchange and SQLite unchanged throughout check reservation, execution,
    /// and collection. A stale capture yields `None`. Recapture if a check or repair might
    /// have changed the workspace before the exchange closes.
    pub(crate) fn stage_final_checkpoint(
        &self,
        interaction: &Exchange,
        mut captured: FinalCheckpointResult,
    ) -> Result<Option<FinalCheckpointResult>> {
        crate::error::ensure!(
            captured.session_id == self.session.id
                && captured.exchange_id == interaction.id
                && interaction.session_id == self.session.id
                && crate::workspace::same(&captured.checkpoint.workspace, &self.session.workspace),
            "checkpoint result crosses exchange ownership"
        );
        let current_scope = interaction.turn.last().map(|turn| &turn.provider().scope);
        let owner_current = match &captured.owner {
            CaptureOwner::BeforeSubmission => current_scope.is_none(),
            CaptureOwner::Invocation { scope } => {
                current_scope == Some(scope)
                    && interaction.turn.last().is_some_and(|turn| {
                        matches!(
                            turn.state(),
                            forge_exchange::turn::TurnState::Finished { .. }
                        )
                    })
            }
        };
        if !owner_current
            || captured.edits_revision
                != self
                    .reported_edits
                    .as_ref()
                    .filter(|edits| edits.owner == interaction.id)
                    .map(|edits| edits.capture().revision)
            || interaction.checkpoint_before != captured.expected_before
            || interaction
                .finalization_outcome()
                .is_some_and(|outcome| outcome != captured.outcome)
            || self.interaction_provider_change_index(interaction).paths() != &captured.paths
        {
            return Ok(None);
        }
        captured.checkpoint.id = self.store.checkpoint_identity(&captured.checkpoint)?;
        Ok(Some(captured))
    }

    /// Commit captured evidence only when the baseline, ownership and native revision remain current.
    pub(crate) fn commit_final_checkpoint(
        &mut self,
        interaction: &mut Exchange,
        captured: FinalCheckpointResult,
    ) -> Result<FinalCheckpointCommit> {
        let outcome = captured.outcome;
        self.commit_final_checkpoint_as(interaction, captured, outcome, None, None)
    }

    /// Commit the capture with the outcome established by final owner settlement.
    pub(super) fn commit_owned_final_checkpoint(
        &mut self,
        interaction: &mut crate::session::state::ActiveExchange,
        captured: FinalCheckpointResult,
        outcome: crate::session::ExchangeOutcome,
        task_events: &mut Vec<SessionEvent>,
        phase: Option<&crate::session::tasks::PreparedPhaseClose>,
    ) -> Result<FinalCheckpointCommit> {
        interaction.commit_owned_final_checkpoint(self, captured, outcome, task_events, phase)
    }

    pub(crate) fn commit_final_checkpoint_as(
        &mut self,
        interaction: &mut Exchange,
        captured: FinalCheckpointResult,
        outcome: crate::session::ExchangeOutcome,
        task_events: Option<&mut Vec<SessionEvent>>,
        phase: Option<&crate::session::tasks::PreparedPhaseClose>,
    ) -> Result<FinalCheckpointCommit> {
        let Some(captured) = self.stage_final_checkpoint(interaction, captured)? else {
            return Ok(FinalCheckpointCommit::Stale);
        };
        let checkpoint_id = captured.checkpoint.id.clone();
        let mut fields = CheckpointFields {
            reported_edits: captured.reported_edits,
            before: Some(
                captured
                    .expected_before
                    .unwrap_or_else(|| checkpoint_id.clone()),
            ),
            after: Some(checkpoint_id.clone()),
            attributed_matches_checkpoint: captured
                .attributed_diff_text
                .as_deref()
                .is_some_and(|diff| diff == captured.checkpoint_diff_text),
            attributed_diff: captured.attributed_diff_text,
            checkpoint_diff: Some(captured.checkpoint_diff_text),
            finalization_error: if outcome == crate::session::ExchangeOutcome::Failed {
                interaction.finalization_error.clone()
            } else {
                None
            },
        };
        let now = self.clock.now_ms();
        let approval = if task_events.is_some() {
            self.approval_prepare(interaction, outcome)?
        } else {
            None
        };
        let task_close = (task_events.is_some()
            && (phase.is_some()
                || approval.is_some()
                || self.task_owns_exchange_progress(interaction)?))
            || self.task_owns_question_gate(interaction)?;
        let mut decision = None;
        self.prepare_agent_totals(interaction)?;
        let observed_children = self.observed_children.settled_children(&interaction.id)?;
        fields.swap_into(interaction);
        let store = &mut self.store;
        let committed = interaction.commit_finish(outcome, now, |settled, _| {
            if task_close {
                decision = store.exchange_close_commit_with_children(
                    settled,
                    Some(crate::history::ForegroundCloseCheckpoint {
                        checkpoint: &captured.checkpoint,
                        previous_before: fields.before.as_deref(),
                        previous_after: fields.after.as_deref(),
                    }),
                    approval,
                    phase,
                    &observed_children,
                )?;
                Ok(())
            } else {
                store.save_event_final_checkpoint_with_children(
                    &captured.checkpoint,
                    settled,
                    fields.before.as_deref(),
                    fields.after.as_deref(),
                    &observed_children,
                )
            }
        });
        if let Err(error) = committed {
            fields.swap_into(interaction);
            if SqliteStore::closing_manifest_unavailable(&error) {
                return Ok(FinalCheckpointCommit::Unavailable(
                    crate::session::state::display_error_chain(&error),
                ));
            }
            return Err(error);
        }
        self.review_approval_release(&interaction.id);
        self.remember_following_usage(interaction);
        self.reported_edits.take();
        self.resident_workspace_baseline.take();
        if !task_close {
            self.store.publish_checkpoint_exchange(interaction)?;
        }
        if let Some(events) = task_events {
            self.publish_task_close(decision, events)?;
        }
        Ok(FinalCheckpointCommit::Committed(checkpoint_id))
    }

    pub(super) fn task_owns_exchange_progress(&self, exchange: &Exchange) -> Result<bool> {
        Ok(self
            .task_controller
            .current()?
            .is_some_and(|task| task.owns_exchange_progress(&exchange.id)))
    }

    /// Check whether the closing exchange owns a required answer for the current task.
    pub(super) fn task_owns_question_gate(&self, exchange: &Exchange) -> Result<bool> {
        Ok(self
            .task_controller
            .current()?
            .is_some_and(|task| task.owns_question_gate(&exchange.id)))
    }

    /// Close the root exchange and commit its task decision without a closing checkpoint.
    pub(super) fn close_foreground_without_checkpoint(
        &mut self,
        exchange: &mut crate::session::state::ActiveExchange,
        outcome: crate::session::ExchangeOutcome,
        events: &mut Vec<SessionEvent>,
        phase: Option<&crate::session::tasks::PreparedPhaseClose>,
    ) -> Result<()> {
        exchange.prepare_agent_totals(self)?;
        let approval = self.approval_prepare(exchange.record(), outcome)?;
        let task_close = phase.is_some()
            || approval.is_some()
            || self.task_owns_exchange_progress(exchange.record())?
            || self.task_owns_question_gate(exchange.record())?;
        let mut decision = None;
        let exchange_id = exchange.record().id.clone();
        let observed_children = self.observed_children.settled_children(&exchange_id)?;
        let store = &mut self.store;
        exchange.commit_finish(outcome, self.clock.now_ms(), |closed, _| {
            if task_close {
                decision = store.exchange_close_commit_with_children(
                    closed,
                    None,
                    approval,
                    phase,
                    &observed_children,
                )?;
                Ok(())
            } else {
                store.save_event_exchange_close_with_children(closed, &observed_children)
            }
        })?;
        self.review_approval_release(&exchange.record().id);
        self.reported_edits.take();
        self.resident_workspace_baseline.take();
        self.remember_following_usage(exchange.record());
        self.publish_task_close(decision, events)
    }

    /// Indicate that an acknowledged Stop still owes a durable close.
    pub(crate) fn stopped_close_pending(&self) -> bool {
        self.stopped_exchange.is_some()
    }

    /// Capture files after native Stop collection has released the prior owner.
    pub(crate) fn prepare_stopped_checkpoint(&mut self) -> Result<Option<FinalCheckpointJob>> {
        let Some(exchange) = self.stopped_exchange.take() else {
            return Ok(None);
        };
        let prepared = if exchange.checkpoint_before.is_some() {
            self.prepare_final_checkpoint(&exchange, crate::session::ExchangeOutcome::Cancelled)
                .map(Some)
        } else {
            Ok(None)
        };
        self.stopped_exchange = Some(exchange);
        prepared
    }

    /// Commit the acknowledged Stop's checkpoint, or record why comparison failed.
    pub(crate) fn finish_stopped_close(
        &mut self,
        capture: Option<Result<FinalCheckpointResult>>,
        dispatch: Option<&mut crate::session::state::execution::TurnTransaction>,
    ) -> Result<Vec<SessionEvent>> {
        let mut events = self.absorb_stopped_native_checkpoint(dispatch)?;
        let mut exchange = self
            .stopped_exchange
            .take()
            .context("stopped exchange lost its closing checkpoint owner")?;
        if let Some(capture) = capture {
            match FinalCheckpointCommit::from_capture(capture, |capture| {
                self.commit_final_checkpoint(&mut exchange, capture)
            }) {
                Ok(committed) => exchange.finalization_error = committed.unavailable_reason(),
                Err(error) => {
                    self.stopped_exchange = Some(exchange);
                    return Err(error);
                }
            }
        }
        if exchange.checkpoint_after.is_none() {
            let result = self.prepare_agent_totals(&mut exchange).and_then(|_| {
                let observed_children = self.observed_children.settled_children(&exchange.id)?;
                self.store
                    .save_event_exchange_close_with_children(&exchange, &observed_children)
            });
            if let Err(error) = result {
                self.stopped_exchange = Some(exchange);
                return Err(error);
            }
            self.remember_following_usage(&exchange);
            self.reported_edits.take();
            self.resident_workspace_baseline.take();
        }
        let patch = self.present_admitted_interaction(*exchange)?;
        if !patch.is_empty() {
            events.push(self.event(
                forge_protocol::contract::SessionEventName::DocumentChanged,
                patch.notification(),
            )?);
        }
        Ok(events)
    }

    /// Capture any native checkpoint boundary delivered with a stopped turn's interruption
    /// before committing its single closing transaction, without running post-settlement patching.
    fn absorb_stopped_native_checkpoint(
        &mut self,
        dispatch: Option<&mut crate::session::state::execution::TurnTransaction>,
    ) -> Result<Vec<SessionEvent>> {
        let now_ms = self.clock.now_ms();
        if let Some(
            crate::session::state::execution::TurnTransaction::Running { transaction, .. }
            | crate::session::state::execution::TurnTransaction::Finalizing { transaction, .. },
        ) = dispatch
        {
            transaction.inbox_claim = None;
            if let Some(exchange) = self.stopped_exchange.as_deref_mut() {
                let mut absorb =
                    |observation: crate::session::provider::session_execution::QueueItem| {
                        let crate::session::provider::session_execution::QueueItem::Event(
                            ref event @ crate::session::provider::HarnessEvent::Native {
                                event: ref native,
                                ..
                            },
                        ) = observation
                        else {
                            return;
                        };
                        if let Some(address) = native_turn_address(event)
                            && address.scope.exchange_id.as_str() == exchange.id
                            && let forge_provider_api::ProviderEvent::Turn {
                                event: forge_provider_api::TurnEvent::Completed(completed),
                                ..
                            } = native.as_ref()
                            && let Ok(Some(terminal)) =
                                exchange.prepare_terminal_turn(&address, completed, now_ms)
                        {
                            exchange.apply_terminal_turn(&terminal);
                        }
                    };
                for observation in transaction.pending_session_observations.drain(..) {
                    absorb(observation);
                }
                while let Ok(Some(observation)) = transaction.native.events.try_next() {
                    absorb(observation);
                }
            }
        }
        self.drain_session_events()
    }

    /// Record the native rewind checkpoint delivered by a stopped turn's interrupt completion
    /// when Stop closed the exchange immediately (without a deferred git checkpoint).
    pub(crate) fn record_stopped_native_checkpoint(
        &mut self,
        dispatch: &mut crate::session::state::execution::TurnTransaction,
    ) -> Result<()> {
        let (crate::session::state::execution::TurnTransaction::Running { transaction, .. }
        | crate::session::state::execution::TurnTransaction::Finalizing { transaction, .. }) =
            dispatch
        else {
            return Ok(());
        };
        let exchange_id = transaction.state.scope.exchange_id.as_str().to_owned();
        let mut boundary = None;
        let mut inspect = |observation: crate::session::provider::session_execution::QueueItem| {
            let crate::session::provider::session_execution::QueueItem::Event(
                ref event @ crate::session::provider::HarnessEvent::Native {
                    event: ref native, ..
                },
            ) = observation
            else {
                return;
            };
            if let Some(address) = native_turn_address(event)
                && address.scope.exchange_id.as_str() == exchange_id
                && let forge_provider_api::ProviderEvent::Turn {
                    event: forge_provider_api::TurnEvent::Completed(completed),
                    ..
                } = native.as_ref()
                && let Some(checkpoint_id) = completed.result().checkpoint_id()
            {
                boundary = Some((
                    address.scope.turn_id.as_str().to_owned(),
                    checkpoint_id.clone(),
                ));
            }
        };
        for observation in transaction.pending_session_observations.drain(..) {
            inspect(observation);
        }
        while let Ok(Some(observation)) = transaction.native.events.try_next() {
            inspect(observation);
        }
        if let Some((turn_id, checkpoint_id)) = boundary {
            self.store.save_stopped_turn_boundary(
                &self.session.id,
                &exchange_id,
                &turn_id,
                &checkpoint_id,
            )?;
        }
        Ok(())
    }

    pub(super) fn publish_task_close(
        &self,
        decision: Option<crate::session::tasks::TaskKind>,
        events: &mut Vec<SessionEvent>,
    ) -> Result<()> {
        match decision {
            Some(crate::session::tasks::TaskKind::Plan) => {
                if let Some(task) = self.task_controller.current()?
                    && let crate::session::tasks::WorkflowSnapshot::Plan { plan } = &task.workflow
                    && plan.artifact.state == PlanState::Failed
                {
                    events.push(self.event(
                        forge_protocol::contract::SessionEventName::PlanGenerationFailed,
                        {
                            #[derive(Serialize)]
                            struct GenerationFailure<'a> {
                                plan: &'a PlanRecord,
                                reason: &'static str,
                            }
                            GenerationFailure {
                                plan: &plan.artifact,
                                reason: "planning stopped without submitting the canonical plan",
                            }
                        },
                    )?);
                }
            }
            Some(
                crate::session::tasks::TaskKind::Goal | crate::session::tasks::TaskKind::Implement,
            ) => {
                if let Some(goal) = self.current_goal()? {
                    events.push(self.event(
                        forge_protocol::contract::SessionEventName::GoalChanged,
                        goal,
                    )?);
                }
            }
            None => {}
        }
        Ok(())
    }
}
