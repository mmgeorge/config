use super::*;
use std::collections::BTreeSet;

enum ClosingExchange<'a> {
    Owned(&'a mut crate::exchange::ActiveExchange),
    Borrowed(&'a mut Exchange),
}

impl ClosingExchange<'_> {
    fn record_mut(&mut self) -> &mut Exchange {
        match self {
            Self::Owned(exchange) => exchange,
            Self::Borrowed(exchange) => exchange,
        }
    }

    fn commit_finish(
        &mut self,
        outcome: crate::exchange::ExchangeOutcome,
        now_ms: i64,
        commit: impl FnOnce(&Exchange, Option<crate::exchange::CheckpointSettlement<'_>>) -> Result<()>,
    ) -> Result<()> {
        match self {
            Self::Owned(owner) => {
                let exchange = owner.take();
                match exchange.commit_finish(outcome, now_ms, |completed, settlement| {
                    commit(completed.record(), settlement)
                }) {
                    Ok(completed) => {
                        **owner = crate::exchange::ActiveExchange::new(completed.into_record());
                        Ok(())
                    }
                    Err(failure) => {
                        **owner = failure.active;
                        Err(failure.error)
                    }
                }
            }
            Self::Borrowed(exchange) => exchange.commit_finish(outcome, now_ms, commit),
        }
    }
}

/// Capture final workspace evidence without retaining mutable host state.
pub(crate) struct FinalCheckpointJob {
    checkpoint: GitCheckpoint,
    objects: crate::storage::objects::ObjectStore,
    repositories: Arc<forge_git::store::RepositoryStore>,
    diff: Arc<forge_diff::engine::DiffEngine>,
    session_id: String,
    exchange_id: String,
    owner: CaptureOwner,
    before: Option<crate::checkpoint::CheckpointRecord>,
    paths: BTreeSet<String>,
    outcome: crate::exchange::ExchangeOutcome,
    captured_at_ms: i64,
}

enum CaptureOwner {
    BeforeSubmission,
    Invocation {
        scope: crate::provider::InvocationScope,
    },
}

impl FinalCheckpointJob {
    /// Collect checkpoint and diff evidence from the captured immutable inputs.
    pub(crate) async fn run(self) -> Result<FinalCheckpointResult> {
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
        let before = match self.before {
            Some(before) => before,
            None => {
                anyhow::ensure!(
                    self.outcome != crate::exchange::ExchangeOutcome::Complete,
                    "completed interaction has no initial checkpoint"
                );
                checkpoint.clone()
            }
        };
        let checkpoint_diff_text = checkpoint_diff(
            &self.objects,
            &self.repositories.reads,
            &self.diff,
            &before,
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
                    &before,
                    &checkpoint,
                    &self.paths,
                )
                .await?,
            )
        };
        Ok(FinalCheckpointResult {
            session_id: self.session_id,
            exchange_id: self.exchange_id,
            owner: self.owner,
            expected_before,
            paths: self.paths,
            outcome: self.outcome,
            checkpoint,
            checkpoint_diff_text,
            attributed_diff_text,
        })
    }
}

/// Retain final workspace evidence until its authorizing host revision is validated.
pub(crate) struct FinalCheckpointResult {
    session_id: String,
    exchange_id: String,
    owner: CaptureOwner,
    expected_before: Option<String>,
    paths: BTreeSet<String>,
    outcome: crate::exchange::ExchangeOutcome,
    checkpoint: crate::checkpoint::CheckpointRecord,
    checkpoint_diff_text: String,
    attributed_diff_text: Option<String>,
}

impl FinalCheckpointResult {
    /// Read the in-memory capture for check evaluation. Staging assigns its canonical ID.
    pub(crate) fn checkpoint(&self) -> &crate::checkpoint::CheckpointRecord {
        &self.checkpoint
    }

    /// Read the workspace comparison without publishing a closing boundary.
    pub(crate) fn workspace_diff(&self) -> &str {
        &self.checkpoint_diff_text
    }
}

/// Distinguish committed workspace evidence from a capture invalidated by newer work.
pub(crate) enum FinalCheckpointCommit {
    /// The captured checkpoint and complete exchange were committed together.
    Committed(String),
    /// Newer host or native state requires a fresh capture.
    Stale,
}

struct CheckpointFields {
    before: Option<String>,
    after: Option<String>,
    attributed_diff: Option<String>,
    checkpoint_diff: Option<String>,
    attributed_matches_checkpoint: bool,
    finalization_error: Option<String>,
}

impl CheckpointFields {
    fn swap_into(&mut self, exchange: &mut Exchange) {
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
    /// Freeze the exchange for checkpoint capture and persist the transition.
    pub(crate) fn persist_finalization_entry(
        &mut self,
        exchange: &mut Exchange,
        outcome: crate::exchange::ExchangeOutcome,
        now_ms: i64,
    ) -> Result<()> {
        exchange.commit_begin_finalization(outcome, now_ms, |staged, receipt| {
            { self.store.save_event_finalization(staged, now_ms) }
        })?;
        self.store.publish_checkpoint_exchange(exchange)
    }

    /// Capture final-checkpoint authority and inputs after initial checkpoint collection.
    pub(crate) fn prepare_final_checkpoint(
        &self,
        interaction: &Exchange,
        outcome: crate::exchange::ExchangeOutcome,
    ) -> Result<FinalCheckpointJob> {
        anyhow::ensure!(
            interaction.session_id == self.session.id,
            "checkpoint capture crosses session ownership"
        );
        anyhow::ensure!(
            interaction.finalization_outcome() == Some(outcome),
            "checkpoint capture requires the admitted finalization outcome"
        );
        self.store
            .require_settled_descendants(interaction)
            .context("checkpoint capture requires settled child work")?;
        let owner = match interaction
            .turn
            .last()
            .map(|turn| turn.provider().scope.clone())
        {
            Some(scope) => {
                anyhow::ensure!(
                    scope.owner().session_id().as_str() == self.session.id
                        && scope.owner().agent_id().as_str() == interaction.agent_id
                        && scope.exchange_id
                            == forge_provider_api::ExchangeId::from(interaction.id.as_str()),
                    "checkpoint capture crosses invocation ownership"
                );
                anyhow::ensure!(
                    interaction.turn.last().is_some_and(|turn| matches!(
                        turn.state(),
                        crate::turn::TurnState::Finished { .. }
                    )),
                    "checkpoint capture requires terminal native work"
                );
                CaptureOwner::Invocation { scope }
            }
            None => CaptureOwner::BeforeSubmission,
        };
        let before = if interaction.checkpoint_before.is_some() {
            Some(
                self.store
                    .load_exchange_checkpoint(
                        interaction,
                        crate::storage::ExchangeCheckpointRole::Initial,
                    )?
                    .context("interaction before checkpoint is missing")?,
            )
        } else {
            None
        };
        Ok(FinalCheckpointJob {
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
                .interaction_provider_change_index(interaction)?
                .paths()
                .clone(),
            outcome,
            captured_at_ms: self.clock.now_ms(),
        })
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
        anyhow::ensure!(
            captured.session_id == self.session.id
                && captured.exchange_id == interaction.id
                && interaction.session_id == self.session.id,
            "checkpoint result crosses exchange ownership"
        );
        let current_scope = interaction.turn.last().map(|turn| &turn.provider().scope);
        let owner_current = match &captured.owner {
            CaptureOwner::BeforeSubmission => current_scope.is_none(),
            CaptureOwner::Invocation { scope } => {
                current_scope == Some(scope)
                    && interaction.turn.last().is_some_and(|turn| {
                        matches!(turn.state(), crate::turn::TurnState::Finished { .. })
                    })
            }
        };
        if !owner_current
            || interaction.checkpoint_before != captured.expected_before
            || interaction
                .finalization_outcome()
                .is_some_and(|outcome| outcome != captured.outcome)
            || self.interaction_provider_change_index(interaction)?.paths() != &captured.paths
        {
            return Ok(None);
        }
        self.store
            .require_settled_descendants(interaction)
            .context("closing checkpoint requires settled child work")?;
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
        self.commit_final_checkpoint_as(
            ClosingExchange::Borrowed(interaction),
            captured,
            outcome,
            None,
        )
    }

    /// Commit the capture with the outcome established by final owner settlement.
    pub(super) fn commit_owned_final_checkpoint(
        &mut self,
        interaction: &mut crate::exchange::ActiveExchange,
        captured: FinalCheckpointResult,
        outcome: crate::exchange::ExchangeOutcome,
        task_events: &mut Vec<SessionEvent>,
    ) -> Result<FinalCheckpointCommit> {
        self.commit_final_checkpoint_as(
            ClosingExchange::Owned(interaction),
            captured,
            outcome,
            Some(task_events),
        )
    }

    fn commit_final_checkpoint_as(
        &mut self,
        mut interaction: ClosingExchange<'_>,
        captured: FinalCheckpointResult,
        outcome: crate::exchange::ExchangeOutcome,
        task_events: Option<&mut Vec<SessionEvent>>,
    ) -> Result<FinalCheckpointCommit> {
        let Some(captured) = self.stage_final_checkpoint(interaction.record_mut(), captured)?
        else {
            return Ok(FinalCheckpointCommit::Stale);
        };
        let checkpoint_id = captured.checkpoint.id.clone();
        let mut fields = CheckpointFields {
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
            finalization_error: None,
        };
        let now = self.clock.now_ms();
        let task_close =
            task_events.is_some() && self.task_owns_exchange_progress(interaction.record_mut())?;
        let mut decision = None;
        fields.swap_into(interaction.record_mut());
        let committed = interaction.commit_finish(outcome, now, |settled, receipt| {
            if task_close {
                decision = self.store.save_foreground_task_close(
                    settled,
                    Some(crate::storage::ForegroundCloseCheckpoint {
                        checkpoint: &captured.checkpoint,
                        previous_before: fields.before.as_deref(),
                        previous_after: fields.after.as_deref(),
                        settlement: receipt,
                    }),
                )?;
                Ok(())
            } else {
                self.store.save_event_final_checkpoint(
                    &captured.checkpoint,
                    settled,
                    fields.before.as_deref(),
                    fields.after.as_deref(),
                )
            }
        });
        if committed.is_err() {
            fields.swap_into(interaction.record_mut());
        }
        committed?;
        if !task_close {
            self.store
                .publish_checkpoint_exchange(interaction.record_mut())?;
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

    /// Close the root exchange and commit its task decision without a closing checkpoint.
    pub(super) fn close_foreground_without_checkpoint(
        &mut self,
        exchange: &mut crate::exchange::ActiveExchange,
        outcome: crate::exchange::ExchangeOutcome,
        events: &mut Vec<SessionEvent>,
    ) -> Result<()> {
        let task_close = self.task_owns_exchange_progress(exchange)?;
        let mut decision = None;
        ClosingExchange::Owned(exchange).commit_finish(
            outcome,
            self.clock.now_ms(),
            |closed, _| {
                if task_close {
                    decision = self.store.save_foreground_task_close(closed, None)?;
                    Ok(())
                } else {
                    self.store.save_event_exchange_close(closed)
                }
            },
        )?;
        self.publish_task_close(decision, events)
    }

    pub(super) fn publish_task_close(
        &self,
        decision: Option<crate::task::TaskKind>,
        events: &mut Vec<SessionEvent>,
    ) -> Result<()> {
        match decision {
            Some(crate::task::TaskKind::Plan) => {
                if let Some(task) = self.task_controller.current()?
                    && let crate::task::WorkflowSnapshot::Plan { plan } = &task.workflow
                    && plan.artifact.state == PlanState::Failed
                {
                    events.push(self.event(
                        "plan_generation_failed",
                        json!({
                            "plan":plan.artifact,
                            "reason":"planning stopped without submitting the canonical plan",
                        }),
                    )?);
                }
            }
            Some(crate::task::TaskKind::Goal | crate::task::TaskKind::Implement) => {
                if let Some(goal) = self.current_goal()? {
                    events.push(self.event("goal_changed", serde_json::to_value(goal)?)?);
                }
            }
            None => {}
        }
        Ok(())
    }
}
