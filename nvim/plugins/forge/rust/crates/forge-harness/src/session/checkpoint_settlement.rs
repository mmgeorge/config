use super::*;

/// Capture final workspace evidence without retaining mutable host state.
pub(crate) struct FinalCheckpointJob {
    edits: Option<reported_edits::EditCapture>,
    checkpoint: GitCheckpoint,
    objects: crate::history::objects::ObjectStore,
    repositories: Arc<forge_git::store::RepositoryStore>,
    diff: Arc<forge_diff::engine::DiffEngine>,
    session_id: String,
    exchange_id: String,
    scope: Option<crate::session::provider::InvocationScope>,
    before: Option<Arc<crate::session::checkpoints::CheckpointRecord>>,
    provider_changes: ProviderChangeIndex,
    outcome: crate::session::ExchangeOutcome,
    captured_at_ms: i64,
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
            scope: self.scope,
            expected_before,
            provider_changes: self.provider_changes,
            outcome: self.outcome,
            checkpoint: Arc::unwrap_or_clone(checkpoint),
            checkpoint_diff_text,
        })
    }
}

/// Retain final workspace evidence until its authorizing host revision is validated.
pub(crate) struct FinalCheckpointResult {
    edits_revision: Option<usize>,
    reported_edits: Option<Arc<forge_exchange::change::replay::ReportedEdits>>,
    session_id: String,
    exchange_id: String,
    scope: Option<crate::session::provider::InvocationScope>,
    expected_before: Option<String>,
    provider_changes: ProviderChangeIndex,
    outcome: crate::session::ExchangeOutcome,
    checkpoint: crate::session::checkpoints::CheckpointRecord,
    checkpoint_diff_text: String,
}

/// Distinguish committed workspace evidence from a capture invalidated by newer work.
pub(crate) enum FinalCheckpointCommit {
    /// The captured checkpoint and complete exchange were committed together.
    Committed,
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
                crate::error::display_error_chain(&error),
            )),
        }
    }

    /// Describe lost workspace rollback without replacing the exchange outcome.
    pub(crate) fn unavailable_reason(self) -> Option<String> {
        let reason = match self {
            Self::Committed => return None,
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
    checkpoint_diff: Option<String>,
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
            &mut self.checkpoint_diff,
            &mut exchange.checkpoint_diff_text,
        );
        std::mem::swap(
            &mut self.finalization_error,
            &mut exchange.finalization_error,
        );
    }
}

impl Session {
    /// Capture final-checkpoint authority and inputs after initial checkpoint collection.
    pub(crate) fn prepare_final_checkpoint(
        &self,
        interaction: &Exchange,
        outcome: crate::session::ExchangeOutcome,
    ) -> Result<FinalCheckpointJob> {
        crate::error::ensure!(
            interaction.session_id == self.info.id,
            "checkpoint capture crosses session ownership"
        );
        crate::error::ensure!(
            interaction.finalization_outcome() == Some(outcome)
                || (interaction.cancellation_requested && interaction.state() == outcome.state()),
            "checkpoint capture requires the admitted finalization outcome"
        );
        let scope = if let Some(turn) = interaction.turn.last() {
            let scope = &turn.provider().scope;
            let thread = scope.thread();
            crate::error::ensure!(
                thread.session_id().as_str() == self.info.id
                    && thread.agent_id().as_str() == interaction.agent_id
                    && scope.exchange_id.as_str() == interaction.id,
                "checkpoint capture crosses invocation ownership"
            );
            crate::error::ensure!(
                matches!(turn.state(), forge_exchange::turn::TurnState::Finished { .. }),
                "checkpoint capture requires terminal native work"
            );
            Some(scope.clone())
        } else {
            None
        };
        let before = if let Some(expected) = interaction.checkpoint_before.as_deref() {
            Some(
                self.workspace_baseline
                    .as_ref()
                    .filter(|checkpoint| checkpoint.id == expected)
                    .context("exchange lost its initial checkpoint")?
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
                .filter(|edits| edits.exchange_id.as_str() == interaction.id)
                .map(reported_edits::RootEdits::capture),
            checkpoint: self
                .checkpoint
                .clone()
                .context("Git checkpoint adapter is missing")?,
            objects: self.store.objects.clone(),
            repositories: self.runtime.repositories.clone(),
            diff: self.runtime.diff.clone(),
            session_id: self.info.id.clone(),
            exchange_id: interaction.id.clone(),
            scope,
            before,
            provider_changes: self.interaction_provider_change_index(interaction),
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
            captured.session_id == self.info.id
                && captured.exchange_id == interaction.id
                && interaction.session_id == self.info.id
                && crate::workspace::same(&captured.checkpoint.workspace, &self.info.workspace),
            "checkpoint result crosses exchange ownership"
        );
        let turn = interaction.turn.last();
        let same_turn = turn.map(|turn| &turn.provider().scope) == captured.scope.as_ref();
        if !same_turn
            || turn.is_some_and(|turn| !matches!(turn.state(), forge_exchange::turn::TurnState::Finished { .. }))
            || captured.edits_revision
                != self
                    .reported_edits
                    .as_ref()
                    .filter(|edits| edits.exchange_id.as_str() == interaction.id)
                    .map(reported_edits::RootEdits::revision)
            || interaction.checkpoint_before != captured.expected_before
            || interaction
                .finalization_outcome()
                .is_some_and(|outcome| outcome != captured.outcome)
            || self.interaction_provider_change_index(interaction).paths()
                != captured.provider_changes.paths()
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
        let task_close = if task_events.is_some() {
            phase.is_some() || approval.is_some() || self.task_owns_exchange_progress(interaction)?
        } else {
            self.task_owns_question_gate(interaction)?
        };
        let mut decision = None;
        let settled_children = self.prepare_child_settlement(interaction)?;
        fields.swap_into(interaction);
        let store = &mut self.store;
        let committed = interaction.commit_finish(outcome, now, |settled| {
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
                    &settled_children,
                )?;
                Ok(())
            } else {
                store.save_final_checkpoint(
                    &captured.checkpoint,
                    settled,
                    fields.before.as_deref(),
                    fields.after.as_deref(),
                    &settled_children,
                )
            }
        });
        if let Err(error) = committed {
            fields.swap_into(interaction);
            if HistoryStore::closing_manifest_unavailable(&error) {
                return Ok(FinalCheckpointCommit::Unavailable(
                    crate::error::display_error_chain(&error),
                ));
            }
            return Err(error);
        }
        self.review_approval_release(&interaction.id);
        self.remember_following_usage(interaction);
        self.reported_edits.take();
        self.workspace_baseline.take();
        if !task_close {
            self.store.publish_exchange_membership(interaction)?;
        }
        if let Some(events) = task_events {
            self.publish_task_close(decision, events)?;
        }
        Ok(FinalCheckpointCommit::Committed)
    }

    pub(super) fn task_owns_exchange_progress(&self, exchange: &Exchange) -> Result<bool> {
        Ok(self
            .tasks
            .current()?
            .is_some_and(|task| task.owns_exchange_progress(&exchange.id)))
    }

    /// Check whether the closing exchange owns a required answer for the current task.
    pub(super) fn task_owns_question_gate(&self, exchange: &Exchange) -> Result<bool> {
        Ok(self
            .tasks
            .current()?
            .is_some_and(|task| task.owns_question_gate(&exchange.id)))
    }

    /// Close the root exchange and commit its task decision without a closing checkpoint.
    pub(super) fn close_foreground_without_checkpoint(
        &mut self,
        exchange: &mut Exchange,
        outcome: crate::session::ExchangeOutcome,
        events: &mut Vec<SessionEvent>,
        phase: Option<&crate::session::tasks::PreparedPhaseClose>,
    ) -> Result<()> {
        let settled_children = self.prepare_child_settlement(exchange)?;
        let approval = self.approval_prepare(exchange, outcome)?;
        let task_close = phase.is_some()
            || approval.is_some()
            || self.task_owns_exchange_progress(exchange)?;
        let mut decision = None;
        let store = &mut self.store;
        exchange.commit_finish(outcome, self.clock.now_ms(), |closed| {
            if task_close {
                decision = store.exchange_close_commit_with_children(
                    closed,
                    None,
                    approval,
                    phase,
                    &settled_children,
                )?;
                Ok(())
            } else {
                store.save_exchange_close(closed, &settled_children)
            }
        })?;
        self.review_approval_release(&exchange.id);
        self.reported_edits.take();
        self.workspace_baseline.take();
        self.remember_following_usage(exchange);
        self.publish_task_close(decision, events)
    }

    /// Indicate that an acknowledged Stop still owes a durable close.
    pub(crate) fn stopped_close_pending(&self) -> bool {
        self.stopped_exchange.is_some()
    }

    /// Capture the workspace after the provider stops the turn.
    pub(crate) fn prepare_stopped_checkpoint(&self) -> Result<Option<FinalCheckpointJob>> {
        self.stopped_exchange
            .as_deref()
            .map(|exchange| {
                self.prepare_final_checkpoint(exchange, crate::session::ExchangeOutcome::Cancelled)
            })
            .transpose()
    }

    /// Commit the acknowledged Stop's checkpoint, or record why comparison failed.
    pub(crate) fn finish_stopped_close(
        &mut self,
        capture: Option<Result<FinalCheckpointResult>>,
        foreground: Option<&mut ForegroundTurn>,
    ) -> Result<Vec<SessionEvent>> {
        let mut events = self.absorb_stopped_native_checkpoint(foreground)?;
        let mut exchange = self
            .stopped_exchange
            .take()
            .context("missing stopped exchange for closing checkpoint")?;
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
            let result = self.prepare_child_settlement(&mut exchange).and_then(|children| {
                self.store.save_exchange_close(&exchange, &children)
            });
            if let Err(error) = result {
                self.stopped_exchange = Some(exchange);
                return Err(error);
            }
            self.remember_following_usage(&exchange);
            self.reported_edits.take();
            self.workspace_baseline.take();
        }
        events.extend(self.update_live_exchange(*exchange)?.document_event()?);
        Ok(events)
    }

    /// Capture any native checkpoint boundary delivered with a stopped turn's interruption
    /// before committing its single closing transaction, without running post-settlement patching.
    fn absorb_stopped_native_checkpoint(
        &mut self,
        foreground: Option<&mut ForegroundTurn>,
    ) -> Result<Vec<SessionEvent>> {
        let now_ms = self.clock.now_ms();
        if let Some(
            ForegroundTurn::Active { transaction, .. },
        ) = foreground
        {
            transaction.event_claim = None;
            if let Some(exchange) = self.stopped_exchange.as_deref_mut() {
                read_interrupted_turns(
                    &mut transaction.pending_session_observations,
                    &mut transaction.native.events,
                    |address, completed| {
                        if let Ok(Some(terminal)) =
                            exchange.prepare_terminal_turn(&address, completed, now_ms)
                        {
                            exchange.apply_terminal_turn(&terminal);
                        }
                    },
                );
            }
        }
        self.drain_session_events()
    }

    /// Record the native rewind checkpoint delivered by a stopped turn's interrupt completion
    /// when Stop closed the exchange immediately (without a deferred git checkpoint).
    pub(crate) fn record_stopped_native_checkpoint(
        &mut self,
        foreground: &mut ForegroundTurn,
    ) -> Result<()> {
        let ForegroundTurn::Active { transaction, .. } =
            foreground
        else {
            return Ok(());
        };
        let exchange = transaction.context.exchange.record();
        let mut boundary = None;
        read_interrupted_turns(
            &mut transaction.pending_session_observations,
            &mut transaction.native.events,
            |address, completed| {
                // Child turns share the root exchange ID but own their own checkpoints.
                if exchange.has_turn(&address)
                    && let Some(checkpoint_id) = completed.result().checkpoint_id()
                {
                    boundary = Some((address.scope.turn_id, checkpoint_id.clone()));
                }
            },
        );
        if let Some((turn_id, checkpoint_id)) = boundary {
            self.store.save_stopped_turn_boundary(
                &self.info.id,
                &exchange.id,
                turn_id.as_str(),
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
                if let Some(task) = self.tasks.current()?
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

/// Visit completions queued before the foreground released its native event stream.
fn read_interrupted_turns(
    pending: &mut std::collections::VecDeque<QueueItem>,
    native: &mut crate::session::provider::events::HarnessEventStream,
    mut visit: impl FnMut(forge_provider_api::TurnAddress, &forge_provider_api::CompletedTurn),
) {
    for observation in pending
        .drain(..)
        .chain(std::iter::from_fn(|| native.try_next().ok().flatten()))
    {
        let QueueItem::Event(ref event @ HarnessEvent::Native {
            event: ref native_event,
            ..
        }) = observation
        else {
            continue;
        };
        if let ProviderEvent::Turn {
            event: forge_provider_api::TurnEvent::Completed(completed),
            ..
        } = native_event.as_ref()
            && let Some(address) = event.turn()
        {
            visit(address, completed);
        }
    }
}
