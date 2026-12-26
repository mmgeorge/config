use super::*;

/// Capture final workspace evidence without retaining mutable host state.
pub(crate) struct FinalCheckpointJob {
    edits: Option<edits::EditCapture>,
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
        let edits = match (ledger, self.before) {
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
                    .submit_wait(move |_| Ok(ledger.seal(&objects, &baseline, &after, &id)))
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
            edits,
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
    edits: Option<Arc<forge_exchange::change::replay::Edits>>,
    session_id: String,
    exchange_id: String,
    scope: Option<crate::session::provider::InvocationScope>,
    expected_before: Option<String>,
    provider_changes: ProviderChangeIndex,
    outcome: crate::session::ExchangeOutcome,
    checkpoint: crate::session::checkpoints::CheckpointRecord,
    checkpoint_diff_text: String,
}

impl FinalCheckpointResult {
    fn into_fields(
        self,
        exchange: &Exchange,
        outcome: ExchangeOutcome,
    ) -> (
        crate::session::checkpoints::CheckpointRecord,
        CheckpointFields,
    ) {
        let id = self.checkpoint.id.clone();
        let fields = CheckpointFields {
            edits: self.edits,
            before: Some(self.expected_before.unwrap_or_else(|| id.clone())),
            after: Some(id),
            checkpoint_diff: Some(self.checkpoint_diff_text),
            finalization_error: exchange
                .finalization_error
                .clone()
                .filter(|_| outcome == ExchangeOutcome::Failed),
        };
        (self.checkpoint, fields)
    }
}

struct CheckpointFields {
    edits: Option<Arc<forge_exchange::change::replay::Edits>>,
    before: Option<String>,
    after: Option<String>,
    checkpoint_diff: Option<String>,
    finalization_error: Option<String>,
}

impl CheckpointFields {
    fn apply_to(self, exchange: &mut Exchange) {
        exchange.metrics.edits = self.edits;
        exchange.checkpoint_before = self.before;
        exchange.checkpoint_after = self.after;
        exchange.checkpoint_diff_text = self.checkpoint_diff;
        exchange.finalization_error = self.finalization_error;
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
                matches!(
                    turn.state(),
                    forge_exchange::turn::TurnState::Finished { .. }
                ),
                "checkpoint capture requires terminal native work"
            );
            Some(scope.clone())
        } else {
            None
        };
        let before = if let Some(expected) = interaction.checkpoint_before.as_deref() {
            Some(
                self.edits
                    .as_ref()
                    .and_then(|edits| edits.baseline.as_ref())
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
                .edits
                .as_ref()
                .filter(|edits| edits.exchange_id.as_str() == interaction.id)
                .map(edits::ExchangeEdits::capture),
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
            || turn.is_some_and(|turn| {
                !matches!(
                    turn.state(),
                    forge_exchange::turn::TurnState::Finished { .. }
                )
            })
            || captured.edits_revision
                != self
                    .edits
                    .as_ref()
                    .filter(|edits| edits.exchange_id.as_str() == interaction.id)
                    .map(edits::ExchangeEdits::revision)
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

    /// Save the exchange's outcome with its final checkpoint, child agents and task decision.
    ///
    /// Close without a checkpoint if the capture failed or the workspace changed after it.
    pub(crate) fn save_close(
        &mut self,
        exchange: &mut Exchange,
        outcome: ExchangeOutcome,
        capture: Option<Result<FinalCheckpointResult>>,
        phase: Option<&crate::session::tasks::PreparedPhaseClose>,
    ) -> Result<Vec<EditorUpdate>> {
        let unavailable = match capture {
            None => None,
            Some(Err(error)) => Some(crate::error::display_error_chain(&error)),
            Some(Ok(capture)) => match self.stage_final_checkpoint(exchange, capture)? {
                None => Some("closing checkpoint became stale".to_owned()),
                Some(capture) => match self.commit_close(exchange, outcome, Some(capture), phase) {
                    Err(error) if HistoryStore::closing_manifest_unavailable(&error) => {
                        Some(crate::error::display_error_chain(&error))
                    }
                    committed => return committed,
                },
            },
        };
        if let Some(reason) = unavailable {
            tracing::warn!(exchange_id = exchange.id, %reason, "closing without a final checkpoint");
            let lost = format!("Workspace rollback is unavailable for this exchange: {reason}");
            exchange.finalization_error = match exchange.finalization_error.take() {
                Some(failure) if outcome == ExchangeOutcome::Failed => {
                    Some(format!("{failure}\n{lost}"))
                }
                _ => Some(lost),
            };
        }
        self.commit_close(exchange, outcome, None, phase)
    }

    /// Finish and save a copy, replacing the exchange only after its transaction commits.
    ///
    /// A failed save leaves the exchange unchanged so `save_close` can retry without a checkpoint.
    fn commit_close(
        &mut self,
        exchange: &mut Exchange,
        outcome: ExchangeOutcome,
        capture: Option<FinalCheckpointResult>,
        phase: Option<&crate::session::tasks::PreparedPhaseClose>,
    ) -> Result<Vec<EditorUpdate>> {
        let approval = self.approval_prepare(exchange, outcome)?;
        let mut closed = exchange.clone();
        let children = self.child_summaries(&closed.id)?;
        let settled_children = self.prepare_child_settlement(&mut closed, &children)?;
        let checkpoint = capture.map(|capture| {
            let (checkpoint, fields) = capture.into_fields(exchange, outcome);
            fields.apply_to(&mut closed);
            checkpoint
        });
        closed.finish(outcome, self.clock.now_ms())?;
        let closing = checkpoint
            .as_ref()
            .map(|checkpoint| crate::history::ClosingCheckpoint {
                checkpoint,
                previous_before: exchange.checkpoint_before.as_deref(),
                previous_after: exchange.checkpoint_after.as_deref(),
            });
        let decision = self.store.close_exchange(
            &closed,
            closing,
            &settled_children,
            |active, workspace_changed| {
                crate::session::tasks::task_outcome_apply(
                    active,
                    &closed,
                    workspace_changed,
                    approval,
                    phase,
                )
            },
        )?;
        *exchange = closed;
        self.review_approval_release(&exchange.id);
        self.remember_following_usage(exchange);
        self.edits.take();
        self.task_close_event(decision)
    }

    /// Check whether Stop still owes the exchange its final workspace checkpoint.
    pub(crate) fn stopped_close_pending(&self) -> bool {
        self.exchange.as_ref().is_some_and(ActiveExchange::stopped)
    }

    pub(crate) fn prepare_stopped_checkpoint(&self) -> Result<Option<FinalCheckpointJob>> {
        self.exchange
            .as_ref()
            .filter(|active| active.stopped())
            .map(|active| {
                self.prepare_final_checkpoint(active.record(), ExchangeOutcome::Cancelled)
            })
            .transpose()
    }

    /// Save a stopped exchange with its closing checkpoint, or keep it open if saving fails.
    ///
    /// A second Stop can request another capture before the first is saved. The first one closes the
    /// exchange, and the other has nothing left to do.
    pub(crate) fn finish_stopped_close(
        &mut self,
        capture: Result<FinalCheckpointResult>,
    ) -> Result<Vec<EditorUpdate>> {
        let Some(mut active) = self.exchange.take_if(|active| active.stopped()) else {
            return Ok(Vec::new());
        };
        let saved = self.save_close(
            active.record_mut(),
            ExchangeOutcome::Cancelled,
            Some(capture),
            None,
        );
        let mut events = match saved {
            Ok(events) => events,
            Err(error) => {
                self.exchange = Some(active);
                return Err(error);
            }
        };
        events.extend(
            self.update_shared_exchange(active.shared_mut())?
                .into_update(),
        );
        Ok(events)
    }

    fn task_close_event(
        &self,
        decision: Option<crate::task::TaskKind>,
    ) -> Result<Vec<EditorUpdate>> {
        let mut events = Vec::new();
        match decision {
            Some(crate::task::TaskKind::Plan) => {
                if let Some(task) = self.tasks.current()?
                    && let crate::task::WorkflowSnapshot::Plan { plan } = &task.workflow
                    && plan.artifact.state == PlanState::Failed
                {
                    events.push(self.state_changed()?);
                }
            }
            Some(crate::task::TaskKind::Goal | crate::task::TaskKind::Implement) => {
                if self
                    .tasks
                    .current()?
                    .is_some_and(|task| task.kind() != crate::task::TaskKind::Plan)
                {
                    events.push(self.state_changed()?);
                }
            }
            None => {}
        }
        Ok(events)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::session::provider::{ProviderEvent, TurnAddress, TurnEvent, test_support};
    use forge_provider_api::agent as native;

    /// A partial change here would make the retry without a checkpoint save a wrong exchange.
    /// Public calls run both attempts together, so they cannot see the exchange between them.
    #[tokio::test]
    async fn failed_close_leaves_the_exchange_unchanged_for_a_retry_without_a_checkpoint()
    -> Result<()> {
        let workspace = crate::session::test::repository();
        let data = tempfile::tempdir()?;
        let mut live = crate::session::test::fixture_state(workspace.path(), data.path());
        let mut exchange = running_exchange(&mut live).await?;
        exchange.begin_finalization(ExchangeOutcome::Cancelled, 100)?;
        live.store.begin_exchange_close(&exchange, 100)?;
        let before = exchange.clone();
        let database = crate::history::test::raw_connection(data.path())?;
        database.execute_batch(
            "CREATE TRIGGER refuse_summary BEFORE UPDATE ON exchange_summary
             BEGIN SELECT RAISE(ABORT, 'summary refused'); END;",
        )?;

        let capture = captured_checkpoint(&live, &exchange)?;
        let error = live
            .commit_close(
                &mut exchange,
                ExchangeOutcome::Cancelled,
                Some(capture),
                None,
            )
            .err()
            .context("refused summary was acknowledged")?;
        let reason = crate::error::display_error_chain(&error);
        assert!(reason.contains("summary refused"), "{reason}");
        assert_eq!(exchange, before);
        assert!(exchange.metrics.agent_totals.is_none());
        assert_eq!(exchange.metrics.agent_revision, 0);

        database.execute_batch("DROP TRIGGER refuse_summary;")?;
        live.commit_close(&mut exchange, ExchangeOutcome::Cancelled, None, None)?;
        assert_eq!(exchange.state(), ExchangeState::Cancelled);
        assert!(exchange.checkpoint_after.is_none());
        assert_eq!(exchange.metrics.agent_revision, 1);
        let saved = live
            .store
            .load_exchange(&exchange.id)?
            .context("closed exchange")?;
        assert_eq!(saved.state(), ExchangeState::Cancelled);
        Ok(())
    }

    /// Open an exchange whose turn and child agent are both still running.
    async fn running_exchange(live: &mut Session) -> Result<Exchange> {
        let mut exchange = live.test_open_exchange("Survey the orchard", 100).await?;
        let address = crate::history::test::allocate_fixture_turn(&live.store, &exchange, 100)?;
        let started = ProviderEvent::Turn {
            thread_id: address.thread_id.clone(),
            turn_id: address.turn_id.clone(),
            event: TurnEvent::Started(forge_provider_api::turn::TurnStarted::new(100)),
        };
        let scope = address.scope.clone().into();
        crate::session::fixture::start(&mut live.store, &mut exchange, &scope, &started)?;
        live.update_live_exchange(exchange.clone())?;
        let child = test_support::native_event(address.scope.clone(), child_started(&address)?);
        live.apply_session_event(QueueItem::Event(child))?;
        assert_eq!(live.child_summaries(&exchange.id)?.len(), 1);
        Ok(exchange)
    }

    fn child_started(parent: &TurnAddress) -> Result<ProviderEvent> {
        let agent_id = forge_provider_api::AgentId::new("scout")?;
        let thread = forge_thread_identity::ThreadIdentity::new(
            parent.scope.thread().session_id().clone(),
            agent_id.clone(),
        )?;
        Ok(ProviderEvent::Agent {
            agent_id,
            event: native::AgentEvent::Lifecycle {
                event: native::AgentLifecycleEvent::Started {
                    agent: Arc::new(native::AgentDescription {
                        model: None,
                        reasoning_effort: None,
                        parent_agent_id: None,
                        delegation: None,
                        thread_id: Some(thread.thread_id()),
                        definition: native::AgentProfile::Known("explorer".into()),
                        nickname: Some("Scout".into()),
                        task: None,
                    }),
                    state: native::AgentActiveState::Running,
                },
            },
        })
    }

    fn captured_checkpoint(live: &Session, exchange: &Exchange) -> Result<FinalCheckpointResult> {
        let mut checkpoint = crate::session::checkpoints::CheckpointRecord {
            id: String::new(),
            session_id: exchange.session_id.clone(),
            workspace: live.info.workspace.clone(),
            head: "UNBORN".into(),
            tree: None,
            retained: None,
            file: Vec::new(),
            deleted: Vec::new(),
            checkout: Default::default(),
            excluded: Default::default(),
            created_at_ms: 100,
        };
        checkpoint.id = live.store.checkpoint_identity(&checkpoint)?;
        Ok(FinalCheckpointResult {
            edits_revision: None,
            edits: None,
            session_id: exchange.session_id.clone(),
            exchange_id: exchange.id.clone(),
            scope: None,
            expected_before: None,
            provider_changes: ProviderChangeIndex::default(),
            outcome: ExchangeOutcome::Cancelled,
            checkpoint,
            checkpoint_diff_text: String::new(),
        })
    }
}
