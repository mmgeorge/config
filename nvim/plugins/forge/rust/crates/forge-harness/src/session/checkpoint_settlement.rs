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
    /// Attach only the capture that survived the provider's acknowledgement.
    fn apply_to(
        mut self,
        exchange: &mut Exchange,
        outcome: ExchangeOutcome,
    ) -> Result<crate::session::checkpoints::CheckpointRecord> {
        self.checkpoint.id = forge_history::artifact::checkpoint_identity(&self.checkpoint)?;
        exchange.metrics.edits = self.edits;
        exchange.checkpoint_before = Some(self.expected_before.unwrap_or_else(|| self.checkpoint.id.clone()));
        exchange.checkpoint_after = Some(self.checkpoint.id.clone());
        exchange.checkpoint_diff_text = Some(self.checkpoint_diff_text);
        if outcome != ExchangeOutcome::Failed {
            exchange.finalization_error = None;
        }
        Ok(self.checkpoint)
    }
}

/// Capture final-checkpoint authority and inputs after initial checkpoint collection.
pub(super) fn prepare_final_checkpoint(
    session: &Session,
    interaction: &Exchange,
    outcome: crate::session::ExchangeOutcome,
) -> Result<FinalCheckpointJob> {
    crate::error::ensure!(
        interaction.session_id == session.info.id,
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
            thread.session_id().as_str() == session.info.id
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
            session.edits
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
        edits: session
            .edits
            .as_ref()
            .filter(|edits| edits.exchange_id.as_str() == interaction.id)
            .map(edits::ExchangeEdits::capture),
        checkpoint: session
            .checkpoint
            .clone()
            .context("Git checkpoint adapter is missing")?,
        objects: session.store.objects.clone(),
        repositories: session.runtime.repositories.clone(),
        diff: session.runtime.diff.clone(),
        session_id: session.info.id.clone(),
        exchange_id: interaction.id.clone(),
        scope,
        before,
        provider_changes: session.interaction_provider_change_index(interaction),
        outcome,
        captured_at_ms: session.clock.now_ms(),
    };
    Ok(job)
}

/// Discard a capture invalidated by late activity. Check again after provider
/// acknowledgement because the session continues processing input while waiting.
pub(super) fn current_checkpoint(
    session: &Session,
    interaction: &Exchange,
    captured: FinalCheckpointResult,
) -> Result<Option<FinalCheckpointResult>> {
    crate::error::ensure!(
        captured.session_id == session.info.id
            && captured.exchange_id == interaction.id
            && interaction.session_id == session.info.id
            && crate::workspace::same(&captured.checkpoint.workspace, &session.info.workspace),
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
            != session
                .edits
                .as_ref()
                .filter(|edits| edits.exchange_id.as_str() == interaction.id)
                .map(edits::ExchangeEdits::revision)
        || interaction.checkpoint_before != captured.expected_before
        || interaction
            .finalization_outcome()
            .is_some_and(|outcome| outcome != captured.outcome)
        || session.interaction_provider_change_index(interaction).paths()
            != captured.provider_changes.paths()
    {
        return Ok(None);
    }
    Ok(Some(captured))
}

/// Save the exchange's outcome with its final checkpoint, child agents and task decision.
///
/// Close without a checkpoint if the capture failed or the workspace changed after it.
pub(super) fn save_close(
    session: &mut Session,
    exchange: &mut Exchange,
    outcome: ExchangeOutcome,
    capture: Option<Result<FinalCheckpointResult>>,
    phase: Option<&crate::session::tasks::PreparedPhaseClose>,
) -> Result<Vec<EditorUpdate>> {
    let unavailable = match capture {
        None => None,
        Some(Err(error)) => Some(crate::error::display_error_chain(&error)),
        Some(Ok(capture)) => match current_checkpoint(session, exchange, capture)? {
            None => Some("closing checkpoint became stale".to_owned()),
            Some(capture) => match commit_close(session, exchange, outcome, Some(capture), phase) {
                Err(error) if crate::history::exchange_close::closing_manifest_unavailable(&error) => {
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
    commit_close(session, exchange, outcome, None, phase)
}

/// Finish and save a copy, replacing the exchange only after its transaction commits.
///
/// A failed save leaves the exchange unchanged so `save_close` can retry without a checkpoint.
fn commit_close(
    session: &mut Session,
    exchange: &mut Exchange,
    outcome: ExchangeOutcome,
    capture: Option<FinalCheckpointResult>,
    phase: Option<&crate::session::tasks::PreparedPhaseClose>,
) -> Result<Vec<EditorUpdate>> {
    let approval = super::plan_review::approval::approval_prepare(session, exchange, outcome)?;
    let mut closed = exchange.clone();
    let children = super::agent_events::child_summaries(session, &closed.id)?;
    let settled_children = super::agent_events::prepare_child_settlement(session, &mut closed, &children)?;
    let checkpoint = capture
        .map(|capture| capture.apply_to(&mut closed, outcome))
        .transpose()?;
    closed.finish(outcome, session.clock.now_ms())?;
    let closing = checkpoint
        .as_ref()
        .map(|checkpoint| crate::history::ClosingCheckpoint {
            checkpoint,
            previous_before: exchange.checkpoint_before.as_deref(),
            previous_after: exchange.checkpoint_after.as_deref(),
        });
    let decision = crate::history::task::close_exchange(
        &mut session.store,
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
    super::plan_review::approval::review_approval_release(session, &exchange.id);
    super::stop::remember_following_usage(session, exchange);
    session.edits.take();
    task_close_event(session, decision)
}

/// Check whether Stop still owes the exchange its final workspace checkpoint.
pub(super) fn stopped_close_pending(session: &Session) -> bool {
    session.exchange.as_ref().is_some_and(ActiveExchange::stopped)
}

pub(super) fn prepare_stopped_checkpoint(session: &Session) -> Result<Option<FinalCheckpointJob>> {
    session.exchange
        .as_ref()
        .filter(|active| active.stopped())
        .map(|active| {
            prepare_final_checkpoint(session, active.record(), ExchangeOutcome::Cancelled)
        })
        .transpose()
}

/// Save a stopped exchange with its closing checkpoint, or keep it open if saving fails.
pub(super) fn finish_stopped_close(
    session: &mut Session,
    capture: Result<FinalCheckpointResult>,
) -> Result<Vec<EditorUpdate>> {
    let Some(mut active) = session.exchange.take_if(|active| active.stopped()) else {
        return Ok(Vec::new());
    };
    let saved = save_close(session,
        active.record_mut(),
        ExchangeOutcome::Cancelled,
        Some(capture),
        None,
    );
    let mut events = match saved {
        Ok(events) => events,
        Err(error) => {
            session.exchange = Some(active);
            return Err(error);
        }
    };
    events.extend(
        super::exchange::timeline_updates::update_shared_exchange(session, active.shared_mut())?
            .into_update(),
    );
    Ok(events)
}

fn task_close_event(
    session: &Session,
    decision: Option<crate::task::TaskKind>,
) -> Result<Vec<EditorUpdate>> {
    let mut events = Vec::new();
    match decision {
        Some(crate::task::TaskKind::Plan) => {
            if let Some(task) = session.tasks.current()?
                && let crate::task::WorkflowSnapshot::Plan { plan } = &task.workflow
                && plan.artifact.state == PlanState::Failed
            {
                events.push(session.state_changed()?);
            }
        }
        Some(crate::task::TaskKind::Goal | crate::task::TaskKind::Implement) => {
            if session
                .tasks
                .current()?
                .is_some_and(|task| task.kind() != crate::task::TaskKind::Plan)
            {
                events.push(session.state_changed()?);
            }
        }
        None => {}
    }
    Ok(events)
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
        crate::history::exchange::writes::begin_exchange_close(&mut live.store, &exchange, 100)?;
        let before = exchange.clone();
        let database = crate::history::test::raw_connection(data.path())?;
        database.execute_batch(
            "CREATE TRIGGER refuse_summary BEFORE UPDATE ON exchange_summary
             BEGIN SELECT RAISE(ABORT, 'summary refused'); END;",
        )?;

        let capture = captured_checkpoint(&live, &exchange);
        let error = commit_close(&mut live,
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
        commit_close(&mut live, &mut exchange, ExchangeOutcome::Cancelled, None, None)?;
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
        let mut exchange = super::exchange::open_exchange::test_open_exchange(live, "Survey the orchard", 100).await?;
        let address = crate::history::test::allocate_fixture_turn(&live.store, &exchange, 100)?;
        let started = ProviderEvent::Turn {
            thread_id: address.thread_id.clone(),
            turn_id: address.turn_id.clone(),
            event: TurnEvent::Started(forge_provider_api::turn::TurnStarted::new(100)),
        };
        let scope = address.scope.clone().into();
        crate::session::fixture::start(&mut live.store, &mut exchange, &scope, &started)?;
        super::exchange::timeline_updates::update_live_exchange(live, exchange.clone())?;
        let child = test_support::native_event(address.scope.clone(), child_started(&address)?);
        super::provider_events::apply_session_event(live, QueueItem::Event(child))?;
        assert_eq!(super::agent_events::child_summaries(live, &exchange.id)?.len(), 1);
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

    fn captured_checkpoint(live: &Session, exchange: &Exchange) -> FinalCheckpointResult {
        let checkpoint = crate::session::checkpoints::CheckpointRecord {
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
        FinalCheckpointResult {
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
        }
    }
}
