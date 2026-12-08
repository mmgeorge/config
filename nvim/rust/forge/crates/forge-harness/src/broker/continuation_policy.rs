//! Derive host continuation authority from canonical original parent/child history.
use super::HarnessBroker;
use crate::agent::{AgentSource, AgentTask};
use crate::exchange::{Exchange, ExchangeState};
use crate::provider::ScopeOwner;
use crate::storage::SqliteStore;
use crate::turn::{TurnOutcome, TurnState};
use anyhow::Result;
use std::collections::HashSet;
use std::sync::Arc;

struct ContinuationHistory<'a> {
    session_id: &'a str,
    store: &'a SqliteStore,
}

impl HarnessBroker {
    /// Offer the original parked exchange its ready child reports after owner recovery.
    pub(crate) fn pending_child_result_input(
        &self,
        exchange_id: &str,
    ) -> Result<Option<crate::input::InputMessage>> {
        use crate::input::{InputDraft, InputIntent, InputMessage, InputPurpose};
        let reports = self.deliverable_child_results(exchange_id, false)?;
        let Some(first) = reports.first() else {
            return Ok(None);
        };
        let Some(exchange) = self.store.load_exchange(exchange_id)? else {
            return Ok(None);
        };
        if exchange.session_id != self.session.id
            || !exchange.is_parked()
            || exchange.awaiting_input()
            || exchange.cancellation_requested
            || exchange.collection.is_some()
            || self.requires_explicit_continuation(&exchange)?
        {
            return Ok(None);
        }
        let results = reports
            .iter()
            .map(|report| self.agent_result(report))
            .collect::<Result<Vec<_>>>()?;
        let turn = forge_provider_api::forge::TurnInput::child_continuation(results)
            .ok_or_else(|| anyhow::anyhow!("the recipient inbox selected no child report"))?;
        Ok(Some(
            InputMessage::queued(InputDraft {
                id: format!("child-continuation:{exchange_id}:{}", first.id),
                text: turn.label(),
                purpose: InputPurpose::ChildResults {
                    exchange_id: exchange_id.to_owned(),
                },
                attachments: Vec::new(),
                config: None,
                intent: InputIntent::Auto,
            })
            .with_turn(turn),
        ))
    }

    /// Acknowledge only stopped reports actually included in a durably accepted original user input.
    pub(super) fn acknowledge_user_child_reports(
        &mut self,
        scope: &crate::provider::InvocationScope,
    ) -> Result<()> {
        let ids = self.store.accepted_child_authorizations(scope)?;
        if ids.is_empty() {
            return Ok(());
        }
        anyhow::ensure!(
            scope.owner().is_root() && scope.owner().session_id().as_str() == self.session.id,
            "user child report acceptance crosses original owner"
        );
        let tasks = self.store.list_agent_task(&self.session.id)?;
        let captured = ids
            .iter()
            .map(|id| {
                tasks
                    .iter()
                    .find(|task| task.id == id.as_str())
                    .cloned()
                    .ok_or_else(|| anyhow::anyhow!("accepted child report has no retained task"))
            })
            .collect::<Result<Vec<_>>>()?;
        let acknowledged = self.store.acknowledge_child_reports(scope, &captured)?;
        for (agent, task) in acknowledged {
            self.agent_registry.insert(agent.clone());
            self.agent_coordinator.retain(agent, task)?;
        }
        Ok(())
    }

    /// Capture unreported task revisions the root may still receive while running `exchange_id`.
    pub(super) fn deliverable_child_results(
        &self,
        exchange_id: &str,
        has_user_input: bool,
    ) -> Result<Vec<Arc<AgentTask>>> {
        let mut deliverable = self
            .store
            .ready_child_reports(&self.session.id, exchange_id)?
            .into_iter()
            .map(|(child_exchange_id, _)| {
                self.agent_coordinator
                    .task_handle(child_exchange_id.as_str())
                    .ok_or_else(|| anyhow::anyhow!("ready child report has no restored assignment"))
            })
            .collect::<Result<Vec<_>>>()?;
        if !has_user_input {
            return Ok(deliverable);
        }
        for task in self.agent_coordinator.unreported_results(|_| true) {
            if !deliverable.iter().any(|selected| selected.id == task.id)
                && self.child_result_is_deliverable(exchange_id, &task)?
            {
                deliverable.push(task);
            }
        }
        Ok(deliverable)
    }

    /// Check whether a report still belongs to work the root may receive.
    ///
    /// A model-delegated child reports to the turn that delegated it. When that turn was
    /// cancelled, failed, or interrupted, it never resumes, so a later exchange never receives
    /// the result: such a result once reached the next prompt's turn, whose model then reported on
    /// the earlier turn's children instead of its own. A child cancelled with that turn is still
    /// listed, once, so the model learns that it will not report; `agent_result` sends it as a
    /// cancellation with no result text.
    pub(super) fn child_result_is_deliverable(
        &self,
        exchange_id: &str,
        task: &AgentTask,
    ) -> Result<bool> {
        if task.source == AgentSource::Model && task.parent_exchange_id != exchange_id {
            return self
                .store
                .carried_child_report_is_pending(&self.session.id, &task.id);
        }
        self.store
            .child_report_is_pending(&self.session.id, &task.id)
    }

    /// Read the original parent's terminal state without hydrating its exchange.
    pub(super) fn child_result_parent_stopped(&self, task: &AgentTask) -> Result<bool> {
        let state = self
            .store
            .continuation_parent_state(&self.session.id, &task.parent_exchange_id)?;
        Ok(matches!(
            state,
            Some(ExchangeState::Cancelled | ExchangeState::Failed | ExchangeState::Interrupted)
        ))
    }

    /// Require new user authorization after a stopped own cycle or unresolved stopped descendant.
    ///
    /// A child cancelled through Harness is not such a stop: the cancel was its requester's
    /// decision about that child alone, so its siblings' results still continue the parent.
    pub(super) fn requires_explicit_continuation(&self, exchange: &Exchange) -> Result<bool> {
        if exchange
            .turn
            .last()
            .is_some_and(|turn| turn.requires_explicit_continuation())
        {
            return Ok(true);
        }
        self.store.read_snapshot(|| {
            let history = ContinuationHistory {
                session_id: &self.session.id,
                store: &self.store,
            };
            history.blocked(
                &exchange.id,
                exchange.turn.last().map(|turn| turn.state()),
                &mut HashSet::new(),
            )
        })
    }
}

impl ContinuationHistory<'_> {
    /// Follow retained model delegates.
    fn blocked(
        &self,
        exchange_id: &str,
        last_turn: Option<TurnState>,
        ancestors: &mut HashSet<String>,
    ) -> Result<bool> {
        anyhow::ensure!(
            ancestors.insert(exchange_id.to_owned()),
            "child continuation history contains a cycle"
        );
        let result = (|| {
            if matches!(
                last_turn,
                Some(TurnState::Finished { outcome: outcome @ TurnOutcome::Completed { .. } })
                    if !outcome.permits_automatic_continuation()
            ) {
                return Ok(true);
            }
            for task in self
                .store
                .continuation_tasks(self.session_id, exchange_id)?
            {
                if task.state == ExchangeState::Failed
                    || task.state == ExchangeState::Interrupted && task.requires_authorization
                {
                    return Ok(true);
                }
                if let Some(child) = self
                    .store
                    .managed_continuation_exchange(self.session_id, &task)?
                    && self.blocked(&child.id, child.last_turn, ancestors)?
                {
                    return Ok(true);
                }
            }
            Ok(false)
        })();
        ancestors.remove(exchange_id);
        result
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::broker::test::{completed_interaction, planning_question_broker, repository};

    #[test]
    fn continuation_follows_unreported_managed_turns_without_loading_source_history() -> Result<()>
    {
        let workspace = repository();
        let data = tempfile::tempdir()?;
        let mut broker = planning_question_broker(workspace.path(), data.path(), false);
        {
            return indexed_managed_continuation(&mut broker, data.path());
        }
    }

    fn indexed_managed_continuation(
        broker: &mut HarnessBroker,
        data: &std::path::Path,
    ) -> Result<()> {
        use crate::{agent::Agent, exchange::ExchangeOutcome, storage::test};
        use anyhow::Context;
        use forge_provider_api::turn::{TurnCompletionReason, TurnStarted};
        use forge_provider_api::{ProviderEvent, TurnEvent, TurnResult};
        use rusqlite::params;

        let mut parent = Exchange::agent_admission(&broker.session.id, 1, "Inspect".into(), 1);
        let mut sibling = Exchange::agent_admission(&broker.session.id, 2, "Other work".into(), 2);
        broker
            .store
            .save_allocated_exchange_opening(&mut parent, None, None)?;
        broker
            .store
            .save_allocated_exchange_opening(&mut sibling, None, None)?;
        let mut agent = Agent::pending(&broker.session.id, "review", "Inspect", 3);
        agent.selection = Some(test::managed_child_selection(
            &broker.session,
            &agent.definition,
        )?);
        let task = AgentTask {
            id: "managed-child-exchange".into(),
            session_id: broker.session.id.clone(),
            agent_id: agent.id.clone(),
            operation_id: "inspect-operation".into(),
            ordinal: 1,
            source: AgentSource::Model,
            parent_exchange_id: parent.id.clone(),
            message: "Inspect".into(),
            state: ExchangeState::Queued,
            final_response: None,
            error: None,
            parent_reported: false,
            cancelled_by: None,
            created_at_ms: 3,
            last_activity_at_ms: None,
            completed_at_ms: None,
        };
        let mut task = broker
            .store
            .admit_agent_task(&agent, &task, &parent, None)?;
        parent.append_agent_task(&task)?;
        broker.store.start_agent_inbox_task(&agent, &task.id, &[])?;
        let mut child = broker
            .store
            .load_exchange(&task.id)?
            .context("missing indexed assignment")?;
        let address = test::allocate_fixture_turn(&broker.store, &child, 4)?;
        let start = child
            .observe_provider_evidence(
                &address.scope.clone().into(),
                &ProviderEvent::Turn {
                    thread_id: address.thread_id.clone(),
                    turn_id: address.turn_id.clone(),
                    event: TurnEvent::Started(TurnStarted::new(5)),
                },
                5,
                Vec::new(),
            )?
            .turn_start
            .context("missing indexed native start")?;
        assert!(broker.store.save_native_turn_start(&child, &start)?);
        let completed = crate::provider::test_support::completed_turn(
            address.scope.clone(),
            TurnResult::new(
                TurnOutcome::Completed {
                    stop_reason: TurnCompletionReason::TokenLimit,
                },
                6,
                None,
                Vec::new(),
                Vec::new(),
                None,
            )?,
        )?;
        let terminal = child
            .prepare_terminal_turn(&address, &completed, 6)?
            .context("missing indexed native terminal evidence")?;
        broker.store.save_terminal_turn(&child, &terminal)?;
        child.apply_terminal_turn(&terminal);
        child.finish(ExchangeOutcome::Complete, 7)?;
        task.state = ExchangeState::Complete;
        task.completed_at_ms = Some(7);
        broker.store.complete_agent_task(&agent, &task, &child)?;

        assert!(broker.store.load_exchange(&task.id)?.is_some());
        let database = test::raw_connection(data)?;
        let changed = database.execute(
            "UPDATE session_event SET details = json_remove(details, '$.ordinal')
             WHERE session_id = ?1 AND exchange_id = ?2 AND kind = 'exchange_opened'",
            params![agent.id, task.id],
        )?;
        assert_eq!(changed, 1);
        assert!(broker.store.load_exchange(&task.id).is_err());
        assert!(broker.requires_explicit_continuation(&parent)?);
        assert!(!broker.requires_explicit_continuation(&sibling)?);

        task.parent_reported = true;
        broker.store.save_agent_task(&task)?;
        assert!(!broker.requires_explicit_continuation(&parent)?);
        Ok(())
    }
}
