//! Derive host continuation authority from canonical original parent/child history.
use super::HarnessBroker;
use crate::agent::{
    AgentSource, AgentTask, ObservedAgentAvailability, ObservedAgentHead, ObservedAgentState,
};
use crate::exchange::{Exchange, ExchangeState};
use crate::provider::{InvocationScope, ScopeOwner};
use crate::storage::SqliteStore;
use crate::turn::{TurnOutcome, TurnState};
use anyhow::Result;
use forge_provider_api::BindingId;
use std::collections::{HashMap, HashSet};
use std::sync::Arc;

struct ContinuationHistory<'a> {
    session_id: &'a str,
    store: &'a SqliteStore,
    observed: HashMap<&'a InvocationScope, Vec<&'a ObservedAgentHead>>,
}

impl HarnessBroker {
    /// Acknowledge only stopped reports actually included in a durably accepted original user input.
    pub(super) fn acknowledge_user_child_reports(
        &mut self,
        scope: &crate::provider::InvocationScope,
        receipt: &std::sync::Arc<crate::provider::submission::Submission>,
    ) -> Result<()> {
        let record = receipt.record()?;
        if !record.is_user_input()
            || !matches!(
                record.delivery,
                crate::provider::submission::SubmissionState::Accepted { .. }
            )
            || record.request.acknowledged_child_reports.is_empty()
        {
            return Ok(());
        }
        anyhow::ensure!(
            record.request.owner()? == scope.owner() && scope.owner().is_root(),
            "user child report receipt crosses original owner"
        );
        let tasks = self.store.list_agent_task(&self.session.id)?;
        let captured = record
            .request
            .acknowledged_child_reports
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
    ) -> Result<Vec<Arc<AgentTask>>> {
        let mut deliverable = Vec::new();
        for task in self.agent_coordinator.unreported_results(|_| true) {
            if self.child_result_is_deliverable(exchange_id, &task)? {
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
        if task.source != AgentSource::Model
            || task.parent_exchange_id == exchange_id
            || task.state == ExchangeState::Cancelled
        {
            return Ok(true);
        }
        Ok(!self.child_result_parent_stopped(task)?)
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
            let heads = self.store.list_observed_agent_heads(&self.session.id)?;
            let mut history = ContinuationHistory {
                session_id: &self.session.id,
                store: &self.store,
                observed: HashMap::new(),
            };
            for child in &heads {
                history
                    .observed
                    .entry(child.parent_scope())
                    .or_default()
                    .push(child);
            }
            history.blocked(
                &exchange.id,
                exchange.turn.last().map(|turn| turn.state()),
                exchange.turn.iter().map(|turn| &turn.provider().scope),
                None,
                &mut HashSet::new(),
            )
        })
    }
}

impl ContinuationHistory<'_> {
    /// Follow retained model delegates and exact native parent invocations.
    fn blocked<'scope>(
        &self,
        exchange_id: &str,
        last_turn: Option<TurnState>,
        invocations: impl Iterator<Item = &'scope InvocationScope>,
        binding: Option<&BindingId>,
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
                if matches!(
                    task.state,
                    ExchangeState::Interrupted | ExchangeState::Failed
                ) {
                    return Ok(true);
                }
                if let Some(child) = self
                    .store
                    .managed_continuation_exchange(self.session_id, &task)?
                    && self.blocked(
                        &child.id,
                        child.last_turn,
                        child.invocations.iter(),
                        None,
                        ancestors,
                    )?
                {
                    return Ok(true);
                }
            }
            for invocation in invocations {
                for child in self.observed.get(invocation).into_iter().flatten() {
                    let child_binding = child.key().binding_id();
                    if binding.is_some_and(|binding| binding != child_binding) {
                        continue;
                    }
                    if matches!(
                        child.state(),
                        ObservedAgentState::Finished(
                            forge_provider_api::agent::AgentOutcome::Failed(_)
                                | forge_provider_api::agent::AgentOutcome::Interrupted
                        )
                    ) || child.availability() == ObservedAgentAvailability::Unavailable
                    {
                        return Ok(true);
                    }
                    for child_exchange in self.store.observed_continuation_exchanges(child)? {
                        if matches!(
                            child_exchange.last_turn,
                            Some(TurnState::Finished {
                                outcome: TurnOutcome::Failed { .. } | TurnOutcome::Interrupted,
                            })
                        ) || self.blocked(
                            &child_exchange.id,
                            child_exchange.last_turn,
                            child_exchange.invocations.iter(),
                            Some(child_binding),
                            ancestors,
                        )? {
                            return Ok(true);
                        }
                    }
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
        if broker.store.uses_event_history() {
            return indexed_managed_continuation(&mut broker, data.path());
        }
        let mut parent = completed_interaction("parent", &broker.session.id, Vec::new());
        parent.phase = crate::exchange::ExchangePhase::Running;
        broker.store.save_exchange(&parent)?;

        let save_child = |broker: &mut HarnessBroker, id: &str, parent: &str, stop_reason| {
            let agent = crate::agent::Agent::pending(&broker.session.id, id, "Inspect", 1);
            broker.store.save_agent_run(&agent)?;
            let mut exchange = completed_interaction(id, &broker.session.id, Vec::new());
            exchange.agent_id.clone_from(&agent.id);
            exchange.phase = crate::exchange::ExchangePhase::Running;
            let address = crate::turn::test_support::address(&exchange, id);
            exchange.start_turn(address.clone(), 1)?;
            exchange.observe_event(
                &crate::turn::test_support::completed_event(
                    &address,
                    TurnOutcome::Completed { stop_reason },
                    2,
                ),
                2,
            )?;
            exchange.finish(crate::exchange::ExchangeOutcome::Complete, 2)?;
            broker.store.save_exchange(&exchange)?;
            let task = AgentTask {
                id: exchange.id,
                session_id: broker.session.id.clone(),
                agent_id: agent.id,
                operation_id: id.to_owned(),
                ordinal: 1,
                source: AgentSource::Model,
                parent_exchange_id: parent.to_owned(),
                message: "Inspect".into(),
                state: ExchangeState::Complete,
                final_response: None,
                error: None,
                parent_reported: false,
                cancelled_by: None,
                created_at_ms: 1,
                last_activity_at_ms: Some(2),
                completed_at_ms: Some(2),
            };
            broker.store.save_agent_task(&task)?;
            Ok::<_, anyhow::Error>(task)
        };
        use forge_provider_api::turn::TurnCompletionReason;
        save_child(
            &mut broker,
            "middle",
            &parent.id,
            TurnCompletionReason::Normal,
        )?;
        let mut leaf = save_child(
            &mut broker,
            "leaf",
            "middle",
            TurnCompletionReason::TokenLimit,
        )?;
        let database = crate::storage::test::raw_connection(data.path())?;
        database.execute(
            "DELETE FROM exchange_source_order WHERE exchange_id IN ('middle','leaf')",
            [],
        )?;
        assert!(broker.store.load_exchange("middle").is_err());
        assert!(broker.requires_explicit_continuation(&parent)?);

        leaf.parent_reported = true;
        broker.store.save_agent_task(&leaf)?;
        assert!(!broker.requires_explicit_continuation(&parent)?);
        Ok(())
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
        let sibling = Exchange::agent_admission(&broker.session.id, 2, "Other work".into(), 2);
        broker.store.save_event_exchange_opening(&parent)?;
        broker.store.save_event_exchange_opening(&sibling)?;
        let mut agent = Agent::pending(&broker.session.id, "review", "Inspect", 3);
        agent.selection = Some(test::managed_child_selection(
            &broker.session,
            &agent.definition,
        )?);
        let mut task = AgentTask {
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
        parent.append_agent_task(&task)?;
        broker
            .store
            .admit_agent_task(&agent, &task, &parent, None)?;
        broker.store.start_agent_inbox_task(&agent, &task.id, &[])?;
        let mut child = broker
            .store
            .load_exchange(&task.id)?
            .context("missing indexed assignment")?;
        let address = crate::turn::test_support::address(&child, "token-limited-turn");
        test::seed_event_turn_request(&broker.store, &address.scope, 4)?;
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

    #[test]
    fn continuation_reads_only_observed_turns_of_the_exact_parent_invocation() -> Result<()> {
        use crate::provider::{EventScope, ThreadOwner, events::NativeEventSource};
        use forge_provider_api::agent::{AgentDelegation, AgentDescription, AgentId};
        use forge_provider_api::{
            AgentMessageStart, EventSequence, ItemEvent, ItemId, ItemStart, MessageClassification,
            ProviderEvent, TurnEvent, turn::TurnStarted,
        };

        let workspace = repository();
        let data = tempfile::tempdir()?;
        let mut broker = planning_question_broker(workspace.path(), data.path(), false);
        let root = |invocation: &InvocationScope| -> Result<Exchange> {
            let mut exchange = completed_interaction(
                invocation.exchange_id.as_str(),
                &broker.session.id,
                Vec::new(),
            );
            exchange.phase = crate::exchange::ExchangePhase::Running;
            exchange.start_turn(crate::provider::test_support::address(invocation), 1)?;
            Ok(exchange)
        };
        let owner = ThreadOwner::root(&broker.session.id);
        let parent = InvocationScope::new(owner.clone(), "root-continuation");
        let foreign_parent = InvocationScope::new(owner, parent.exchange_id.clone());
        let exchange = root(&parent)?;
        let foreign_exchange = root(&foreign_parent)?;
        if broker.store.uses_event_history() {
            // Indexed continuation has no provider-native observation authority.
            assert!(
                broker
                    .store
                    .list_observed_agent_heads(&broker.session.id)?
                    .is_empty()
            );
            assert!(!broker.requires_explicit_continuation(&exchange)?);
            assert!(!broker.requires_explicit_continuation(&foreign_exchange)?);
            return Ok(());
        }

        let child = AgentId::new("provider-child")?;
        let invocation = InvocationScope::new(
            ThreadOwner::new(broker.session.id.clone().into(), child.clone())?,
            parent.exchange_id.clone(),
        );
        let address = crate::provider::test_support::address(&invocation);
        let scope = EventScope::from(invocation);
        let admit =
            |store: &mut SqliteStore, binding: BindingId, parent: InvocationScope, stop: bool| {
                let description = AgentDescription {
                    parent_agent_id: Some(parent.owner().agent_id().clone()),
                    delegation: Some(AgentDelegation {
                        parent_thread_id: parent.owner().thread_id(),
                        parent_turn_id: parent.turn_id()?,
                        parent_item_id: None,
                    }),
                    thread_id: Some(address.thread_id.clone()),
                    definition: None,
                    nickname: None,
                    task: None,
                };
                let association = crate::provider::test_support::observed_agent_fixture(
                    binding.clone(),
                    parent,
                    vec![(child.clone(), description, Some(address.clone()))],
                    child.clone(),
                    Some(address.turn_id.clone()),
                )?;
                let mut apply = |sequence, event| {
                    store.observe_addressed_native_agent_event(
                        &association,
                        &NativeEventSource {
                            binding_id: binding.clone(),
                            sequence: EventSequence::new(sequence),
                        },
                        &scope,
                        &event,
                        i64::try_from(sequence)?,
                    )
                };
                apply(
                    1,
                    ProviderEvent::Turn {
                        thread_id: address.thread_id.clone(),
                        turn_id: address.turn_id.clone(),
                        event: TurnEvent::Started(TurnStarted::new(1)),
                    },
                )?;
                apply(
                    2,
                    ProviderEvent::Item {
                        thread_id: address.thread_id.clone(),
                        turn_id: address.turn_id.clone(),
                        item_id: ItemId::new("body")?,
                        event: ItemEvent::Started(ItemStart::AgentMessage(AgentMessageStart {
                            classification: MessageClassification::Unclassified,
                            text: "retained body".to_owned().into(),
                        })),
                    },
                )?;
                if stop {
                    let crate::provider::events::HarnessEvent::Native { event, .. } =
                        crate::turn::test_support::completed_event(
                            &address,
                            TurnOutcome::Interrupted,
                            3,
                        )
                    else {
                        anyhow::bail!("expected native completion");
                    };
                    apply(3, *event)?;
                }
                Ok::<_, anyhow::Error>(())
            };
        admit(
            &mut broker.store,
            BindingId::new("current-child")?,
            parent,
            false,
        )?;
        admit(
            &mut broker.store,
            BindingId::new("foreign-child")?,
            foreign_parent,
            true,
        )?;
        let database = crate::storage::test::raw_connection(data.path())?;
        let removed =
            database.execute("DELETE FROM observed_item_chunk WHERE item_id='body'", [])?;
        assert_eq!(removed, 2);
        assert!(
            broker
                .store
                .list_observed_agents(&broker.session.id)
                .is_err()
        );
        assert!(!broker.requires_explicit_continuation(&exchange)?);
        assert!(broker.requires_explicit_continuation(&foreign_exchange)?);
        Ok(())
    }
}
