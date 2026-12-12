use anyhow::{Context, Result, ensure};
use rusqlite::params;

use super::{SqliteStore, event_store::admission::read_id};
use crate::exchange::{CommittedBackgroundTool, Exchange, ToolEdit};

const MANAGED_SESSION_TREE: &str = "
    WITH RECURSIVE member(id) AS (
        SELECT id FROM session WHERE id = ?1
        UNION
        SELECT child.id FROM session AS child JOIN member ON child.parent_id = member.id
        WHERE child.session_type = 4
    )";

const INDEXED_DELEGATED_EXCHANGES: &str = "
    FROM member JOIN session AS child ON child.id = member.id
    JOIN subagent ON subagent.session_id = child.id
    JOIN exchange AS work ON work.session_id = child.id
    JOIN exchange AS parent ON parent.id = work.assigning_exchange_id
    JOIN member AS owner ON owner.id = parent.session_id
    WHERE work.retracted_at_ms IS NULL";

pub(crate) enum SettledToolUpdate {
    Unresolved,
    Ignored,
    Updated {
        exchange_id: String,
        record: Box<CommittedBackgroundTool>,
    },
}

impl SqliteStore {
    /// Retain a timeout notice when an approval observation ends its resident wait.
    pub(crate) fn save_approval_observation(
        &mut self,
        exchange: &Exchange,
        event: &crate::provider::PermissionApprovalEvent,
        _previous: &crate::exchange::ApprovalObservationEdit,
    ) -> Result<()> {
        self.save_event_approval_wait(exchange, event)
    }

    /// Write one tool lifecycle boundary and retain intermediate metadata and output in memory.
    pub(crate) fn save_tool(&mut self, source: &Exchange, edit: &ToolEdit) -> Result<()> {
        match edit {
            ToolEdit::Lifecycle(update) if update.updates_existing_tool() => {
                self.save_tool_lifecycle(source, update)
            }
            ToolEdit::Lifecycle(update) => {
                ensure!(
                    self.save_addressed_item_admission(source, None, Some(update))?,
                    "tool admission lost its original owner"
                );
                Ok(())
            }
            ToolEdit::Metadata(_) | ToolEdit::Append(_) | ToolEdit::Replace(_) => Ok(()),
        }
    }

    /// Commit one existing tool and its occupancy without rewriting the exchange header.
    pub(crate) fn save_tool_lifecycle(
        &mut self,
        exchange: &Exchange,
        update: &crate::exchange::ToolLifecycleUpdate,
    ) -> Result<()> {
        ensure!(
            update.updates_existing_tool(),
            "tool lifecycle requires an existing tool owner"
        );
        if let Some(failure) = self.history_write_failure(&exchange.session_id) {
            return Err(failure.into());
        }
        self.event_save_existing_tool(exchange, update)
    }

    /// Commit one historical tool's metadata or completion through its original owner.
    pub(crate) fn update_settled_tool(
        &mut self,
        session_id: &str,
        call: crate::turn::ToolAddress,
        event: &forge_provider_api::ItemEvent,
        now_ms: i64,
    ) -> Result<SettledToolUpdate> {
        if let Some(failure) = self.history_write_failure(session_id) {
            return Err(failure.into());
        }
        self.event_update_settled_tool(session_id, call, event, now_ms)
    }

    pub(crate) fn list_session_agent_exchange_metadata(
        &self,
        session: &str,
        agents: &[crate::agent::Agent],
    ) -> Result<Vec<Exchange>> {
        if agents.is_empty() {
            return Ok(Vec::new());
        }
        {
            self.read_snapshot(|| {
                let requested = agents
                    .iter()
                    .filter(|agent| agent.session_id == session && !agent.is_primary())
                    .map(|agent| agent.id.as_str())
                    .collect::<Vec<_>>();
                let mut statement = self.connection.prepare_cached(&format!(
                    "{MANAGED_SESSION_TREE} SELECT work.id {INDEXED_DELEGATED_EXCHANGES}
                     AND child.deleted = 0 AND child.id IN (SELECT value FROM json_each(?2))
                     ORDER BY child.id, work.opened_at_ms, work.id",
                ))?;
                let ids = statement
                    .query_map(
                        params![session, serde_json::to_string(&requested)?],
                        |row| read_id(row, 0),
                    )?
                    .collect::<rusqlite::Result<Vec<_>>>()?;
                ids.into_iter()
                    .map(|id| {
                        self.load_event_exchange_metadata(&id)?
                            .context("managed assignment lost its exchange metadata")
                    })
                    .collect()
            })
        }
    }
    /// Load saved display metadata.
    pub(crate) fn list_exchange_metadata(&self, session: &str) -> Result<Vec<Exchange>> {
        self.list_event_exchanges(session)
    }

    /// Read saved timeline metadata.
    pub(crate) fn load_exchange_metadata(&self, id: &str) -> Result<Option<Exchange>> {
        self.load_event_exchange_metadata(id)
    }

    /// Find a root exchange by its opening input without loading tool output or unrelated exchanges.
    pub(crate) fn load_input_exchange(
        &self,
        session: &str,
        input: &str,
    ) -> Result<Option<Exchange>> {
        self.load_event_input_exchange(session, input)
    }
}

#[cfg(test)]
mod tests {
    use std::collections::BTreeSet;

    use super::*;
    use crate::session::SessionStore;
    use forge_provider_api::{
        AgentMessageStart, InspectableArguments, ItemCompletion, ItemEvent, ItemId, ItemStart,
        MessageClassification, MessageItemEvent, ProviderEvent, TextUpdate, ToolCompletion,
        ToolDescriptor, ToolItemEvent, ToolOutcome, TurnEvent, turn::TurnStarted,
    };
    use serde_json::Value;

    /// Give each fixture a real owned turn before the operation under test.
    fn open_fixture_turn(
        store: &mut SqliteStore,
        exchange: &mut Exchange,
    ) -> Result<crate::provider::TurnAddress> {
        store.save_allocated_exchange_opening(exchange, None, None)?;
        let address = crate::storage::test::next_indexed_turn_address(store, exchange)?;
        {
            start_indexed_fixture_turn(store, exchange, &address)?;
        }
        Ok(address)
    }

    fn start_indexed_fixture_turn(
        store: &mut SqliteStore,
        exchange: &mut Exchange,
        address: &crate::provider::TurnAddress,
    ) -> Result<()> {
        super::super::test::seed_event_turn_request(store, &address.scope, 20)?;
        let event = ProviderEvent::Turn {
            thread_id: address.thread_id.clone(),
            turn_id: address.turn_id.clone(),
            event: TurnEvent::Started(TurnStarted::new(30)),
        };
        let start = crate::exchange::fixture::start(exchange, &address.scope.clone().into(), &event)?
            .context("fixture native turn start")?;
        assert!(store.save_native_turn_start(exchange, &start, &[])?);
        Ok(())
    }

    fn open_indexed_managed_fixture_exchange(
        store: &mut SqliteStore,
        id: &str,
    ) -> Result<Exchange> {
        use crate::agent::{Agent, AgentSelection, AgentTask};
        use crate::exchange::ExchangeState;

        let root = store
            .load_session("session")?
            .context("managed fixture parent")?;
        let mut agent = Agent::pending(&root.id, "worker", "Produce output", 1);
        agent.selection = Some(AgentSelection {
            builtin: None,
            forked: false,
            profile: "worker".into(),
            instructions: "Produce output".into(),
            provider: forge_providers::registry::nonselectable_id().context("fixture provider")?,
            model: "mock".into(),
            reasoning_effort: "low".into(),
            context_window: None,
            service_tier: Default::default(),
            access: root.access,
            approval_mode: root.approval_mode,
        });
        let mut parent = Exchange::agent_admission(&root.id, 1, "Start worker".into(), 1);
        store.save_allocated_exchange_opening(&mut parent, None, None)?;
        let task = AgentTask {
            id: id.into(),
            session_id: root.id,
            agent_id: agent.id.clone(),
            operation_id: format!("assign-{id}"),
            ordinal: 1,
            source: agent.source,
            parent_exchange_id: parent.id.clone(),
            message: "Produce output".into(),
            state: ExchangeState::Queued,
            final_response: None,
            error: None,
            parent_reported: false,
            cancelled_by: None,
            created_at_ms: 1,
            last_activity_at_ms: None,
            completed_at_ms: None,
        };
        let task = store.admit_agent_task(&agent, &task, &parent)?;
        store.start_managed_task(&agent, &task.id)?;
        store
            .load_exchange(&task.id)?
            .context("indexed managed fixture exchange")
    }

    /// Commit the same native tool admission and activity observations as the foreground.
    fn open_indexed_fixture_tool(
        store: &mut SqliteStore,
        exchange: &mut Exchange,
        address: &crate::provider::TurnAddress,
        item: &ItemId,
        title: &str,
        at: i64,
    ) -> Result<()> {
        let event = |event| ProviderEvent::Item {
            thread_id: address.thread_id.clone(),
            turn_id: address.turn_id.clone(),
            item_id: item.clone(),
            event,
        };
        let scope = address.scope.clone().into();
        let opened = crate::exchange::fixture::lifecycle(exchange
            .observe_provider_evidence(
                &scope,
                &event(ItemEvent::Started(ItemStart::CommandExecution(
                    ToolDescriptor {
                        name: "exec".into(),
                        title: title.into(),
                        semantics: Default::default(),
                        arguments: InspectableArguments::new(Value::Null),
                    },
                ))),
                at,
                Vec::new(),
            )?).context("fixture tool opening")?;
        assert!(store.save_addressed_item_admission(exchange, None, Some(&opened))?);
        let started = crate::exchange::fixture::lifecycle(exchange
            .observe_provider_evidence(
                &scope,
                &event(ItemEvent::Tool {
                    event: ToolItemEvent::ExecutionStarted,
                }),
                at,
                Vec::new(),
            )?).context("fixture tool activity")?;
        store.save_tool_lifecycle(exchange, &started)
    }

    #[test]
    fn approval_wait_keeps_overlapping_resident_questions_without_reloading_state() -> Result<()> {
        use crate::provider::{
            ApprovalRequestId, ApprovalScope, PermissionApprovalEvent, PermissionApprovalRequest,
            PermissionApprovalResolution,
        };

        let root = tempfile::tempdir()?;
        let mut store = SqliteStore::open(root.path())?;
        store.save_session(&super::super::test::session("session", "D:/work"))?;
        store.save_agent_run(&crate::agent::Agent::primary("session", 0))?;
        let mut exchange = super::super::test::running_exchange("approval-wait");
        let address = open_fixture_turn(&mut store, &mut exchange)?;
        let owner = crate::provider::EventScope::from(address.scope.clone());
        let scope = ApprovalScope::Turn {
            thread_id: address.thread_id.clone(),
            turn_id: address.turn_id.clone(),
        };

        use rusqlite::hooks::{AuthAction, AuthContext, Authorization};
        store
            .connection()
            .authorizer(Some(|request: AuthContext<'_>| match request.action {
                AuthAction::Select | AuthAction::Insert { .. } | AuthAction::Update { .. } => {
                    Authorization::Deny
                }
                _ => Authorization::Allow,
            }))?;
        {
            let writer = store.connection.writer(&store.data_root)?.connection()?;
            writer.flush_prepared_statement_cache();
            writer.authorizer(Some(|request: AuthContext<'_>| match request.action {
                AuthAction::Select => Authorization::Deny,
                _ => Authorization::Allow,
            }))?;
        }
        let requested = |id: &str| -> Result<_> {
            Ok(PermissionApprovalEvent::Requested(
                PermissionApprovalRequest {
                    request_id: ApprovalRequestId::new(id)?,
                    scope: scope.clone(),
                    reason: None,
                    targets: Vec::new(),
                    deadline: None,
                },
            ))
        };
        let resolved = |id: &str, resolved_at_ms| -> Result<_> {
            Ok(PermissionApprovalEvent::Resolved(
                PermissionApprovalResolution {
                    request_id: ApprovalRequestId::new(id)?,
                    scope: scope.clone(),
                    targets: Vec::new(),
                    resolved_at_ms,
                },
            ))
        };
        let apply = |exchange: &mut Exchange,
                     store: &mut SqliteStore,
                     event: &PermissionApprovalEvent,
                     now_ms| {
            exchange.commit_approval_observation(&owner, event, now_ms, |staged, previous| {
                store.save_approval_observation(staged, event, previous)
            })
        };
        assert!(apply(&mut exchange, &mut store, &requested("first")?, 40)?.is_some());
        assert!(exchange.execution_started_at_ms().is_none());
        let question = BTreeSet::from(["question".to_owned()]);
        assert!(exchange.commit_question_waits(&question, 41, |_, _, _, _| Ok(()))?);
        assert!(apply(&mut exchange, &mut store, &requested("second")?, 42)?.is_some());
        assert!(apply(&mut exchange, &mut store, &resolved("first", 43)?, 43)?.is_some());
        assert!(exchange.metrics.awaiting_approval());
        assert!(exchange.metrics.awaiting_answer());
        assert!(exchange.execution_started_at_ms().is_none());

        let resolution = resolved("second", 44)?;
        assert!(apply(&mut exchange, &mut store, &resolution, 44)?.is_some());
        assert!(!exchange.metrics.awaiting_approval());
        assert!(exchange.metrics.awaiting_answer());
        assert!(exchange.execution_started_at_ms().is_none());
        assert!(apply(&mut exchange, &mut store, &resolution, 45)?.is_none());
        assert!(exchange.commit_question_waits(&BTreeSet::new(), 50, |_, _, _, _| Ok(()),)?);
        assert_eq!(exchange.execution_started_at_ms(), Some(50));
        assert!(!exchange.metrics.awaiting_user());
        assert_eq!(
            exchange.approval_resolution[0].request_id().as_str(),
            "first"
        );
        assert_eq!(
            exchange.approval_resolution[1].request_id().as_str(),
            "second"
        );
        store
            .connection()
            .authorizer(None::<fn(AuthContext<'_>) -> Authorization>)?;
        store
            .connection
            .writer(&store.data_root)?
            .connection()?
            .authorizer(None::<fn(AuthContext<'_>) -> Authorization>)?;
        let saved = store
            .load_exchange(&exchange.id)?
            .context("saved approval owner")?;
        assert_eq!(
            serde_json::to_value(&saved.approval_resolution)?,
            serde_json::to_value(&exchange.approval_resolution)?
        );
        Ok(())
    }

    #[test]
    fn saved_delegated_exchange_read_leaves_sibling_content_unopened() -> Result<()> {
        let root = tempfile::tempdir()?;
        let mut store = SqliteStore::open(root.path())?;
        store.save_session(&super::super::test::session("session", "D:/work"))?;
        store.save_agent_run(&crate::agent::Agent::primary("session", 0))?;

        let target = { open_indexed_managed_fixture_exchange(&mut store, "target")? };
        let mut sibling = super::super::test::running_exchange("sibling");
        sibling.ordinal = target.ordinal + 1;
        let sibling_turn = {
            sibling.session_id.clone_from(&target.session_id);
            sibling.agent_id.clone_from(&target.agent_id);
            let turn = open_fixture_turn(&mut store, &mut sibling)?;
            assert!(
                store.connection().execute(
                    "UPDATE exchange SET opening_text = CAST(x'FF' AS TEXT) WHERE id = ?1",
                    [&sibling.id],
                )? > 0
            );
            assert!(store.list_exchange(&target.session_id).is_err());
            turn
        };
        let frontier = store
            .latest_exchange_frontier(&target.session_id)?
            .context("latest root exchange")?;
        assert_eq!(frontier.id, sibling.id);
        assert_eq!(frontier.turn_count, 1);
        assert_eq!(frontier.last_turn.as_ref(), Some(&sibling_turn));
        let retained = store
            .load_exchange_metadata(&target.id)?
            .context("original delegated exchange")?;
        assert_eq!(retained.id, target.id);
        assert_eq!(retained.session_id, target.session_id);
        Ok(())
    }

    #[test]
    fn tool_completion_retains_final_input_without_raw_output() -> Result<()> {
        use forge_provider_api::{ToolInputUpdate, ToolItemEvent};

        let root = tempfile::tempdir()?;
        let mut store = SqliteStore::open(root.path())?;
        store.save_session(&super::super::test::session("session", "."))?;
        store.save_agent_run(&crate::agent::Agent::primary("session", 0))?;
        let mut exchange = super::super::test::running_exchange("tool-metadata");
        let address = open_fixture_turn(&mut store, &mut exchange)?;
        let item = ItemId::new("active")?;
        open_indexed_fixture_tool(&mut store, &mut exchange, &address, &item, "before", 40)?;
        let call = crate::turn::ToolAddress {
            turn: address.clone(),
            item_id: item.clone(),
        };
        for event in [
            ToolItemEvent::TitleChanged("after".into()),
            ToolItemEvent::Input(ToolInputUpdate::Text(TextUpdate::Append("λ".into()))),
            ToolItemEvent::Input(ToolInputUpdate::Text(TextUpdate::Append(
                " trailing".into(),
            ))),
            ToolItemEvent::Output(TextUpdate::Append("raw-tool-prefix".into())),
        ] {
            exchange.edit(&address.scope)?.apply_tool(
                &call, &ItemEvent::Tool { event }, 50, |source, edit| store.save_tool(source, edit),
            )?;
        }
        let saved = store
            .load_exchange(&exchange.id)?
            .context("tool admission")?;
        let (_, tool, execution) = saved.tool_history_record(&call).context("saved opening")?;
        assert_eq!(tool.title, "before");
        assert!(execution.input.is_empty());
        assert!(tool.output.is_empty());

        let completion = exchange.edit(&address.scope)?.apply_tool(
            &call,
            &ItemEvent::Completed(ItemCompletion::CommandExecution(ToolCompletion {
                outcome: ToolOutcome::Succeeded,
                descriptor: None,
                output: Some("raw-tool-final".into()),
                changes: Default::default(),
            })),
            60,
            |source, edit| store.save_tool(source, edit),
        )?;
        assert!(matches!(completion, crate::exchange::ExchangeChange::Tool(ToolEdit::Lifecycle(_))));
        let saved = store
            .load_exchange(&exchange.id)?
            .context("completed exchange")?;
        let (_, tool, execution) = saved.tool_history_record(&call).context("completed tool")?;
        assert_eq!(tool.title, "after");
        assert_eq!(execution.input, "λ trailing");
        assert!(tool.output.is_empty());
        let json: String = store.connection().query_row(
            "SELECT execution_json FROM tool_call WHERE item_id = 'active'",
            [],
            |row| row.get(0),
        )?;
        assert!(!json.contains("raw-tool-"));
        Ok(())
    }

    #[test]
    fn tool_lifecycle_preserves_owned_timing_without_writing_the_exchange_clock() -> Result<()> {
        let root = tempfile::tempdir()?;
        let mut store = SqliteStore::open(root.path())?;
        store.save_session(&super::super::test::session("session", "D:/work"))?;
        store.save_agent_run(&crate::agent::Agent::primary("session", 0))?;
        let mut exchange = super::super::test::running_exchange("active");
        let address = open_fixture_turn(&mut store, &mut exchange)?;

        let scope = address.scope.clone().into();
        let first = ItemId::new("first")?;
        let second = ItemId::new("second")?;
        let message = ItemId::new("message")?;
        let apply = |exchange: &mut Exchange, item: &ItemId, event, now| {
            exchange.observe_provider_evidence(
                &scope,
                &ProviderEvent::Item {
                    thread_id: address.thread_id.clone(),
                    turn_id: address.turn_id.clone(),
                    item_id: item.clone(),
                    event,
                },
                now,
                Vec::new(),
            )
        };
        for item in [&first, &second] {
            let opened = apply(
                &mut exchange,
                item,
                ItemEvent::Started(ItemStart::CommandExecution(ToolDescriptor {
                    name: "exec".into(),
                    title: item.to_string(),
                    semantics: Default::default(),
                    arguments: InspectableArguments::new(Value::Null),
                })),
                31,
            )?;
            {
                assert!(store.save_addressed_item_admission(
                    &exchange,
                    None,
                    crate::exchange::fixture::lifecycle(opened).as_ref()
                )?);
            }
        }
        let opened = apply(
            &mut exchange,
            &message,
            ItemEvent::Started(ItemStart::AgentMessage(AgentMessageStart {
                text: "initial".to_owned().into(),
                classification: MessageClassification::Unclassified,
            })),
            32,
        )?;
        {
            use crate::provider::{
                ApprovalRequestId, ApprovalScope, PermissionApprovalEvent,
                PermissionApprovalRequest,
            };

            assert!(store.save_addressed_item_admission(
                &exchange,
                crate::exchange::fixture::message(opened).as_ref(),
                None
            )?);
            let approval = PermissionApprovalEvent::Requested(PermissionApprovalRequest {
                request_id: ApprovalRequestId::new("pending")?,
                scope: ApprovalScope::Turn {
                    thread_id: address.thread_id.clone(),
                    turn_id: address.turn_id.clone(),
                },
                reason: None,
                targets: Vec::new(),
                deadline: None,
            });
            exchange.commit_approval_observation(&scope, &approval, 33, |staged, previous| {
                store.save_approval_observation(staged, &approval, previous)
            })?;
        }
        let exchange_id = exchange.id.clone();
        let saved_header = |store: &SqliteStore| -> Result<(i64, i64, u64)> {
            Ok(store.connection().query_row(
                "SELECT state, opened_at_ms, observed_elapsed_ms FROM exchange WHERE id = ?1",
                [exchange_id.as_str()],
                |row| Ok((row.get(0)?, row.get(1)?, row.get(2)?)),
            )?)
        };
        let header = saved_header(&store)?;
        for (item, time) in [(&first, 40), (&second, 50)] {
            let update = apply(
                &mut exchange,
                item,
                ItemEvent::Tool {
                    event: ToolItemEvent::ExecutionStarted,
                },
                time,
            )?;
            store.save_tool_lifecycle(&exchange, &crate::exchange::fixture::lifecycle(update).context("tool start")?)?;
        }
        apply(
            &mut exchange,
            &first,
            ItemEvent::Tool {
                event: ToolItemEvent::Output(TextUpdate::Append("prefix".into())),
            },
            51,
        )?;
        let background = apply(
            &mut exchange,
            &first,
            ItemEvent::Tool {
                event: ToolItemEvent::Backgrounded,
            },
            52,
        )?;
        let background = crate::exchange::fixture::lifecycle(background).context("background")?;
        store.save_tool_lifecycle(&exchange, &background)?;
        let loaded = store
            .load_exchange_metadata(&exchange.id)?
            .context("owner")?;
        let (_, tool, execution) = loaded
            .tool_history_record(&background.call)
            .context("first tool")?;
        assert!(execution.is_running_background(tool));
        assert!(tool.output.is_empty());
        assert_eq!(saved_header(&store)?, header);

        let completed = apply(
            &mut exchange,
            &first,
            ItemEvent::Completed(ItemCompletion::CommandExecution(ToolCompletion {
                outcome: ToolOutcome::Succeeded,
                descriptor: None,
                output: Some("final".into()),
                changes: Default::default(),
            })),
            65,
        )?;
        store.save_tool_lifecycle(&exchange, &crate::exchange::fixture::lifecycle(completed).context("completion")?)?;
        let message = apply(
            &mut exchange,
            &message,
            ItemEvent::Message {
                event: MessageItemEvent::Delta(" prose".into()),
            },
            70,
        )?;
        let Some(crate::exchange::MessageUpdate::Appended(append)) = crate::exchange::fixture::message(message) else {
            anyhow::bail!("expected an accepted message append");
        };
        assert!(!append.text.is_empty());
        assert_eq!(saved_header(&store)?, header);

        let reader = SqliteStore::read_only(root.path())?;
        let loaded = reader
            .load_exchange_metadata(&exchange.id)?
            .context("owner")?;
        let turn = loaded.turn[0].id();
        assert!(
            loaded
                .tool(turn, &first)
                .context("first tool")?
                .output
                .is_empty()
        );
        assert_eq!(
            loaded.tool(turn, &first).context("first tool")?.state(),
            crate::turn::ToolState::Completed
        );
        assert_eq!(
            loaded.tool(turn, &second).context("second tool")?.state(),
            crate::turn::ToolState::Running
        );

        let remaining: i64 = reader.connection().query_row(
            "SELECT count(*) FROM exchange WHERE id=1",
            [],
            |row| row.get(0),
        )?;
        assert_eq!(remaining, 1);
        Ok(())
    }
}
