use anyhow::{Context, Result, ensure};
use rusqlite::params;

use super::{SqliteStore, event_store::admission::read_id};
use crate::exchange::{CommittedBackgroundTool, Exchange};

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

/// Resolve a late append before falling through to exchange-level events.
pub(crate) enum SettledToolAppend {
    Unresolved,
    Ignored,
    Appended {
        exchange_id: String,
        output: Box<crate::exchange::ToolOutputAppend>,
    },
}

pub(crate) enum SettledToolUpdate {
    Unresolved,
    Ignored,
    Updated {
        exchange_id: String,
        record: Box<CommittedBackgroundTool>,
    },
}

/// Resolve an authoritative replacement against the original background stream.
pub(crate) enum SettledToolReplacement {
    Unresolved,
    Ignored,
    Replaced {
        exchange_id: String,
        output: crate::turn::ToolOutputText,
    },
}

/// Holds one character-bounded page from the currently recorded output.
pub(crate) struct ToolOutputPage {
    /// Recorded text, without ANSI conversion or repeated tool execution.
    pub(crate) output: String,
    /// Next character offset when more recorded text remains.
    pub(crate) next_offset: Option<usize>,
    /// Number of currently recorded Unicode scalar values.
    pub(crate) total_chars: usize,
}

impl SqliteStore {
    /// Commit authoritative output after its accepted prefix without rewriting other tools.
    pub(crate) fn save_tool_output_replacement(
        &mut self,
        exchange: &Exchange,
        replacement: &crate::exchange::ToolOutputReplacement,
    ) -> Result<()> {
        self.save_tool_replacement(exchange, replacement, None)
    }

    /// Commit authoritative tool output and its first checklist attribution together.
    pub(crate) fn save_checklist_tool_replacement(
        &mut self,
        exchange: &Exchange,
        replacement: &crate::exchange::ToolOutputReplacement,
        attribution: &crate::exchange::ChecklistAttribution,
    ) -> Result<()> {
        ensure!(
            replacement.call == attribution.call,
            "checklist attribution changed tool owner"
        );
        self.save_tool_replacement(exchange, replacement, Some(attribution))
    }

    fn save_tool_replacement(
        &mut self,
        exchange: &Exchange,
        replacement: &crate::exchange::ToolOutputReplacement,
        checklist: Option<&crate::exchange::ChecklistAttribution>,
    ) -> Result<()> {
        ensure!(
            exchange.output_store.is_none(),
            "tool output replacement requires canonical bytes"
        );
        {
            if let Some(failure) = self.history_write_failure(&exchange.session_id) {
                return Err(failure.into());
            }
            self.event_save_tool_replacement(exchange, replacement, checklist)
        }
    }

    /// Retain a timeout notice when an approval observation ends its resident wait.
    pub(crate) fn save_approval_observation(
        &mut self,
        exchange: &Exchange,
        event: &crate::provider::PermissionApprovalEvent,
        _previous: &crate::exchange::ApprovalObservationEdit,
    ) -> Result<()> {
        self.save_event_approval_wait(exchange, event)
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
        self.save_existing_tool(exchange, &update.call, None, None, Some(update))
    }

    /// Commit metadata for an existing tool and attach its first checklist attribution.
    pub(crate) fn save_checklist_tool_metadata(
        &mut self,
        exchange: &Exchange,
        attribution: &crate::exchange::ChecklistAttribution,
    ) -> Result<()> {
        self.save_existing_tool(exchange, &attribution.call, Some(attribution), None, None)
    }

    /// Commit the addressed metadata fields without resynchronizing exchange history.
    pub(crate) fn save_tool_metadata(
        &mut self,
        exchange: &Exchange,
        update: &crate::exchange::ToolMetadataUpdate,
        checklist: Option<&crate::exchange::ChecklistAttribution>,
    ) -> Result<()> {
        ensure!(
            checklist.is_none_or(|attribution| attribution.call == update.call),
            "checklist metadata crosses tool ownership"
        );
        self.save_existing_tool(
            exchange,
            &update.call,
            checklist,
            Some(&update.change),
            None,
        )
    }

    fn save_existing_tool(
        &mut self,
        exchange: &Exchange,
        call: &crate::turn::ToolAddress,
        checklist: Option<&crate::exchange::ChecklistAttribution>,
        metadata: Option<&crate::turn::ToolMetadataChange>,
        lifecycle: Option<&crate::exchange::ToolLifecycleUpdate>,
    ) -> Result<()> {
        ensure!(
            exchange.output_store.is_none(),
            "tool lifecycle requires canonical output"
        );
        {
            if let Some(failure) = self.history_write_failure(&exchange.session_id) {
                return Err(failure.into());
            }
            self.event_save_existing_tool(exchange, call, metadata, checklist, lifecycle)
        }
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

    /// Apply output to its original certified background item without loading an exchange.
    pub(crate) fn append_settled_tool_output(
        &self,
        session_id: &str,
        call: crate::turn::ToolAddress,
        delta: &str,
    ) -> Result<SettledToolAppend> {
        self.event_append_settled_tool(session_id, call, delta)
    }

    /// Replace a certified historical stream after its queued append prefix has committed.
    pub(crate) fn replace_settled_tool_output(
        &mut self,
        session_id: &str,
        call: &crate::turn::ToolAddress,
        text: &str,
    ) -> Result<SettledToolReplacement> {
        if let Some(failure) = self.history_write_failure(session_id) {
            return Err(failure.into());
        }
        { self.event_replace_settled_tool(session_id, call, text) }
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
    /// Loads display metadata while leaving every tool-output chunk in SQLite.
    pub(crate) fn list_exchange_metadata(&self, session: &str) -> Result<Vec<Exchange>> {
        self.list_event_exchanges(session)
    }

    /// Reads one byte window and its committed source length without loading other output.
    pub(crate) fn tool_output_bytes(
        &self,
        exchange: &str,
        turn: &str,
        tool: &str,
        offset: u64,
        limit: u64,
    ) -> Result<(Vec<u8>, u64)> {
        self.event_tool_output_bytes(exchange, turn, tool, offset, limit)
    }

    /// Reads timeline metadata without hydrating any stored tool output.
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

    /// Seeks a character page through indexed chunk offsets on one committed snapshot.
    pub(crate) fn tool_output_page(
        &self,
        exchange: &str,
        turn: &str,
        tool: &str,
        offset: usize,
        limit: usize,
    ) -> Result<ToolOutputPage> {
        ensure!(limit > 0, "output page must contain at least one character");
        { self.event_tool_output_page(exchange, turn, tool, offset, limit) }
    }

    /// Commit a tool-output append before it reaches the live timeline.
    pub(crate) fn save_tool_output_delta(
        &self,
        exchange: &Exchange,
        output: &crate::exchange::ToolOutputAppend,
    ) -> Result<()> {
        let session_id = exchange.session_id.clone();
        let output = crate::exchange::ToolOutputAppend {
            call: output.call.clone(),
            turn_id: output.turn_id.clone(),
            offset: output.offset,
            preceding_digest: output.preceding_digest.clone(),
            bytes: output.bytes,
            characters: output.characters,
            delta: output.delta.clone(),
            digest: output.digest.clone(),
            hash_state: output.hash_state.clone(),
        };
        self.connection.writer(&self.data_root)?.commit_scoped(
            super::writer::WriteScope::Session(session_id.clone()),
            move |transaction| Self::event_append_tool(transaction, &session_id, &output),
        )
    }

    /// Commit the first checklist attribution and the tool append that established it.
    pub(crate) fn save_checklist_tool_append(
        &mut self,
        exchange: &Exchange,
        output: &crate::exchange::ToolOutputAppend,
        attribution: &crate::exchange::ChecklistAttribution,
    ) -> Result<()> {
        ensure!(
            output.call == attribution.call,
            "checklist attribution changed tool owner"
        );
        if let Some(failure) = self.history_write_failure(&exchange.session_id) {
            return Err(failure.into());
        }
        { self.event_append_checklist_tool(exchange, output, attribution) }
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
        let start = exchange
            .observe_provider_evidence(&address.scope.clone().into(), &event, 30, Vec::new())?
            .turn_start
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
        let opened = exchange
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
            )?
            .tool_lifecycle
            .context("fixture tool opening")?;
        assert!(store.save_addressed_item_admission(exchange, None, Some(&opened))?);
        let started = exchange
            .observe_provider_evidence(
                &scope,
                &event(ItemEvent::Tool {
                    event: ToolItemEvent::ExecutionStarted,
                }),
                at,
                Vec::new(),
            )?
            .tool_lifecycle
            .context("fixture tool activity")?;
        store.save_tool_lifecycle(exchange, &started)
    }

    #[test]
    fn active_tool_output_replacement_commits_after_the_ordered_prefix() -> Result<()> {
        for managed in [false, true] {
            let root = tempfile::tempdir()?;
            let mut store = SqliteStore::open(root.path())?;
            store.save_session(&super::super::test::session("session", "D:/work"))?;

            let mut exchange = if managed {
                open_indexed_managed_fixture_exchange(&mut store, "active")?
            } else {
                super::super::test::running_exchange("active")
            };
            let item = ItemId::new("tool")?;
            let address = {
                let address = if managed {
                    let address =
                        crate::storage::test::next_indexed_turn_address(&store, &exchange)?;
                    start_indexed_fixture_turn(&mut store, &mut exchange, &address)?;
                    address
                } else {
                    open_fixture_turn(&mut store, &mut exchange)?
                };
                open_indexed_fixture_tool(
                    &mut store,
                    &mut exchange,
                    &address,
                    &item,
                    "write output",
                    31,
                )?;
                address
            };
            let scope = address.scope.clone().into();
            let observe = |exchange: &mut Exchange, update, now| {
                exchange.observe_provider_evidence(
                    &scope,
                    &ProviderEvent::Item {
                        thread_id: address.thread_id.clone(),
                        turn_id: address.turn_id.clone(),
                        item_id: item.clone(),
                        event: ItemEvent::Tool {
                            event: ToolItemEvent::Output(update),
                        },
                    },
                    now,
                    Vec::new(),
                )
            };
            store
                .connection
                .writer(&store.data_root)?
                .connection()?
                .execute_batch({
                    "CREATE TEMP TRIGGER forbid_tool_history_rewrite BEFORE UPDATE ON exchange
                 BEGIN SELECT RAISE(ABORT, 'unexpected history rewrite'); END;
                 CREATE TEMP TRIGGER block_replacement_chunk BEFORE INSERT ON content_chunk
                 WHEN CAST(NEW.bytes AS TEXT) LIKE 'ν replacement%'
                 BEGIN SELECT RAISE(ABORT, 'replacement chunk unavailable'); END"
                })?;
            let appended = observe(&mut exchange, TextUpdate::Append("old\n".into()), 40)?;
            store.save_tool_output_delta(
                &exchange,
                &appended.tool_output.context("accepted append")?,
            )?;
            let observed = observe(
                &mut exchange,
                TextUpdate::Replace("ν replacement\n".into()),
                50,
            )?;
            let replacement = observed
                .tool_output_replacement
                .context("accepted replacement")?;
            let exchange_id = exchange.id.clone();
            let loaded_output =
                |store: &SqliteStore| -> Result<(crate::turn::ToolOutputText, u64)> {
                    let loaded = store
                        .load_exchange(&exchange_id)?
                        .context("retained exchange")?;
                    let (_, tool, _) = loaded
                        .tool_history_record(&replacement.call)
                        .context("retained tool")?;
                    Ok((tool.output.clone(), loaded.metrics.observed_elapsed_ms))
                };
            let durable_elapsed = loaded_output(&store)?.1;
            assert!(
                format!(
                    "{:#}",
                    store
                        .save_tool_output_replacement(&exchange, &replacement)
                        .unwrap_err()
                )
                .contains("replacement chunk unavailable")
            );
            assert_eq!(loaded_output(&store)?.0, "old\n");
            store
                .connection
                .writer(&store.data_root)?
                .connection()?
                .execute_batch("DROP TRIGGER block_replacement_chunk")?;
            let conflicting = crate::exchange::ToolOutputReplacement {
                call: replacement.call.clone(),
                preceding_bytes: replacement.preceding_bytes,
                preceding_digest: "wrong digest".into(),
            };
            assert!(
                store
                    .save_tool_output_replacement(&exchange, &conflicting)
                    .unwrap_err()
                    .to_string()
                    .contains(if true {
                        "disagrees with its committed prefix"
                    } else {
                        "conflicts with its committed prefix"
                    })
            );
            store.save_tool_output_replacement(&exchange, &replacement)?;
            store.save_tool_output_replacement(&exchange, &replacement)?;
            let appended = observe(&mut exchange, TextUpdate::Append("after\n".into()), 51)?;
            store.save_tool_output_delta(
                &exchange,
                &appended.tool_output.context("accepted append")?,
            )?;
            drop(store);
            let reopened = SqliteStore::read_only(root.path())?;
            let (output, elapsed) = loaded_output(&reopened)?;
            assert_eq!(output, "ν replacement\nafter\n");
            assert_eq!(elapsed, durable_elapsed);
        }
        Ok(())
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
                    "UPDATE content_chunk SET bytes = x'FF' WHERE stream_id = (
                     SELECT opening_stream_id FROM exchange WHERE id = ?1
                 )",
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
    fn live_tool_metadata_preserves_output_and_rolls_back_its_predecessor() -> Result<()> {
        use forge_provider_api::{
            ItemEvent, ItemId, ProviderEvent, TextUpdate, ToolInputUpdate, ToolItemEvent,
        };

        let root = tempfile::tempdir()?;
        let mut store = SqliteStore::open(root.path())?;
        store.save_session(&super::super::test::session("session", "."))?;
        store.save_agent_run(&crate::agent::Agent::primary("session", 0))?;
        let mut exchange = super::super::test::running_exchange("tool-metadata");
        let address = open_fixture_turn(&mut store, &mut exchange)?;
        let item = ItemId::new("active")?;

        {
            open_indexed_fixture_tool(&mut store, &mut exchange, &address, &item, "before", 40)?;
            let appended = exchange
                .observe_provider_evidence(
                    &address.scope.clone().into(),
                    &ProviderEvent::Item {
                        thread_id: address.thread_id.clone(),
                        turn_id: address.turn_id.clone(),
                        item_id: item.clone(),
                        event: ItemEvent::Tool {
                            event: ToolItemEvent::Output(TextUpdate::Append(
                                "retained output".into(),
                            )),
                        },
                    },
                    40,
                    Vec::new(),
                )?
                .tool_output
                .context("fixture tool output")?;
            store.save_tool_output_delta(&exchange, &appended)?;
        }
        let call = crate::turn::ToolAddress {
            turn: address.clone(),
            item_id: ItemId::new("active")?,
        };
        let update = |exchange: &mut Exchange, event, now_ms| {
            exchange
                .observe_provider_evidence(
                    &address.scope.clone().into(),
                    &ProviderEvent::Item {
                        thread_id: address.thread_id.clone(),
                        turn_id: address.turn_id.clone(),
                        item_id: call.item_id.clone(),
                        event: ItemEvent::Tool { event },
                    },
                    now_ms,
                    Vec::new(),
                )?
                .tool_metadata
                .context("accepted tool metadata")
        };
        let before = crate::codec::to_value(&exchange)?;
        let durable_before = crate::codec::to_value(
            &store
                .load_exchange(&exchange.id)?
                .context("durable tool fixture")?,
        )?;

        store
            .connection
            .writer(&store.data_root)?
            .connection()?
            .execute_batch({
                "CREATE TEMP TRIGGER forbid_tool_metadata_header_rewrite BEFORE UPDATE ON exchange
             BEGIN SELECT RAISE(ABORT,'tool metadata rewrote exchange header'); END;
             CREATE TEMP TRIGGER reject_tool_metadata BEFORE UPDATE OF execution_json ON tool_call
             WHEN NEW.title = 'after'
             BEGIN SELECT RAISE(ABORT,'tool metadata unavailable'); END;"
            })?;
        let title = update(
            &mut exchange,
            ToolItemEvent::TitleChanged("after".into()),
            50,
        )?;
        let error = store
            .save_tool_metadata(&exchange, &title, None)
            .unwrap_err();
        assert!(format!("{error:#}").contains("tool metadata unavailable"));
        exchange.restore_tool_metadata(&title);
        assert_eq!(crate::codec::to_value(&exchange)?, before);
        assert_eq!(exchange.running_tool_label().as_deref(), Some("before"));
        let loaded = store
            .load_exchange(&exchange.id)?
            .context("durable tool predecessor")?;
        assert_eq!(crate::codec::to_value(&loaded)?, durable_before);

        store
            .connection
            .writer(&store.data_root)?
            .connection()?
            .execute_batch("DROP TRIGGER reject_tool_metadata")?;
        let title = update(
            &mut exchange,
            ToolItemEvent::TitleChanged("after".into()),
            50,
        )?;
        store.save_tool_metadata(&exchange, &title, None)?;
        assert!(store.save_tool_metadata(&exchange, &title, None).is_err());
        for delta in ["λ", " trailing"] {
            let input = update(
                &mut exchange,
                ToolItemEvent::Input(ToolInputUpdate::Text(TextUpdate::Append(delta.into()))),
                55,
            )?;
            store.save_tool_metadata(&exchange, &input, None)?;
            assert!(store.save_tool_metadata(&exchange, &input, None).is_err());
        }
        let mut chunks = store.connection().prepare(
            "SELECT chunk.byte_offset, chunk.character_offset, chunk.bytes, json_extract(tool.execution_json, '$.execution.input')
             FROM tool_call AS tool JOIN content_chunk AS chunk ON chunk.stream_id = tool.input_stream_id
             WHERE tool.turn_id = ?1 AND tool.item_id = ?2 ORDER BY chunk.byte_offset",
        )?;
        let chunk_rows = chunks
            .query_map(
                rusqlite::params![call.turn.scope.turn_id.as_str(), call.item_id.as_str()],
                |row| {
                    Ok((
                        row.get::<_, usize>(0)?,
                        row.get::<_, usize>(1)?,
                        row.get::<_, Vec<u8>>(2)?,
                        row.get::<_, String>(3)?,
                    ))
                },
            )?
            .collect::<rusqlite::Result<Vec<_>>>()?;
        assert_eq!(
            chunk_rows,
            vec![
                (0, 0, "λ".as_bytes().to_vec(), String::new()),
                (2, 1, b" trailing".to_vec(), String::new()),
            ]
        );
        let opened = SqliteStore::read_only(root.path())?;
        let retained = opened
            .load_exchange(&exchange.id)?
            .context("retained metadata tool")?;
        let (_, tool, execution) = retained
            .tool_history_record(&call)
            .context("original tool owner")?;
        assert_eq!(tool.title, "after");
        assert_eq!(tool.output, "retained output");
        assert_eq!(execution.input, "λ trailing");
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
                    opened.tool_lifecycle.as_ref()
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
                opened.message.as_ref(),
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
            store.save_tool_lifecycle(&exchange, &update.tool_lifecycle.context("tool start")?)?;
        }
        let output = apply(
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
        let background = background.tool_lifecycle.context("background")?;
        let error = store
            .save_tool_lifecycle(&exchange, &background)
            .unwrap_err();
        assert!(
            error
                .to_string()
                .contains("committed owner or output prefix")
        );
        let loaded = store
            .load_exchange_metadata(&exchange.id)?
            .context("owner")?;
        let (_, tool, execution) = loaded
            .tool_history_record(&background.call)
            .context("first tool")?;
        assert!(!execution.is_running_background(tool));
        assert_eq!(saved_header(&store)?, header);
        store.save_tool_output_delta(&exchange, &output.tool_output.context("output")?)?;
        store.save_tool_lifecycle(&exchange, &background)?;
        let loaded = store
            .load_exchange_metadata(&exchange.id)?
            .context("owner")?;
        let turn = loaded.turn[0].id();
        let tool = loaded.tool(turn, &first).context("first tool")?;
        {
            assert!(tool.output.is_empty());
            let page = store.tool_output_page(&exchange.id, turn, first.as_str(), 0, 6)?;
            assert_eq!(page.output, "prefix");
            assert_eq!(page.total_chars, 6);
        }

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
        store.save_tool_lifecycle(&exchange, &completed.tool_lifecycle.context("completion")?)?;
        let message = apply(
            &mut exchange,
            &message,
            ItemEvent::Message {
                event: MessageItemEvent::Delta(" prose".into()),
            },
            70,
        )?;
        let Some(crate::exchange::MessageUpdate::Appended(append)) = message.message else {
            anyhow::bail!("expected an accepted message append");
        };
        store.save_message_append(&exchange, append)?;
        assert_eq!(saved_header(&store)?, header);

        let reader = SqliteStore::read_only(root.path())?;
        let loaded = reader
            .load_exchange_metadata(&exchange.id)?
            .context("owner")?;
        let turn = loaded.turn[0].id();
        assert_eq!(
            reader
                .tool_output_page(&exchange.id, turn, first.as_str(), 0, 32)?
                .output,
            "final"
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
