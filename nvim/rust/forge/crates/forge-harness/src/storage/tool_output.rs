use std::collections::BTreeSet;

use anyhow::{Context, Result, ensure};
use rusqlite::{Connection, OptionalExtension, params};
use serde_json::Value;

use super::{
    SqliteStore,
    event_store::admission::{read_id, row_id},
};
use crate::exchange::{CommittedBackgroundTool, Exchange, ToolClock};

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
        output: crate::exchange::ToolOutputAppend,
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
            self.settle_write_behind();
            if let Some(failure) = self.write_behind_failure(&exchange.session_id) {
                return Err(failure.into());
            }
            return self.event_save_tool_replacement(exchange, replacement, checklist);
        }
    }

    /// Persist a pause of an already committed exchange without rewriting its history.
    pub(crate) fn save_paused_exchange_clock(
        &mut self,
        exchange: &Exchange,
        now_ms: i64,
    ) -> Result<()> {
        ensure!(
            exchange.execution_started_at_ms().is_none(),
            "exchange clock is still running"
        );
        {
            return self.save_event_exchange_clock(exchange, now_ms);
        }
    }

    /// Commit only answer wait membership and its clock and occupancy changes.
    pub(crate) fn save_question_waits(
        &mut self,
        exchange: &Exchange,
        previous_clock: crate::exchange::ExchangeClock,
        previous_questions: &[String],
        previous_blockers: usize,
    ) -> Result<()> {
        return self.save_event_question_waits(
            exchange,
            previous_clock,
            previous_questions,
            previous_blockers,
        );
    }

    /// Commit an approval receipt and its wait membership with the same timing record.
    pub(crate) fn save_approval_observation(
        &mut self,
        exchange: &Exchange,
        event: &crate::provider::PermissionApprovalEvent,
        previous: &crate::exchange::ApprovalObservationEdit,
    ) -> Result<()> {
        return self.save_event_approval_wait(exchange, event, previous);
    }

    /// Commit the parent exchange's child-wait membership and occupancy.
    pub(crate) fn save_agent_wait(
        &mut self,
        exchange: &Exchange,
        previous: crate::exchange::WaitBlockerState,
    ) -> Result<()> {
        return self.save_event_agent_wait(exchange, previous);
    }

    /// Change the collection label at its durable predecessor without rewriting turn history.
    pub(crate) fn save_exchange_collection(
        &mut self,
        exchange: &Exchange,
        next: Option<crate::exchange::ExchangeCollection>,
        now_ms: i64,
    ) -> Result<()> {
        return self.save_event_exchange_collection(exchange, next, now_ms);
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
        self.save_existing_tool(exchange, &update.call, None, None)
    }

    /// Commit metadata for an existing tool and attach its first checklist attribution.
    pub(crate) fn save_checklist_tool_metadata(
        &mut self,
        exchange: &Exchange,
        attribution: &crate::exchange::ChecklistAttribution,
    ) -> Result<()> {
        self.save_existing_tool(exchange, &attribution.call, Some(attribution), None)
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
        self.save_existing_tool(exchange, &update.call, checklist, Some(&update.change))
    }

    fn save_existing_tool(
        &mut self,
        exchange: &Exchange,
        call: &crate::turn::ToolAddress,
        checklist: Option<&crate::exchange::ChecklistAttribution>,
        metadata: Option<&crate::turn::ToolMetadataChange>,
    ) -> Result<()> {
        ensure!(
            exchange.output_store.is_none(),
            "tool lifecycle requires canonical output"
        );
        {
            self.settle_write_behind();
            if let Some(failure) = self.write_behind_failure(&exchange.session_id) {
                return Err(failure.into());
            }
            return self.event_save_existing_tool(exchange, call, metadata, checklist);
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
        self.settle_write_behind();
        if let Some(failure) = self.write_behind_failure(session_id) {
            return Err(failure.into());
        }
        return self.event_update_settled_tool(session_id, call, event, now_ms);
    }

    /// Apply output to its original certified background item without loading an exchange.
    pub(crate) fn append_settled_tool_output(
        &self,
        session_id: &str,
        call: crate::turn::ToolAddress,
        delta: &str,
    ) -> Result<SettledToolAppend> {
        return self.event_append_settled_tool(session_id, call, delta);
    }

    /// Replace a certified historical stream after its queued append prefix has committed.
    pub(crate) fn replace_settled_tool_output(
        &mut self,
        session_id: &str,
        call: &crate::turn::ToolAddress,
        text: &str,
    ) -> Result<SettledToolReplacement> {
        self.settle_write_behind();
        if let Some(failure) = self.write_behind_failure(session_id) {
            return Err(failure.into());
        }
        {
            return self.event_replace_settled_tool(session_id, call, text);
        }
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
            return self.read_snapshot(|| {
                let requested = agents
                    .iter()
                    .filter(|agent| agent.session_id == session && !agent.is_primary())
                    .map(|agent| agent.id.as_str())
                    .collect::<Vec<_>>();
                let mut statement = self.connection.prepare_cached(&format!(
                    "{MANAGED_SESSION_TREE} SELECT work.id {INDEXED_DELEGATED_EXCHANGES}
                     AND child.deleted = 0 AND child.id IN (SELECT value FROM json_each(?2))
                     ORDER BY child.id, work.opening_source_event_id",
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
            });
        }
    }
    /// Loads display metadata while leaving every tool-output chunk in SQLite.
    pub(crate) fn list_exchange_metadata(&self, session: &str) -> Result<Vec<Exchange>> {
        return self.list_event_exchanges(session);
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
        return self.event_tool_output_bytes(exchange, turn, tool, offset, limit);
    }

    /// Reads timeline metadata without hydrating any stored tool output.
    pub(crate) fn load_exchange_metadata(&self, id: &str) -> Result<Option<Exchange>> {
        return self.load_event_exchange_metadata(id);
    }

    /// Read one delegated exchange for attribution while leaving tool output deferred.
    pub(crate) fn load_delegated_exchange_metadata(
        &self,
        session_id: &str,
        agent_id: &str,
        exchange_id: &str,
    ) -> Result<Option<Exchange>> {
        return self.read_snapshot(|| {
            let owned: bool = self
                .connection
                .prepare_cached(&format!(
                    "{MANAGED_SESSION_TREE} SELECT EXISTS(SELECT 1 {INDEXED_DELEGATED_EXCHANGES}
                     AND child.id = ?2 AND work.id = ?3)",
                ))?
                .query_row(params![session_id, agent_id, row_id(exchange_id)?], |row| {
                    row.get(0)
                })?;
            if !owned {
                return Ok(None);
            }
            self.load_event_exchange_metadata(exchange_id)
        });
    }

    /// Find a root exchange by its opening input without loading tool output or unrelated exchanges.
    pub(crate) fn load_input_exchange(
        &self,
        session: &str,
        input: &str,
    ) -> Result<Option<Exchange>> {
        return self.load_event_input_exchange(session, input);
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
        {
            return self.event_tool_output_page(exchange, turn, tool, offset, limit);
        }
    }

    /// Queue one tool-output append whose text is already shown. The writer thread checks
    /// that the append follows the saved byte offset, so the saved output stays a prefix.
    pub(crate) fn save_tool_output_delta_behind(
        &self,
        exchange: &Exchange,
        output: &crate::exchange::ToolOutputAppend,
    ) -> Result<()> {
        let session_id = exchange.session_id.clone();
        let output = crate::exchange::ToolOutputAppend {
            call: output.call.clone(),
            turn_id: output.turn_id.clone(),
            offset: output.offset,
            bytes: output.bytes,
            characters: output.characters,
            delta: output.delta.clone(),
            digest: output.digest.clone(),
            hash_state: output.hash_state.clone(),
        };
        let now = crate::provider::retry::now_ms();
        let ticket = self.connection.writer(&self.data_root)?.enqueue(
            super::writer::WriteScope::Session(session_id.clone()),
            move |transaction| Self::event_append_tool(transaction, &session_id, &output, now),
        )?;
        self.connection.retain(ticket);
        return Ok(());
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
        self.settle_write_behind();
        if let Some(failure) = self.write_behind_failure(&exchange.session_id) {
            return Err(failure.into());
        }
        {
            return self.event_append_checklist_tool(exchange, output, attribution);
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::session::SessionStore;
    use forge_provider_api::{
        AgentMessageStart, InspectableArguments, ItemCompletion, ItemEvent, ItemId, ItemStart,
        MessageClassification, MessageItemEvent, ProviderEvent, TextUpdate, ToolCompletion,
        ToolDescriptor, ToolItemEvent, ToolOutcome, TurnEvent, turn::TurnStarted,
    };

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
        assert!(store.save_native_turn_start(exchange, &start)?);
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
        let task = store.admit_agent_task(&agent, &task, &parent, None)?;
        store.start_agent_inbox_task(&agent, &task.id, &[])?;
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
    fn historical_background_metadata_restores_the_tool_occupancy() -> Result<()> {
        let root = tempfile::tempdir()?;
        let mut store = SqliteStore::open(root.path())?;
        store.save_session(&super::super::test::session("session", "D:/work"))?;

        let mut exchange = { open_indexed_managed_fixture_exchange(&mut store, "managed")? };
        let address = crate::storage::test::next_indexed_turn_address(&store, &exchange)?;
        let scope = address.scope.clone().into();
        let item_id = ItemId::new("background")?;
        let outcome = crate::turn::TurnOutcome::Completed {
            stop_reason: forge_provider_api::turn::TurnCompletionReason::Normal,
        };
        {
            start_indexed_fixture_turn(&mut store, &mut exchange, &address)?;
            open_indexed_fixture_tool(
                &mut store,
                &mut exchange,
                &address,
                &item_id,
                "Produce output",
                31,
            )?;
            let backgrounded = exchange
                .observe_provider_evidence(
                    &scope,
                    &ProviderEvent::Item {
                        thread_id: address.thread_id.clone(),
                        turn_id: address.turn_id.clone(),
                        item_id: item_id.clone(),
                        event: ItemEvent::Tool {
                            event: ToolItemEvent::Backgrounded,
                        },
                    },
                    31,
                    Vec::new(),
                )?
                .tool_lifecycle
                .context("fixture backgrounded tool")?;
            store.save_tool_lifecycle(&exchange, &backgrounded)?;
            let completed = crate::provider::test_support::completed_turn(
                address.scope.clone(),
                forge_provider_api::TurnResult::new(
                    outcome,
                    36,
                    None,
                    Vec::new(),
                    Vec::new(),
                    None,
                )?,
            )?;
            let terminal = exchange
                .prepare_terminal_turn(&address, &completed, 36)?
                .context("fixture finished turn")?;
            store.save_terminal_turn(&exchange, &terminal)?;
            exchange.apply_terminal_turn(&terminal);
        }
        assert_eq!(exchange.metrics.activity_counts(), (0, 0));
        let before_update = store
            .load_exchange(&exchange.id)?
            .context("managed exchange before background update")?;
        let before_update_counts = before_update.metrics.activity_counts();

        let update = ProviderEvent::Item {
            thread_id: address.thread_id.clone(),
            turn_id: address.turn_id.clone(),
            item_id: item_id.clone(),
            event: ItemEvent::Tool {
                event: ToolItemEvent::TitleChanged("Writing output".into()),
            },
        };
        let ProviderEvent::Item {
            event: metadata, ..
        } = &update
        else {
            unreachable!("tool metadata is an item event");
        };
        let call = crate::turn::ToolAddress {
            turn: address,
            item_id,
        };
        for now in [42, 50] {
            assert!(exchange.observe_provider_event(&scope, &update, now)?);
            assert!(matches!(
                store.update_settled_tool(&exchange.session_id, call.clone(), metadata, now)?,
                SettledToolUpdate::Updated { .. }
            ));
            let loaded = store
                .load_exchange(&exchange.id)?
                .context("managed exchange")?;
            assert_eq!(loaded.metrics.activity_counts(), (1, 1));
            assert_eq!(
                crate::codec::to_value(&loaded)?,
                crate::codec::to_value(&exchange)?
            );
        }
        let completion = ItemEvent::Completed(ItemCompletion::CommandExecution(ToolCompletion {
            outcome: ToolOutcome::Succeeded,
            descriptor: None,
            output: None,
            changes: Default::default(),
        }));
        assert!(exchange.observe_provider_event(
            &scope,
            &ProviderEvent::Item {
                thread_id: call.turn.thread_id.clone(),
                turn_id: call.turn.turn_id.clone(),
                item_id: call.item_id.clone(),
                event: completion.clone(),
            },
            60
        )?);
        assert!(matches!(
            store.update_settled_tool(&exchange.session_id, call, &completion, 60)?,
            SettledToolUpdate::Updated { .. }
        ));
        let completed = store
            .load_exchange(&exchange.id)?
            .context("managed exchange after background completion")?;
        assert_eq!(completed.metrics.activity_counts(), (0, 0));
        assert_eq!(
            crate::codec::to_value(&completed)?,
            crate::codec::to_value(&exchange)?
        );
        assert_eq!(
            before_update_counts,
            (0, 0),
            "reopening before a late update restored settled occupancy"
        );
        Ok(())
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
            store.connection().execute_batch({
                "CREATE TEMP TRIGGER forbid_tool_history_rewrite BEFORE UPDATE ON session_event
                 WHEN OLD.kind IN ('exchange_opened', 'tool_opened')
                 BEGIN SELECT RAISE(ABORT, 'unexpected history rewrite'); END;
                 CREATE TEMP TRIGGER block_replacement_timing BEFORE INSERT ON session_event
                 WHEN NEW.kind = 'exchange_clock_changed'
                 BEGIN SELECT RAISE(ABORT, 'replacement timing unavailable'); END"
            })?;
            let appended = observe(&mut exchange, TextUpdate::Append("old\n".into()), 40)?;
            store.save_tool_output_delta_behind(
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
            assert!(
                format!(
                    "{:#}",
                    store
                        .save_tool_output_replacement(&exchange, &replacement)
                        .unwrap_err()
                )
                .contains("replacement timing unavailable")
            );
            assert_eq!(loaded_output(&store)?.0, "old\n");
            store
                .connection()
                .execute_batch("DROP TRIGGER block_replacement_timing")?;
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
            store.save_tool_output_delta_behind(
                &exchange,
                &appended.tool_output.context("accepted append")?,
            )?;
            store.settle_write_behind();
            drop(store);
            let reopened = SqliteStore::read_only(root.path())?;
            let (output, elapsed) = loaded_output(&reopened)?;
            assert_eq!(output, "ν replacement\nafter\n");
            assert_eq!(elapsed, exchange.elapsed(50));
        }
        Ok(())
    }

    #[test]
    fn paused_exchange_clock_restores_without_rewriting_history() -> Result<()> {
        let root = tempfile::tempdir()?;
        let mut store = SqliteStore::open(root.path())?;
        store.save_session(&super::super::test::session("session", "D:/work"))?;
        store.save_agent_run(&crate::agent::Agent::primary("session", 0))?;
        let mut exchange = super::super::test::running_exchange("active");
        exchange.metrics.user_wait_resume = true;

        {
            store.save_allocated_exchange_opening(&mut exchange, None, None)?;
        }

        let headers: String = store.connection().query_row(
            { "SELECT details FROM session_event WHERE exchange_id=1 AND kind='exchange_opened'" },
            [],
            |row| row.get(0),
        )?;
        let headers: Value = super::super::decode(&headers)?;
        assert!(headers.get("execution_started_at_ms").is_none());
        assert!(headers.get("duration_ms").is_none());
        assert_eq!(
            store
                .load_exchange(&exchange.id)?
                .context("active exchange")?
                .execution_started_at_ms(),
            Some(30)
        );
        store.connection().execute_batch({
            "CREATE TEMP TRIGGER forbid_history_rewrite BEFORE UPDATE ON session_event
             WHEN OLD.kind = 'exchange_opened'
             BEGIN SELECT RAISE(ABORT, 'unexpected exchange rewrite'); END"
        })?;
        exchange.cancellation_requested = true;
        exchange.pause(530);
        store.save_paused_exchange_clock(&exchange, 530)?;
        drop(store);

        let reopened = SqliteStore::read_only(root.path())?;
        let restored = reopened
            .load_exchange(&exchange.id)?
            .context("reopened exchange")?;
        assert_eq!(restored.execution_started_at_ms(), None);
        assert_eq!(restored.duration_ms(), 520);
        assert!(restored.cancellation_requested);
        assert!(!restored.metrics.user_wait_resume);
        Ok(())
    }

    #[test]
    fn indexed_exchange_reopens_at_the_committed_pause() -> Result<()> {
        use crate::exchange::ExchangeCollection;

        let root = tempfile::tempdir()?;
        let mut store = SqliteStore::open(root.path())?;
        store.save_session(&super::super::test::session("session", "D:/work"))?;
        let mut exchange = super::super::test::running_exchange("active");
        store.save_allocated_exchange_opening(&mut exchange, None, None)?;
        exchange.cancellation_requested = true;
        exchange.pause(530);
        store.save_paused_exchange_clock(&exchange, 530)?;
        store.save_exchange_collection(&exchange, Some(ExchangeCollection::Settling), 531)?;
        assert!(
            store
                .save_exchange_collection(&exchange, None, 532)
                .is_err()
        );
        drop(store);

        let reopened = SqliteStore::open(root.path())?;
        let retained = reopened
            .load_exchange(&exchange.id)?
            .context("reopened exchange")?;
        assert_eq!(retained.execution_started_at_ms(), None);
        assert_eq!(retained.duration_ms(), exchange.duration_ms());
        assert_eq!(retained.collection, Some(ExchangeCollection::Settling));
        assert!(retained.cancellation_requested);
        Ok(())
    }

    #[test]
    fn approval_wait_commits_receipts_in_order_and_preserves_overlapping_waits() -> Result<()> {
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

        store.connection().execute_batch({
            "CREATE TEMP TRIGGER freeze_approval_turn BEFORE UPDATE ON session_event
             WHEN OLD.kind GLOB 'turn_*'
             BEGIN SELECT RAISE(ABORT,'approval rewrote turn history'); END;"
        })?;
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
        assert!(exchange.commit_question_waits(
            &question,
            41,
            |staged, clock, questions, blockers| {
                store.save_question_waits(staged, clock, questions, blockers)
            }
        )?);
        assert!(apply(&mut exchange, &mut store, &requested("second")?, 42)?.is_some());
        assert!(apply(&mut exchange, &mut store, &resolved("first", 43)?, 43)?.is_some());
        assert!(exchange.metrics.awaiting_approval());
        assert!(exchange.metrics.awaiting_answer());
        assert!(exchange.execution_started_at_ms().is_none());

        store.connection().execute_batch({
            "CREATE TEMP TRIGGER refuse_approval_timing BEFORE INSERT ON session_event
             WHEN NEW.kind = 'exchange_clock_changed'
             BEGIN SELECT RAISE(ABORT,'approval timing refused'); END;"
        })?;
        let resolution = resolved("second", 44)?;
        let error = apply(&mut exchange, &mut store, &resolution, 44)
            .err()
            .context("approval timing must fail")?;
        assert!(format!("{error:#}").contains("approval timing refused"));
        assert_eq!(exchange.approval_resolution.len(), 1);
        assert!(exchange.metrics.awaiting_approval());
        assert!(exchange.metrics.awaiting_answer());
        assert!(exchange.metrics.user_wait_resume);
        let saved = store
            .load_exchange(&exchange.id)?
            .context("retained approval")?;
        assert_eq!(saved.approval_resolution.len(), 1);
        assert!(saved.metrics.awaiting_approval());
        assert!(saved.metrics.awaiting_answer());

        store
            .connection()
            .execute_batch("DROP TRIGGER refuse_approval_timing")?;
        assert!(apply(&mut exchange, &mut store, &resolution, 44)?.is_some());
        assert!(!exchange.metrics.awaiting_approval());
        assert!(exchange.metrics.awaiting_answer());
        assert!(exchange.execution_started_at_ms().is_none());
        assert!(apply(&mut exchange, &mut store, &resolution, 45)?.is_none());
        let mut reloaded = store
            .load_exchange(&exchange.id)?
            .context("committed approval")?;
        assert_eq!(reloaded.approval_resolution.len(), 2);
        assert!(apply(&mut reloaded, &mut store, &resolution, 45)?.is_none());
        assert!(apply(&mut reloaded, &mut store, &resolved("second", 45)?, 45).is_err());
        assert!(apply(&mut reloaded, &mut store, &requested("first")?, 47)?.is_none());
        assert!(exchange.commit_question_waits(
            &BTreeSet::new(),
            50,
            |staged, clock, questions, blockers| {
                store.save_question_waits(staged, clock, questions, blockers)
            },
        )?);
        assert_eq!(exchange.execution_started_at_ms(), Some(50));
        let saved = store
            .load_exchange(&exchange.id)?
            .context("resumed approval")?;
        assert_eq!(saved.execution_started_at_ms(), Some(50));
        assert!(!saved.metrics.awaiting_user());
        assert_eq!(saved.approval_resolution[0].request_id().as_str(), "first");
        assert_eq!(saved.approval_resolution[1].request_id().as_str(), "second");
        Ok(())
    }

    #[test]
    fn child_wait_commit_updates_only_membership_and_timing() -> Result<()> {
        let root = tempfile::tempdir()?;
        let mut store = SqliteStore::open(root.path())?;
        store.save_session(&super::super::test::session("session", "D:/work"))?;
        store.save_agent_run(&crate::agent::Agent::primary("session", 0))?;
        let mut exchange = super::super::test::running_exchange("child-wait");
        let address = open_fixture_turn(&mut store, &mut exchange)?;

        let clock = exchange.clock;
        store.connection().execute_batch({
            "CREATE TEMP TRIGGER freeze_turn BEFORE UPDATE ON session_event WHEN OLD.kind GLOB 'turn_*'
             BEGIN SELECT RAISE(ABORT,'child wait rewrote terminal history'); END;
             CREATE TEMP TRIGGER refuse_wait_timing BEFORE INSERT ON session_event WHEN NEW.kind = 'exchange_clock_changed'
             BEGIN SELECT RAISE(ABORT,'child wait timing refused'); END;"
        })?;
        let error = exchange
            .commit_agent_wait(true, 40, |staged, previous| {
                store.save_agent_wait(staged, previous)
            })
            .err()
            .context("expected a timing rejection")?;
        assert!(format!("{error:#}").contains("child wait timing refused"));
        assert_eq!(exchange.clock, clock);
        assert!(!exchange.metrics.waiting_for_agent());
        assert_eq!(exchange.metrics.activity_counts(), (0, 0));
        let saved = store
            .load_exchange(&exchange.id)?
            .context("rolled-back child wait")?;
        assert!(!saved.metrics.waiting_for_agent());
        assert_eq!(saved.metrics.activity_counts(), (0, 0));
        store
            .connection()
            .execute_batch("DROP TRIGGER refuse_wait_timing")?;

        assert!(
            exchange
                .commit_agent_wait(true, 40, |staged, previous| {
                    store.save_agent_wait(staged, previous)
                })?
                .is_some()
        );
        let saved = store
            .load_exchange(&exchange.id)?
            .context("committed child wait")?;
        assert!(saved.has_turn(&address));
        assert!(saved.metrics.waiting_for_agent());
        assert_eq!(saved.metrics.activity_counts(), (0, 1));
        assert_eq!(saved.clock, clock);
        assert!(
            exchange
                .commit_agent_wait(true, 41, |_, _| {
                    anyhow::bail!("duplicate child wait must avoid storage")
                })?
                .is_none()
        );

        assert!(
            exchange
                .commit_agent_wait(false, 50, |staged, previous| {
                    store.save_agent_wait(staged, previous)
                })?
                .is_some()
        );
        let saved = store
            .load_exchange(&exchange.id)?
            .context("finished child wait")?;
        assert!(!saved.metrics.waiting_for_agent());
        assert_eq!(saved.metrics.activity_counts(), (0, 0));
        assert_eq!(saved.metrics.blocked_duration_ms, 10);
        assert_eq!(saved.clock, clock);
        Ok(())
    }

    #[test]
    fn question_wait_commits_only_membership_and_timing_and_restores_on_failure() -> Result<()> {
        let root = tempfile::tempdir()?;
        let mut store = SqliteStore::open(root.path())?;
        store.save_session(&super::super::test::session("session", "D:/work"))?;
        store.save_agent_run(&crate::agent::Agent::primary("session", 0))?;
        let mut exchange = super::super::test::running_exchange("question-wait");
        let address = open_fixture_turn(&mut store, &mut exchange)?;

        {
            exchange.commit_agent_wait(true, 40, |staged, previous| {
                store.save_agent_wait(staged, previous)
            })?;
        }
        store.connection().execute_batch({
            "CREATE TEMP TRIGGER guard_wait_header BEFORE UPDATE ON session_event WHEN OLD.kind = 'exchange_opened'
             BEGIN SELECT RAISE(ABORT,'wait changed unrelated metadata'); END;
             CREATE TEMP TRIGGER refuse_wait_timing BEFORE INSERT ON session_event WHEN NEW.kind = 'exchange_clock_changed'
             BEGIN SELECT RAISE(ABORT,'wait timing failure'); END;"
        })?;
        let waiting = BTreeSet::from(["question-id".to_owned()]);
        let before = exchange.clock;
        let elapsed_before = exchange.metrics.observed_elapsed_ms;
        let error = exchange
            .commit_question_waits(&waiting, 50, |exchange, clock, questions, blockers| {
                store.save_question_waits(exchange, clock, questions, blockers)
            })
            .unwrap_err();
        assert!(error.to_string().contains("wait timing failure"));
        assert_eq!(exchange.clock, before);
        assert!(!exchange.metrics.awaiting_user());
        assert!(!exchange.metrics.user_wait_resume);
        assert!(exchange.metrics.waiting_for_agent());
        assert_eq!(exchange.metrics.observed_elapsed_ms, elapsed_before);
        let restored = store
            .load_exchange(&exchange.id)?
            .context("rolled back wait")?;
        assert_eq!(restored.clock, before);
        assert!(!restored.metrics.awaiting_user());
        store
            .connection()
            .execute_batch("DROP TRIGGER refuse_wait_timing")?;
        assert!(exchange.commit_question_waits(
            &waiting,
            50,
            |exchange, clock, questions, blockers| {
                store.save_question_waits(exchange, clock, questions, blockers)
            }
        )?);
        let paused = store
            .load_exchange(&exchange.id)?
            .context("committed wait")?;
        assert_eq!(paused.clock, exchange.clock);
        assert!(paused.metrics.awaiting_user());
        assert!(paused.metrics.waiting_for_agent());
        assert!(paused.has_turn(&address));
        assert!(exchange.commit_question_waits(
            &BTreeSet::new(),
            80,
            |exchange, clock, questions, blockers| {
                store.save_question_waits(exchange, clock, questions, blockers)
            }
        )?);
        let resumed = store.load_exchange(&exchange.id)?.context("ended wait")?;
        assert_eq!(resumed.execution_started_at_ms(), Some(80));
        assert!(!resumed.metrics.awaiting_user());
        assert!(resumed.metrics.waiting_for_agent());
        Ok(())
    }

    #[test]
    fn collection_acknowledgement_changes_only_the_matching_clock() -> Result<()> {
        use crate::exchange::ExchangeCollection;

        let root = tempfile::tempdir()?;
        let mut store = SqliteStore::open(root.path())?;
        store.save_session(&super::super::test::session("session", "D:/work"))?;
        store.save_agent_run(&crate::agent::Agent::primary("session", 0))?;
        let mut exchange = super::super::test::running_exchange("collection");
        let address = open_fixture_turn(&mut store, &mut exchange)?;
        exchange.collection = Some(ExchangeCollection::TimedOut);
        exchange.cancellation_requested = true;
        exchange.pause(45);

        {
            store.save_paused_exchange_clock(&exchange, 45)?;
        }
        store.connection().execute_batch({
            "CREATE TEMP TRIGGER forbid_collection_history_rewrite BEFORE UPDATE ON session_event
             WHEN OLD.kind = 'exchange_opened'
             BEGIN SELECT RAISE(ABORT,'collection rewrote history'); END;"
        })?;
        store.save_exchange_collection(&exchange, None, 50)?;
        assert!(
            store
                .save_exchange_collection(&exchange, Some(ExchangeCollection::Settling), 51)
                .is_err()
        );
        let restored = store
            .load_exchange(&exchange.id)?
            .context("retained collection owner")?;
        assert!(restored.collection.is_none());
        assert_eq!(restored.clock, exchange.clock);
        assert!(restored.cancellation_requested);
        assert!(restored.has_turn(&address));
        Ok(())
    }

    #[test]
    fn delegated_attribution_does_not_open_sibling_exchange_content() -> Result<()> {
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
            assert!(store.connection().execute(
                "UPDATE content_chunk SET bytes = x'FF' WHERE stream_id = (
                     SELECT stream_id FROM session_event WHERE exchange_id = ?1 AND kind = 'exchange_opened'
                 )",
                [&sibling.id],
            )? > 0);
            assert!(store.list_exchange(&target.session_id).is_err());
            turn
        };
        let frontier = store
            .latest_exchange_frontier(&target.session_id)?
            .context("latest root exchange")?;
        assert_eq!(frontier.id, sibling.id);
        assert_eq!(frontier.turn_count, 1);
        assert_eq!(frontier.last_turn.as_ref(), Some(&sibling_turn));
        let delegated_agent = { &target.session_id };
        let retained = store
            .load_delegated_exchange_metadata("session", delegated_agent, &target.id)?
            .context("original delegated exchange")?;
        assert_eq!(retained.id, target.id);
        assert!(
            store
                .load_delegated_exchange_metadata("session", "wrong-agent", &target.id,)?
                .is_none()
        );
        Ok(())
    }

    #[test]
    fn live_tool_metadata_preserves_output_and_rolls_back_its_predecessor() -> Result<()> {
        use forge_provider_api::{
            InspectableArguments, ItemEvent, ItemId, ItemStart, ProviderEvent, TextUpdate,
            ToolDescriptor, ToolInputUpdate, ToolItemEvent,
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
            store.save_tool_output_delta_behind(&exchange, &appended)?;
            store.settle_write_behind();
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

        store.connection().execute_batch({
            "CREATE TEMP TRIGGER forbid_tool_metadata_header_rewrite BEFORE UPDATE ON session_event
             WHEN OLD.kind IN ('exchange_opened', 'tool_opened')
             BEGIN SELECT RAISE(ABORT,'tool metadata rewrote exchange header'); END;
             CREATE TEMP TRIGGER reject_tool_metadata_timing BEFORE INSERT ON session_event
             WHEN NEW.kind = 'exchange_clock_changed'
             BEGIN SELECT RAISE(ABORT,'tool metadata timing unavailable'); END;"
        })?;
        let title = update(
            &mut exchange,
            ToolItemEvent::TitleChanged("after".into()),
            50,
        )?;
        let error = store
            .save_tool_metadata(&exchange, &title, None)
            .unwrap_err();
        assert!(format!("{error:#}").contains("tool metadata timing unavailable"));
        exchange.restore_tool_metadata(&title);
        assert_eq!(crate::codec::to_value(&exchange)?, before);
        assert_eq!(exchange.running_tool_label().as_deref(), Some("before"));
        let loaded = store
            .load_exchange(&exchange.id)?
            .context("durable tool predecessor")?;
        assert_eq!(crate::codec::to_value(&loaded)?, durable_before);

        store
            .connection()
            .execute_batch("DROP TRIGGER reject_tool_metadata_timing")?;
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
        assert_eq!(
            retained.metrics.observed_elapsed_ms,
            exchange.metrics.observed_elapsed_ms
        );
        Ok(())
    }

    #[test]
    fn tool_lifecycle_persists_only_its_owner_and_restores_overlapping_timing() -> Result<()> {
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
        let saved_header = |store: &SqliteStore| -> Result<String> {
            Ok(store.connection().query_row(
                {
                    "SELECT details FROM session_event WHERE exchange_id=1 AND kind='exchange_opened'"
                },
                [],
                |row| row.get(0),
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
        let saved_metrics = serde_json::to_value(&exchange.metrics)?;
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
        assert!(error.to_string().contains("committed output prefix"));
        let loaded = store
            .load_provider_exchange("session", &address)?
            .context("owner")?;
        let (_, tool, execution) = loaded
            .tool_history_record(&background.call)
            .context("first tool")?;
        assert!(!execution.is_running_background(tool));
        assert_eq!(serde_json::to_value(&loaded.metrics)?, saved_metrics);
        store.save_tool_output_delta_behind(&exchange, &output.tool_output.context("output")?)?;
        store.save_tool_lifecycle(&exchange, &background)?;
        let loaded = store
            .load_provider_exchange("session", &address)?
            .context("owner")?;
        let turn = loaded.turn[0].id();
        let tool = loaded.tool(turn, &first).context("first tool")?;
        {
            assert!(tool.output.is_empty());
            let page = store.tool_output_page(&exchange.id, turn, first.as_str(), 0, 6)?;
            assert_eq!(page.output, "prefix");
            assert_eq!(page.total_chars, 6);
        }
        assert_eq!(
            serde_json::to_value(&loaded.metrics)?,
            serde_json::to_value(&exchange.metrics)?
        );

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
        store.settle_write_behind();
        assert_eq!(saved_header(&store)?, header);

        let reader = SqliteStore::read_only(root.path())?;
        let loaded = reader
            .load_provider_exchange("session", &address)?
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
        assert_eq!(
            serde_json::to_value(&loaded.metrics)?,
            serde_json::to_value(&exchange.metrics)?
        );

        let remaining: i64 = reader.connection().query_row(
            { "SELECT count(*) FROM exchange WHERE id=1" },
            [],
            |row| row.get(0),
        )?;
        assert_eq!(remaining, 1);
        let loaded = reader
            .load_provider_exchange("session", &address)?
            .context("checkpointed owner")?;
        assert_eq!(
            serde_json::to_value(&loaded.metrics)?,
            serde_json::to_value(&exchange.metrics)?
        );
        Ok(())
    }
}
