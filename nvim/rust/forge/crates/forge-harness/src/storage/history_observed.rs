//! Native observation history belongs to the delegating exchange. Saved identities grant no authority.
use crate::agent::{ObservedAgent, ObservedAgentState, summary::ChildSummary};
use crate::error::{Context, Result, ensure};
use crate::exchange::{Exchange, ExchangeOpening, ExchangeOutcome, ExchangeState};
use crate::provider::ScopeOwner;
use forge_harness_storage::{identity::row_id, state_code::StateCode};
use forge_provider_api::{ProviderEvent, TurnAddress, agent::AgentOutcome, turn::TurnOutcome};
use rusqlite::{Connection, params};

/// One native child boundary and its corresponding local history addresses.
pub(crate) struct ChildObservation<'a> {
    pub agent: &'a ObservedAgent,
    pub event: Option<&'a ProviderEvent>,
    pub change: Option<&'a crate::exchange::ExchangeChange>,
    pub native: Option<&'a forge_provider_api::TurnId>,
    pub parent: Option<&'a str>,
    pub origin: i64,
    pub local_turn: Option<i64>,
    pub summary: &'a ChildSummary,
    pub late: bool,
}

fn offline(state: &str) -> &'static str {
    match state {
        "completed" => "completed",
        "failed" => "failed",
        "interrupted" | "cancelled" => "interrupted",
        "closed" => "closed",
        _ => "incomplete",
    }
}

/// Read compact headers only when expanding the Agents section.
pub(crate) fn observed_summaries(
    connection: &Connection,
    exchange: i64,
) -> Result<Vec<ChildSummary>> {
    let mut statement = connection.prepare_cached(
        "SELECT id, coalesce(nickname, definition, native_id), model_id, reasoning_effort,
                state, started_at_ms, finished_at_ms, failure_json, tool_count, tool_success_count,
                tool_denial_count, tool_duration_ms, input_tokens, cached_input_tokens, output_tokens,
                file_changed_count FROM agent WHERE exchange_id = ?1 ORDER BY started_at_ms, id")?;
    let mut rows = statement.query([exchange])?;
    let mut children = Vec::new();
    while let Some(row) = rows.next()? {
        let state = match offline(&row.get::<_, String>(4)?) {
            "completed" => ObservedAgentState::Finished(AgentOutcome::Completed),
            "closed" => ObservedAgentState::Finished(AgentOutcome::Closed),
            "interrupted" => ObservedAgentState::Finished(AgentOutcome::Interrupted),
            "failed" => serde_json::from_str(&row.get::<_, String>(7)?)?,
            _ => ObservedAgentState::NotObserved,
        };
        let model: Option<String> = row.get(2)?;
        let effort: Option<String> = row.get(3)?;
        children.push(ChildSummary {
            key: row.get(0)?,
            name: row.get(1)?,
            state,
            has_plan_edits: false,
            model: model.map(|name| match effort {
                Some(level) => format!("{name} {level}"),
                None => name,
            }),
            started: row.get(5)?,
            finished: row.get(6)?,
            totals: forge_exchange::agent::AgentTotals {
                agent_tool_count: row.get(8)?,
                agent_tool_success_count: row.get(9)?,
                agent_tool_denial_count: row.get(10)?,
                agent_tool_duration_ms: row.get(11)?,
                agent_token_input_count: row.get(12)?,
                agent_token_cached_input_count: row.get(13)?,
                agent_token_output_count: row.get(14)?,
                agent_file_changed_count: row.get(15)?,
                ..Default::default()
            },
        });
    }
    Ok(children)
}

impl super::SqliteStore {
    pub(crate) fn observed_destinations(
        &self,
        session: &str,
    ) -> Result<Vec<crate::broker::ObservedTimeline>> {
        let inherited =
            forge_harness_storage::fork_lineage::inherited_exchange_ids(&self.connection, session)?;
        let mut statement = self.connection.prepare_cached(
            "WITH visible(id) AS (
                 SELECT id FROM exchange WHERE session_id = ?1 AND history_disposition = 0 AND retracted_at_ms IS NULL
                 UNION ALL SELECT value FROM json_each(?2)
             )
             SELECT a.id, a.exchange_id, a.started_at_ms, coalesce(a.nickname, a.definition, a.native_id), a.state
             FROM visible v JOIN agent a ON a.exchange_id = v.id ORDER BY a.started_at_ms, a.exchange_id, a.id")?;
        let mut rows = statement.query(params![session, serde_json::to_string(&inherited)?])?;
        let mut destinations = Vec::new();
        while let Some(row) = rows.next()? {
            destinations.push(crate::broker::ObservedTimeline {
                id: row.get(0)?,
                parent_exchange: forge_harness_storage::identity::read_id(row, 1)?,
                created_at_ms: row.get(2)?,
                nickname: row.get(3)?,
                state: offline(&row.get::<_, String>(4)?),
            });
        }
        Ok(destinations)
    }

    /// Commit a lifecycle or item boundary. Stream deltas stay resident.
    pub(crate) fn save_observed_child(
        &mut self,
        observation: ChildObservation<'_>,
    ) -> Result<Option<i64>> {
        let ChildObservation {
            agent,
            event,
            change,
            native,
            parent,
            origin,
            local_turn,
            summary,
            late,
        } = observation;
        let scope = agent.parent_scope();
        let owner = scope.owner();
        let session = owner.session_id().to_string();
        let exchange = row_id(scope.exchange_id.as_str())?;
        let description = agent.description();
        let state = match summary.state {
            ObservedAgentState::Finished(AgentOutcome::Completed) => "completed",
            ObservedAgentState::Finished(AgentOutcome::Failed(_)) => "failed",
            ObservedAgentState::Finished(AgentOutcome::Interrupted) => "interrupted",
            ObservedAgentState::Finished(AgentOutcome::Closed) => "closed",
            ObservedAgentState::Active(_) => "active",
            ObservedAgentState::NotObserved => "incomplete",
        };
        let totals = &summary.totals;
        let writer = self.connection.writer(&self.data_root)?;
        let written = writer.commit_borrowed(super::writer::WriteScope::Session(session.clone()), |tx| {
            tx.execute(
                "INSERT INTO agent(exchange_id,id,parent_id,origin_turn_id,invocation_key,native_id,
                   native_thread_id,identity_json,ancillary_json,nickname,definition,task,model_id,reasoning_effort,
                   state,started_at_ms,finished_at_ms,failure_json,tool_count,tool_success_count,tool_denial_count,
                   tool_duration_ms,input_tokens,cached_input_tokens,output_tokens,file_changed_count)
                 VALUES (?1,?2,?3,?4,?5,?6,?7,?8,?9,?10,?11,?12,?13,?14,?15,?16,?17,?18,?19,?20,?21,?22,?23,?24,?25,?26)
                 ON CONFLICT(exchange_id,id) DO UPDATE SET
                    native_thread_id=excluded.native_thread_id,identity_json=excluded.identity_json,
                    ancillary_json=excluded.ancillary_json,nickname=excluded.nickname,definition=excluded.definition,
                    task=excluded.task,model_id=excluded.model_id,reasoning_effort=excluded.reasoning_effort,
                    state=excluded.state,finished_at_ms=excluded.finished_at_ms,failure_json=excluded.failure_json,
                    tool_count=excluded.tool_count,tool_success_count=excluded.tool_success_count,
                    tool_denial_count=excluded.tool_denial_count,tool_duration_ms=excluded.tool_duration_ms,
                    input_tokens=excluded.input_tokens,cached_input_tokens=excluded.cached_input_tokens,
                    output_tokens=excluded.output_tokens,file_changed_count=excluded.file_changed_count",
                params![exchange,summary.key,parent,origin,serde_json::to_string(agent.key().binding_id())?,
                    agent.key().agent_id().as_str(),agent.thread_id().map(|id|id.as_str()),serde_json::to_string(&agent.head)?,
                    (!agent.pending_file_changes().is_empty()).then(|| serde_json::to_string(agent.history.as_ref())).transpose()?,
                    description.nickname,description.definition,description.task,
                    description.model,description.reasoning_effort,state,summary.started,summary.finished,
                    (state=="failed").then(||serde_json::to_string(&summary.state)).transpose()?,
                    totals.agent_tool_count,totals.agent_tool_success_count,totals.agent_tool_denial_count,
                    totals.agent_tool_duration_ms,totals.agent_token_input_count,totals.agent_token_cached_input_count,
                    totals.agent_token_output_count,totals.agent_file_changed_count])?;
            if late {
                refresh_settled_parent(tx, exchange, agent.has_plan_edits())?;
            }
            let Some(native) = native else { return Ok(None) };
            let Some(record) = agent.observed_turn(native) else { return Ok(None) };
            let turn = &record.turn[0];
            let local = match local_turn {
                Some(key) => key,
                None => {
                    let admitted = tx.execute("INSERT INTO turn(exchange_id, agent_id, native_turn_id, agent_address_json,
                        provider, model_id, reasoning_effort, state, requested_at_ms, started_at_ms)
                        SELECT ?1, ?2, ?3, ?4, provider, ?5, ?6, 1, ?7, ?7 FROM turn
                        WHERE id=?8 AND exchange_id=?1 AND agent_id IS NULL",
                        params![exchange,summary.key,native.as_str(),serde_json::to_string(turn.provider())?,
                            description.model,description.reasoning_effort,turn.started_at_ms(),origin])?;
                    forge_harness_storage::ensure!(admitted == 1, "native child turn has no root invocation");
                    tx.last_insert_rowid()
                }
            };
            if let Some(ProviderEvent::Item { item_id, .. }) = event {
                if let Some(message) = turn.provider_message(item_id) {
                    let finished = (message.state()!=forge_exchange::turn::MessageState::Streaming).then(||agent.updated_at_ms());
                    tx.execute("INSERT INTO exchange_text(exchange_id,turn_id,item_id,native_item_id,display_at_ms,
                        content_json,pending_check_ids_json,state,finished_at_ms,stream_id,body,text_end_byte,kind)
                        VALUES (?1,?2,?3,?4,?5,?6,?7,?8,?9,?10,?11,?12,?13)
                        ON CONFLICT(turn_id,item_id) DO UPDATE SET content_json=excluded.content_json,kind=excluded.kind,
                        pending_check_ids_json=excluded.pending_check_ids_json,state=excluded.state,
                        finished_at_ms=excluded.finished_at_ms,body=excluded.body,text_end_byte=excluded.text_end_byte",
                        params![exchange,local,message.id(),item_id.as_str(),message.opened_at_ms(),
                            serde_json::to_string(&message.content)?,serde_json::to_string(&message.pending_check_results)?,
                            StateCode(message.state()),finished,format!("agent:{local}:{}",message.id()),message.text(),message.text().len(),
                            forge_harness_storage::message::entity::display_kind(message, false)])?;
                }
                if let (Some(tool),Some(execution)) = (record.tool(turn.id(),item_id),record.tool_execution(turn.id(),item_id.as_str())) {
                    use forge_harness_storage::tool::{ToolOwner,runtime::{Snapshot,retain_final_details}};
                    let local_id = local.to_string();
                    let address = ToolOwner { display:super::event_store::tool::DISPLAY,
                        turn:forge_harness_storage::turn::TurnOwner { session_id:&session, exchange_id:scope.exchange_id.as_str(),turn_id:&local_id },
                        item_id:item_id.as_str() };
                    let kind = match tool.kind.as_str() {
                        "command"=>crate::turn::ToolKind::CommandExecution,
                        "file_change"=>crate::turn::ToolKind::FileChange,
                        _=>crate::turn::ToolKind::ToolCall,
                    };
                    tx.execute("INSERT INTO tool_call(session_id,exchange_id,turn_id,item_id,display_at_ms,kind,title,
                          started_at_ms,completed_at_ms,execution_json,native_outcome_json,completed_active_ms,
                          outcome,outcome_diagnostic,duration_ms,started_active_ms,background)
                          VALUES (?1,?2,?3,?4,?5,?6,?7,?8,?9,?10,?11,?12,?13,?14,?15,?16,?17)
                          ON CONFLICT(turn_id,item_id) DO UPDATE SET title=excluded.title,completed_at_ms=excluded.completed_at_ms,
                          execution_json=excluded.execution_json,native_outcome_json=excluded.native_outcome_json,
                          completed_active_ms=excluded.completed_active_ms,outcome=excluded.outcome,
                          outcome_diagnostic=excluded.outcome_diagnostic,duration_ms=excluded.duration_ms,
                          started_active_ms=excluded.started_active_ms,background=excluded.background",
                          params![session,exchange,local,item_id.as_str(),tool.started_at_ms.unwrap_or(agent.updated_at_ms()),StateCode(kind),
                          tool.title,tool.started_at_ms,tool.completed_at_ms,forge_protocol::codec::to_string(&Snapshot::new(tool,execution))?,
                          execution.outcome.as_ref().map(forge_protocol::codec::to_string).transpose()?,tool.completed_active_ms,
                          execution.outcome.as_ref().map(forge_harness_storage::tool::stored_outcome).map(StateCode),
                          execution.outcome.as_ref().and_then(super::event_store::tool::DISPLAY.outcome),
                          tool.elapsed_ms(record.tool_clock().instant(agent.updated_at_ms())),tool.started_active_ms,
                          execution.is_running_background(tool)])?;
                    retain_final_details(tx,address,tool,execution,agent.updated_at_ms())?;
                }
            }
            if event.is_none() || !record.host_file_changes.is_empty() || !record.approval_resolution.is_empty() {
                tx.execute("UPDATE turn SET agent_effects_json=?2 WHERE id=?1 AND agent_id=?3",
                    params![local,serde_json::to_string(&(&record.approval_resolution,&record.host_file_changes))?,summary.key])?;
            }
            if let Some(crate::exchange::ExchangeChange::Terminal(terminal)) = change {
                let local_id = local.to_string();
                let owner = forge_harness_storage::turn::TurnOwner {
                    session_id: &session, exchange_id: scope.exchange_id.as_str(), turn_id: &local_id,
                };
                let completed_at = terminal.turn.completed.result().completed_at_ms();
                for edit in terminal.turn.streaming_messages() {
                    forge_harness_storage::message::MessageOwner { turn: owner, item_id: &edit.id }
                        .finish_entity(tx, completed_at, edit)?;
                }
                for edit in &terminal.tool_finishes {
                    forge_harness_storage::tool::ToolOwner {
                        display: super::event_store::tool::DISPLAY, turn: owner, item_id: edit.call.item_id.as_str(),
                    }.finish_turn(tx, completed_at, edit)?;
                }
            }
            if let Some(completion) = turn.completed() && matches!(event, Some(ProviderEvent::Turn{..})) {
                forge_harness_storage::usage::commit_child_usage(tx,exchange,local,&summary.key,record)?;
                let state = match completion.result().outcome() {
                    TurnOutcome::Completed{..}=>2,TurnOutcome::Failed{..}=>3,TurnOutcome::Interrupted=>4,
                };
                tx.execute("UPDATE turn SET state=?2,finished_at_ms=?3,agent_completion_json=?4 WHERE id=?1 AND agent_id=?5",
                    params![local,state,turn.completed_at_ms(),serde_json::to_string(completion)?,summary.key])?;
            }
            Ok(Some(local))
        })?;
        Ok(written)
    }

    /// Resolve the selected owner and all its scoped rows in one read snapshot.
    pub(crate) fn observed_child(
        &self,
        viewer: &str,
        key: &str,
        exchange: &str,
    ) -> Result<ObservedAgent> {
        let tx = self.connection.unchecked_transaction()?;
        let id = row_id(exchange)?;
        let (visible,identity,ancillary):(bool,String,String) = tx.query_row(
            "SELECT e.session_id=?3 AND e.history_disposition=0 AND e.retracted_at_ms IS NULL,
             a.identity_json,coalesce(a.ancillary_json,'{}') FROM agent a JOIN exchange e ON e.id=a.exchange_id
             WHERE a.exchange_id=?1 AND a.id=?2",params![id,key,viewer],|r|Ok((r.get(0)?,r.get(1)?,r.get(2)?)))?;
        ensure!(
            visible
                || forge_harness_storage::fork_lineage::inherited_exchange_ids(&tx, viewer)?
                    .contains(&id),
            "native child is outside the selected history"
        );
        let head: crate::agent::observed::ObservedAgentHead = serde_json::from_str(&identity)?;
        ensure!(head.storage_id() == key, "native child changed identity");
        let mut records = Vec::new();
        let mut positions = std::collections::HashMap::new();
        let mut finishes = Vec::new();
        {
            let mut statement=tx.prepare_cached("SELECT id,agent_address_json,started_at_ms,agent_completion_json,agent_effects_json
                FROM turn WHERE exchange_id=?1 AND agent_id=?2 ORDER BY id")?;
            let mut rows = statement.query(params![id, key])?;
            while let Some(row) = rows.next()? {
                let address: TurnAddress = serde_json::from_str(&row.get::<_, String>(1)?)?;
                let owner = address.scope.owner();
                let started = row.get(2)?;
                let name = head.exchange_id(&address.turn_id);
                let mut record = Exchange::retained_root(
                    name.clone(),
                    owner.session_id().to_string(),
                    u64::try_from(records.len())? + 1,
                    String::new(),
                    ExchangeOpening::NativeAgent,
                    ExchangeState::Running,
                    started,
                )?;
                record.agent_id = owner.agent_id().to_string();
                record.turn.push(forge_exchange::turn::Turn::new(
                    format!("{name}:turn:1"),
                    address,
                    started,
                ));
                record.index_turns();
                positions.insert(row.get::<_, i64>(0)?, records.len());
                finishes.push((
                    row.get::<_, Option<String>>(3)?,
                    row.get::<_, Option<String>>(4)?,
                ));
                records.push(record);
            }
        }
        let messages = forge_harness_storage::message::entity::read_scope(&tx, id, Some(key))?;
        let tools =
            forge_harness_storage::tool::runtime::saved_for_scope(&tx, id, true, Some(key))?;
        tx.commit()?;
        let mut items = Vec::new();
        for row in messages {
            items.push((
                row.message.opened_at_ms(),
                0,
                row.id,
                row.turn_id,
                Some(row.message),
                None,
            ));
        }
        for row in tools {
            items.push((row.display_at_ms, 1, row.id, row.turn_id, None, Some(row)));
        }
        items.sort_by_key(|item| (item.0, item.1, item.2));
        for (_, _, _, turn, message, tool) in items {
            let record = &mut records[*positions.get(&turn).context("unowned child item")?];
            if let Some(message) = message {
                record.restore_saved_message(0, message)?;
            }
            if let Some(tool) = tool
                && let Some(snapshot) = tool.snapshot
            {
                record.restore_saved_tool(0, &tool.item_id, snapshot.tool, snapshot.execution)?;
            }
        }
        for (record, (finish, effects)) in records.iter_mut().zip(finishes) {
            if let Some(json) = effects {
                let (approvals, files): (
                    Vec<forge_exchange::approval::PermissionApprovalEvent>,
                    Vec<forge_exchange::HostFileChange>,
                ) = serde_json::from_str(&json)?;
                for event in approvals {
                    record.retain_approval_terminal(&event)?;
                }
                for file in files {
                    record.record_host_file_change(&file)?;
                }
            }
            let Some(json) = finish else { continue };
            let completed: forge_provider_api::CompletedTurn = serde_json::from_str(&json)?;
            let outcome = match completed.result().outcome() {
                TurnOutcome::Completed { .. } => ExchangeOutcome::Complete,
                TurnOutcome::Failed { .. } => ExchangeOutcome::Failed,
                TurnOutcome::Interrupted => ExchangeOutcome::Interrupted,
            };
            let at = completed.result().completed_at_ms();
            let address = record.turn[0].provider().clone();
            let event = ProviderEvent::Turn {
                thread_id: address.thread_id,
                turn_id: address.turn_id,
                event: forge_provider_api::TurnEvent::Completed(completed),
            };
            record.observe_provider_evidence(&address.scope.into(), &event, at, Vec::new())?;
            record.finish(outcome, at)?;
        }
        let mut agent =
            ObservedAgent::from_parts(head, records, serde_json::from_str(&ancillary)?)?;
        ensure!(
            agent.parent_scope().exchange_id.as_str() == exchange,
            "native child crossed its original invocation"
        );
        agent.retire();
        Ok(agent)
    }
}

pub(crate) fn turn_id(event: &ProviderEvent) -> Option<&forge_provider_api::TurnId> {
    match event {
        ProviderEvent::Turn { turn_id, .. } | ProviderEvent::Item { turn_id, .. } => Some(turn_id),
        _ => None,
    }
}

fn refresh_settled_parent(
    connection: &Connection,
    exchange: i64,
    has_plan_edits: bool,
) -> Result<()> {
    let children = observed_summaries(connection, exchange)?;
    let (totals, _, closed, incomplete) = crate::agent::summary::aggregate(&children);
    connection.execute(
        "UPDATE exchange_summary SET
             agent_completed_count = ?2, agent_failed_count = ?3, agent_cancelled_count = ?4,
             agent_interrupted_count = ?5, agent_elapsed_ms = ?6, agent_tool_count = ?7,
             agent_tool_success_count = ?8, agent_tool_denial_count = ?9, agent_tool_duration_ms = ?10,
             agent_token_input_count = ?11, agent_token_cached_input_count = ?12,
             agent_token_output_count = ?13, agent_file_changed_count = ?14,
             agent_closed_count = ?15, agent_incomplete_count = ?16,
             agent_revision = agent_revision + 1, has_plan_edits = has_plan_edits OR ?17
         WHERE exchange_id = ?1 AND EXISTS (
             SELECT 1 FROM exchange WHERE id = ?1 AND closed_at_ms IS NOT NULL AND state IN (3, 4, 5)
         )",
        params![exchange, totals.agent_completed_count, totals.agent_failed_count,
            totals.agent_cancelled_count, totals.agent_interrupted_count, totals.agent_elapsed_ms,
            totals.agent_tool_count, totals.agent_tool_success_count, totals.agent_tool_denial_count,
            totals.agent_tool_duration_ms, totals.agent_token_input_count,
            totals.agent_token_cached_input_count, totals.agent_token_output_count,
            totals.agent_file_changed_count, closed, incomplete, has_plan_edits],
    )?;
    Ok(())
}
