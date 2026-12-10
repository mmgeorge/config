//! Read saved exchange facts from the rows owned by that exchange.

use std::{collections::HashMap, path::Path};

use anyhow::{Context, Result};
use forge_provider_api::{InvocationScope, TurnId};
use rusqlite::{Connection, OptionalExtension, params};

use crate::{
    exchange::{
        Exchange, ExchangeClock, ExchangeNode, ExchangeOpening, ExchangeOutcome, ExchangePhase,
        ExchangeState, HistoryDisposition,
    },
    provider::{ThreadOwner, TurnAddress},
    storage::{ExchangeCloseIntent, SqliteStore},
};

use super::super::{
    admission::{read_id, row_id},
    compaction, content, delegation, message,
    state_code::StateCode,
    tool,
    turn::{InterruptionCause, TurnOwner, record},
    usage,
};
use super::{ExchangeOwner, OpeningInput, read, read_opening};

enum SavedNode {
    Message(message::entity::SavedMessageRow),
    Tool(tool::runtime::SavedTool),
    Read(read::SourceRow),
    Steer {
        row_id: i64,
        input_id: String,
        text: String,
        timestamp: i64,
        access_label: Option<String>,
    },
    Compaction(compaction::ExchangeCompaction),
    Report(ExchangeNode),
    Assignment(delegation::ParentReference),
}

impl SqliteStore {
    /// List this session's own saved exchanges in their recorded order.
    pub(in crate::storage) fn list_event_exchanges(&self, session: &str) -> Result<Vec<Exchange>> {
        self.read_snapshot(|| {
            let mut statement = self.connection.prepare_cached(
                "SELECT id FROM exchange WHERE session_id = ?1 AND retracted_at_ms IS NULL
                 ORDER BY opened_at_ms, id",
            )?;
            statement
                .query_map([session], |row| read_id(row, 0))?
                .map(|id| {
                    load(&self.connection, &id?, Some(&self.data_root), true)?
                        .context("saved exchange is missing")
                })
                .collect()
        })
    }

    /// Read one saved exchange and its display data in a consistent snapshot.
    pub(in crate::storage) fn load_event_exchange(&self, id: &str) -> Result<Option<Exchange>> {
        self.read_snapshot(|| load(&self.connection, id, Some(&self.data_root), true))
    }

    /// Read lifecycle and tool facts without opening message bodies.
    pub(in crate::storage) fn load_event_exchange_metadata(
        &self,
        id: &str,
    ) -> Result<Option<Exchange>> {
        self.read_snapshot(|| load(&self.connection, id, Some(&self.data_root), false))
    }

    /// Read a saved exchange and its message bodies.
    pub(crate) fn load_event_exchange_with_message_nodes(
        &self,
        id: &str,
    ) -> Result<Option<Exchange>> {
        self.read_snapshot(|| load(&self.connection, id, Some(&self.data_root), true))
    }

    /// Read the saved exchange opened by the requested input.
    pub(in crate::storage) fn load_event_input_exchange(
        &self,
        session: &str,
        input: &str,
    ) -> Result<Option<Exchange>> {
        self.read_snapshot(|| {
            let id = self
                .connection
                .query_row(
                    "SELECT id FROM exchange
                 WHERE session_id = ?1 AND opening_input_id = ?2
                   AND history_disposition = ?3 AND retracted_at_ms IS NULL
                 ORDER BY opened_at_ms DESC, id DESC LIMIT 1",
                    params![session, input, StateCode(HistoryDisposition::Current)],
                    |row| read_id(row, 0),
                )
                .optional()?;
            let Some(id) = id else { return Ok(None) };
            load(&self.connection, &id, Some(&self.data_root), true)
        })
    }
}

/// Read one local exchange from entity rows inside the caller's snapshot.
pub(in crate::storage) fn load(
    connection: &Connection,
    id: &str,
    history_root: Option<&Path>,
    read_messages: bool,
) -> Result<Option<Exchange>> {
    // Read the opening and close together under the caller's snapshot.
    let Some(opening) = read_opening(connection, id)? else {
        return Ok(None);
    };
    let exchange_id = row_id(id)?;
    let row = connection.query_row(
        "SELECT closed_at_ms, observed_elapsed_ms, baseline_checkpoint_id, closing_checkpoint_id,
                check_owner, close_cause, close_intent_json, close_diagnostic, history_disposition,
                question_elicitation_json, check_setup
         FROM exchange WHERE id = ?1 AND retracted_at_ms IS NULL",
        [exchange_id],
        |row| Ok((
            row.get::<_, Option<i64>>(0)?,
            row.get::<_, u64>(1)?,
            row.get::<_, Option<String>>(2)?,
            row.get::<_, Option<String>>(3)?,
            row.get::<_, Option<String>>(4)?,
            row.get::<_, Option<String>>(5)?,
            row.get::<_, Option<String>>(6)?,
            row.get::<_, Option<String>>(7)?,
            row.get::<_, StateCode<HistoryDisposition>>(8)?.0,
            row.get::<_, Option<String>>(9)?,
            crate::storage::SqliteStore::read_check_setup(row, 10)?,
        )),
    ).optional()?;
    let Some((
        closed_at,
        elapsed,
        baseline,
        checkpoint,
        check_owner,
        cause,
        intent,
        diagnostic,
        disposition,
        elicitation,
        check_setup,
    )) = row
    else {
        return Ok(None);
    };
    let introduction = match opening.input {
        OpeningInput::UserText => ExchangeOpening::user_text(opening.prompt.clone()),
        OpeningInput::Generated { content } => ExchangeOpening::User { content },
        OpeningInput::TaskStarted { start } => ExchangeOpening::TaskStarted { start },
        OpeningInput::TaskContinuation { reason } => ExchangeOpening::TaskContinuation { reason },
    };
    let mut exchange = Exchange::retained_root(
        id.to_owned(),
        opening.session_id,
        u64::try_from(exchange_id)?,
        opening.prompt,
        introduction,
        if opening.state == ExchangeState::Queued {
            ExchangeState::Queued
        } else {
            ExchangeState::Running
        },
        opening.created_at_ms,
    )?;
    exchange.input_message_id = opening.input_id;
    exchange.approval_mode = opening.approval_mode;
    exchange.opening_access_label = opening.access_label;
    exchange.checkpoint_before = baseline;
    exchange.checkpoint_after = checkpoint;
    exchange.check_owner = check_owner;
    exchange.check_setup = check_setup;
    exchange.finalization_error = diagnostic;

    // Materialize display items under their saved turns. This does not resume execution.
    let turns = restore_turns(connection, &mut exchange, exchange_id)?;
    restore_nodes(
        connection,
        &mut exchange,
        exchange_id,
        &turns,
        read_messages,
    )?;
    if read_messages {
        exchange.tool_timeout = tool::timeout::read_for_exchange(connection, exchange_id)?;
        exchange.approval_resolution =
            super::wait::read_approval_decisions(connection, exchange_id)?;
    }
    if let Some(root) = history_root {
        super::host_effect::restore(connection, root, &mut exchange)?;
    }
    exchange.metrics = usage::ledger(connection, &exchange.session_id, id)?;
    if closed_at.is_some() {
        exchange.metrics.saved_model_active_ms = connection
            .query_row(
                "SELECT estimated_model_active_ms FROM exchange_summary WHERE exchange_id = ?1",
                [exchange_id],
                |row| row.get(0),
            )
            .optional()?
            .unwrap_or_default();
    }
    exchange.metrics.observed_elapsed_ms = elapsed;
    exchange.restore_turn_usage();
    let owner = ExchangeOwner {
        session_id: &exchange.session_id,
        exchange_id: id,
    };
    exchange.checklist = super::super::checklist::visible(connection, owner)?;
    let elicitation = elicitation
        .as_deref()
        .map(serde_json::from_str)
        .transpose()?;
    let waiting =
        elicitation.is_some() || closed_at.is_none() && has_required_question(connection, owner)?;

    // Publish only the timing the previous owner committed. Offline time does not accrue.
    exchange.clock = ExchangeClock::Paused {
        elapsed_ms: elapsed,
    };
    exchange.cancellation_requested = cause.as_deref() == Some("stopped");
    exchange.set_elicitation(elicitation);
    exchange.set_awaiting_input(waiting);
    if let Some(closed_at) = closed_at {
        exchange
            .phase
            .complete(ExchangeOutcome::try_from(opening.state)?, closed_at);
        exchange.set_disposition(disposition)?;
    } else if let Some(intent) = intent {
        let intent: ExchangeCloseIntent = serde_json::from_str(&intent)?;
        exchange.phase = ExchangePhase::Finalizing(intent.outcome);
    }
    Ok(Some(exchange))
}

fn restore_turns(
    connection: &Connection,
    exchange: &mut Exchange,
    exchange_id: i64,
) -> Result<HashMap<i64, usize>> {
    let mut statement = connection.prepare_cached(
        "SELECT id, started_at_ms, access_label, resolved_model_json, diagnostics_json,
                estimated_model_active_ms
         FROM turn WHERE exchange_id = ?1 AND started_at_ms IS NOT NULL ORDER BY id",
    )?;
    let rows = statement.query_map([exchange_id], |row| {
        Ok((
            row.get::<_, i64>(0)?,
            row.get::<_, i64>(1)?,
            row.get::<_, Option<String>>(2)?,
            row.get::<_, Option<String>>(3)?,
            row.get::<_, String>(4)?,
            row.get::<_, u64>(5)?,
        ))
    })?;
    let thread_id = ThreadOwner::root(exchange.session_id.as_str()).thread_id();
    let mut turns = HashMap::new();
    for row in rows {
        let (row_id, started_at, access, model, diagnostics, model_active_ms) = row?;
        let local_id = row_id.to_string();
        let owner = TurnOwner {
            session_id: &exchange.session_id,
            exchange_id: &exchange.id,
            turn_id: &local_id,
        };
        let finish = record::retained_finish(connection, owner)?;
        let reports = usage::reports(connection, owner)?;
        let turn_id = TurnId::new(local_id)?;
        let address = TurnAddress {
            scope: InvocationScope {
                thread_id: thread_id.clone(),
                exchange_id: exchange.id.as_str().into(),
                turn_id: turn_id.clone(),
            },
            thread_id: thread_id.clone(),
            turn_id,
        };
        turns.insert(row_id, exchange.turn.len());
        exchange.start_turn(address.clone(), started_at)?;
        let turn = exchange.turn_mut(&address)?;
        turn.estimated_model_active_ms = model_active_ms;
        turn.record_access_label(access.as_deref());
        turn.restore_metadata_history(
            model.as_deref().map(serde_json::from_str).transpose()?,
            serde_json::from_str(&diagnostics)?,
        );
        for report in reports {
            turn.project_usage_report(report);
        }
        if let Some((finished_at, finish)) = finish {
            let unrecorded =
                finish.cause == Some(InterruptionCause::Stopped) && finish.checkpoint_id.is_none();
            turn.restore_retained_finish(
                finish.outcome,
                finished_at,
                finish.reported_duration_ms,
                finish.checkpoint_id,
            )?;
            exchange.stop_unrecorded_provider_work = unrecorded;
        }
    }
    Ok(turns)
}

fn restore_nodes(
    connection: &Connection,
    exchange: &mut Exchange,
    exchange_id: i64,
    turns: &HashMap<i64, usize>,
    read_messages: bool,
) -> Result<()> {
    let owner = ExchangeOwner {
        session_id: &exchange.session_id,
        exchange_id: &exchange.id,
    };
    let mut nodes = Vec::new();
    if read_messages {
        nodes.extend(
            message::entity::read_exchange(connection, exchange_id)?
                .into_iter()
                .map(|row| {
                    (
                        (row.message.opened_at_ms(), 0, row.id),
                        SavedNode::Message(row),
                    )
                }),
        );
        nodes.extend(
            read::visible_rows(connection, owner)?
                .into_iter()
                .map(|row| {
                    let kind = if row.is_skill() { 3 } else { 2 };
                    ((row.display_at_ms, kind, row.id), SavedNode::Read(row))
                }),
        );
        nodes.extend(saved_steering(connection, exchange_id)?);
    }
    nodes.extend(
        tool::runtime::saved_for_exchange(connection, exchange_id, read_messages)?
            .into_iter()
            .map(|row| ((row.display_at_ms, 1, row.id), SavedNode::Tool(row))),
    );
    nodes.extend(
        compaction::saved_exchange_compactions(connection, owner)?
            .into_iter()
            .map(|row| ((row.occurred_at_ms, 5, row.id), SavedNode::Compaction(row))),
    );
    if let Some((timestamp, report)) = super::report::visible(connection, owner)? {
        nodes.push(((timestamp, 6, 0), SavedNode::Report(report)));
    }
    nodes.extend(
        delegation::parent_references(connection, owner, read_messages)?
            .into_iter()
            .map(|row| {
                (
                    (row.display_at_ms, 7, row.row_id),
                    SavedNode::Assignment(row),
                )
            }),
    );
    nodes.sort_by_key(|(position, _)| *position);
    let replaced = nodes
        .iter()
        .filter_map(|(_, node)| match node {
            SavedNode::Message(row) if row.response_replaced => Some(row.turn_id),
            _ => None,
        })
        .max();
    if let Some(replaced) = replaced {
        exchange.retire_responses_through(turn_index(turns, replaced)?);
    }
    for (_, node) in nodes {
        match node {
            SavedNode::Message(row) => {
                exchange.restore_saved_message(turn_index(turns, row.turn_id)?, row.message)?
            }
            SavedNode::Tool(row) => {
                let Some(snapshot) = row.snapshot else {
                    continue;
                };
                exchange.restore_saved_tool(
                    turn_index(turns, row.turn_id)?,
                    &row.item_id,
                    snapshot.tool,
                    snapshot.execution,
                )?;
            }
            SavedNode::Read(row) => {
                let turn = &exchange.turn[turn_index(turns, row.turn_id)?];
                exchange.append_content_node(row.into_node(turn.id()));
            }
            SavedNode::Steer {
                row_id,
                input_id,
                text,
                timestamp,
                access_label,
            } => {
                exchange.restore_retained_steering(
                    row_id,
                    input_id,
                    text,
                    crate::exchange::InputConsumption::Consumed,
                    timestamp,
                    access_label,
                );
            }
            SavedNode::Compaction(row) => {
                let mut compaction = row.compaction;
                if read_messages && let Some(summary) = row.summary {
                    let text = if summary.end_byte == 0 {
                        String::new()
                    } else {
                        String::from_utf8(
                            content::read_bytes(
                                connection,
                                &summary.stream_id,
                                0,
                                summary.end_byte,
                            )?
                            .content,
                        )?
                    };
                    compaction.result.summary_content = Some(text);
                }
                exchange.observe_compaction(compaction, row.occurred_at_ms);
            }
            SavedNode::Report(report) => exchange.append_content_node(report),
            SavedNode::Assignment(assignment) => assignment.restore(connection, exchange)?,
        }
    }
    Ok(())
}

type OrderedSavedNode = ((i64, i32, i64), SavedNode);

fn saved_steering(connection: &Connection, exchange_id: i64) -> Result<Vec<OrderedSavedNode>> {
    let mut statement = connection.prepare_cached(
        "SELECT steer.id, steer.input_id, steer.display_at_ms, prompt.authored_stream_id,
                prompt.authored_text_end_byte, turn.access_label
         FROM steer JOIN prompt ON prompt.id = steer.prompt_id JOIN turn ON turn.id = steer.turn_id
         WHERE steer.exchange_id = ?1
         ORDER BY steer.display_at_ms, steer.id",
    )?;
    let mut rows = statement.query([exchange_id])?;
    let mut nodes = Vec::new();
    while let Some(row) = rows.next()? {
        let row_id = row.get(0)?;
        let input_id = row.get(1)?;
        let timestamp = row.get(2)?;
        let stream: String = row.get(3)?;
        let text_end: usize = row.get(4)?;
        let text = if text_end == 0 {
            String::new()
        } else {
            String::from_utf8(content::read_bytes(connection, &stream, 0, text_end)?.content)?
        };
        nodes.push((
            (timestamp, 4, row_id),
            SavedNode::Steer {
                row_id,
                input_id,
                text,
                timestamp,
                access_label: row.get(5)?,
            },
        ));
    }
    Ok(nodes)
}

fn turn_index(turns: &HashMap<i64, usize>, id: i64) -> Result<usize> {
    turns
        .get(&id)
        .copied()
        .context("saved display row has no started turn")
}

/// Check the currently saved required questions under this exact exchange.
pub(in crate::storage::event_store) fn has_required_question(
    connection: &Connection,
    owner: ExchangeOwner<'_>,
) -> Result<bool> {
    Ok(connection.query_row(
        "SELECT EXISTS(SELECT 1 FROM question
         WHERE exchange_id = ?1 AND requirement = 1 AND state = 0)",
        [row_id(owner.exchange_id)?],
        |row| row.get(0),
    )?)
}
