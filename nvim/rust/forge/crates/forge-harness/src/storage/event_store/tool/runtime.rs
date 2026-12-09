use anyhow::{Context, Result, bail, ensure};
use forge_provider_api::{ItemEvent, ItemId, ToolOutcome};
use rusqlite::{Connection, OptionalExtension, params};
use serde::{Deserialize, Serialize, Serializer};

use crate::{
    exchange::{
        ChecklistAttribution, CommittedBackgroundTool, Exchange, ToolClock, ToolLifecycleUpdate,
        ToolOutputAppend, ToolOutputReplacement,
    },
    provider::ScopeOwner,
    storage::{
        SqliteStore,
        tool_output::{
            SettledToolAppend, SettledToolReplacement, SettledToolUpdate, ToolOutputPage,
        },
        writer::{HistoryTransaction, WriteScope},
    },
    turn::{
        ToolAddress, ToolCall, ToolExecution, ToolInstant, ToolKind, ToolMetadataChange,
        ToolOutputText,
    },
};

use super::super::{
    activity::StreamRange, admission::row_id, content, exchange::ExchangeOwner,
    pending_messages::PendingInbox, turn::TurnOwner,
};
use super::{ToolFinish, ToolOpening, ToolOwner, descriptor_shell, entity};

/// Retain execution facts needed to validate native callbacks after a turn ends.
#[derive(Clone, Deserialize, Serialize)]
pub(in crate::storage) struct Snapshot {
    #[serde(serialize_with = "serialize_tool_metadata")]
    pub(in crate::storage) tool: ToolCall,
    #[serde(serialize_with = "serialize_execution_metadata")]
    pub(in crate::storage) execution: ToolExecution,
}

/// One saved tool and its bounded output reference under the original exchange.
pub(in crate::storage::event_store) struct SavedTool {
    /// Stable tool row used to order activity with equal display timestamps.
    pub(in crate::storage::event_store) id: i64,
    /// The local turn row that owns this tool.
    pub(in crate::storage::event_store) turn_id: i64,
    /// Native item identity within the owning turn.
    pub(in crate::storage::event_store) item_id: ItemId,
    /// Position timestamp captured at admission.
    pub(in crate::storage::event_store) display_at_ms: i64,
    /// Most recent committed native execution facts.
    pub(in crate::storage::event_store) snapshot: Option<Snapshot>,
    /// The committed output reference without opening its text.
    pub(in crate::storage::event_store) output: Option<StreamRange>,
}

fn serialize_tool_metadata<S: Serializer>(
    tool: &ToolCall,
    serializer: S,
) -> std::result::Result<S::Ok, S::Error> {
    let mut metadata = tool.clone();
    metadata.change = Default::default();
    metadata.serialize(serializer)
}

fn serialize_execution_metadata<S: Serializer>(
    execution: &ToolExecution,
    serializer: S,
) -> std::result::Result<S::Ok, S::Error> {
    let mut metadata = execution.clone();
    metadata.input = ToolOutputText::default();
    metadata.serialize(serializer)
}

/// Keep the stream's bounded digest checkpoint alongside its immutable chunk.
#[derive(Debug, Deserialize, Eq, PartialEq, Serialize)]
pub(in crate::storage) struct Extent {
    pub(in crate::storage) bytes: usize,
    pub(in crate::storage) characters: usize,
    pub(super) digest: String,
    pub(super) hash_state: Vec<u8>,
}

pub(super) struct OutputState {
    pub(super) stream_id: Option<String>,
    pub(super) extent: Extent,
}

impl Extent {
    pub(super) fn from_output(output: &ToolOutputText) -> Self {
        Self {
            bytes: output.len(),
            characters: output.characters(),
            digest: output.digest().into(),
            hash_state: output.hash_state(),
        }
    }

    pub(super) fn extend(&self, text: &str) -> Result<Self> {
        let (hash_state, digest) = ToolOutputText::extend_digest(&self.hash_state, text)?;
        Ok(Self {
            bytes: self
                .bytes
                .checked_add(text.len())
                .context("tool byte count overflow")?,
            characters: self
                .characters
                .checked_add(text.chars().count())
                .context("tool character count overflow")?,
            digest,
            hash_state,
        })
    }
}

impl Snapshot {
    fn new(tool: &ToolCall, execution: &ToolExecution) -> Self {
        let mut tool = tool.clone();
        tool.output = ToolOutputText::default();
        Self {
            tool,
            execution: execution.clone(),
        }
    }
}

impl SqliteStore {
    /// Commit the tool opening under the immutable native admission and group.
    pub(in crate::storage) fn event_admit_tool(
        &mut self,
        exchange: &Exchange,
        call: &ToolAddress,
        observed_at_ms: i64,
        checklist: Option<&ChecklistAttribution>,
    ) -> Result<()> {
        let (_, tool, execution) = exchange
            .tool_history_record(call)
            .context("accepted tool admission has no owner")?;
        let turn = turn_owner(&exchange.session_id, call)?;
        let owner = ToolOwner {
            turn,
            item_id: call.item_id.as_str(),
        };
        let mut runtime = Snapshot::new(tool, execution);
        if let Some(attribution) = checklist {
            runtime.tool.checklist_item_id = Some(attribution.target.clone());
        }
        let kind = match tool.kind.as_str() {
            "command" => ToolKind::CommandExecution,
            "file_change" => ToolKind::FileChange,
            "tool_call" => ToolKind::ToolCall,
            kind => bail!("unsupported tool kind {kind}"),
        };
        let writer = self.connection.writer(&self.data_root)?;
        let inbox = execution
            .outcome
            .as_ref()
            .and_then(|_| writer.pending(turn.session_id));
        let opened = writer.commit_borrowed(
            WriteScope::Session(turn.session_id.to_owned()),
            |transaction| {
                let opened = owner.open(
                    transaction,
                    observed_at_ms,
                    &ToolOpening {
                        native_item_id: call.item_id.clone(),
                        kind,
                        descriptor: (*execution.descriptor).clone(),
                        runtime: Some(runtime),
                    },
                )?;
                super::super::question::position_for_tool(
                    transaction,
                    turn,
                    owner.item_id,
                    opened,
                )?;
                if let Some(diagnostic) = exchange.approval_resolution.iter().find_map(|event| {
                    let matches = crate::buffer::tool_outcome::matches_item(
                        event,
                        &call.turn.thread_id,
                        call.turn.turn_id.as_str(),
                        owner.item_id,
                    );
                    matches
                        .then(|| crate::buffer::tool_outcome::approval_line(event))
                        .flatten()
                }) {
                    owner.retain_diagnostic(transaction, &diagnostic)?;
                }
                if !tool.change.is_empty() {
                    owner.changes(transaction, observed_at_ms, &tool.change)?;
                }
                if !tool.output.is_empty() || execution.has_output_snapshot() {
                    let empty = ToolOutputText::default();
                    entity::replace_output(transaction, owner, 0, empty.digest(), &tool.output)?;
                }
                if !execution.input.is_empty() {
                    entity::write_input(
                        transaction,
                        owner,
                        &ToolOutputText::default(),
                        None,
                        &execution.input,
                    )?;
                }
                if let Some(outcome) = execution.outcome.as_ref() {
                    owner.finish(
                        transaction,
                        tool.completed_at_ms.unwrap_or(observed_at_ms),
                        &ToolFinish {
                            outcome: outcome.clone(),
                            observed_duration_ms: tool
                                .elapsed_ms(exchange.tool_clock().instant(observed_at_ms)),
                            cause: None,
                        },
                    )?;
                }
                if let Some(attribution) = checklist {
                    super::super::checklist::attribute(transaction, turn, attribution)?;
                }
                remove_confirmed_inputs(
                    transaction,
                    owner,
                    inbox.as_deref(),
                    execution.outcome.as_ref(),
                )?;
                Ok(opened)
            },
        )?;
        execution.retain_saved_tool_id(opened)?;
        if let Some(inbox) = inbox {
            inbox.release_tool_confirmation(turn.turn_id, owner.item_id);
        }
        Ok(())
    }

    /// Commit an accepted metadata or lifecycle observation using the resident tool.
    pub(in crate::storage) fn event_save_existing_tool(
        &mut self,
        exchange: &Exchange,
        call: &ToolAddress,
        metadata: Option<&ToolMetadataChange>,
        checklist: Option<&ChecklistAttribution>,
        lifecycle: Option<&ToolLifecycleUpdate>,
    ) -> Result<()> {
        let (_, tool, execution) = exchange
            .tool_history_record(call)
            .context("accepted tool update has no owner")?;
        let owner = ToolOwner {
            turn: turn_owner(&exchange.session_id, call)?,
            item_id: call.item_id.as_str(),
        };
        let now = crate::provider::retry::now_ms();
        let mut next = Snapshot::new(tool, execution);
        if let Some(attribution) = checklist {
            next.tool.checklist_item_id = Some(attribution.target.clone());
        }
        let completion = lifecycle
            .filter(|update| matches!(update.lifecycle, crate::turn::ToolLifecycle::Completed))
            .and(execution.outcome.as_ref());
        let writer = self.connection.writer(&self.data_root)?;
        let inbox = completion.and_then(|_| writer.pending(owner.turn.session_id));
        writer.commit_borrowed(
            WriteScope::Session(owner.turn.session_id.to_owned()),
            |transaction| {
                if let Some(replacement) =
                    lifecycle.and_then(|update| update.completion_output.as_ref())
                {
                    entity::replace_output(
                        transaction,
                        owner,
                        replacement.preceding_bytes,
                        &replacement.preceding_digest,
                        &tool.output,
                    )?;
                }
                let changed_files = match metadata {
                    Some(ToolMetadataChange::Changes(previous)) => previous != &tool.change,
                    _ => lifecycle.is_some_and(|update| update.completion_changes_updated),
                };
                if changed_files {
                    owner.changes(transaction, now, &tool.change)?;
                }
                let wrote_input = if let Some(change) = metadata {
                    persist_input_change(transaction, owner, change, &execution.input)?
                } else {
                    false
                };
                let saved_separately =
                    wrote_input || matches!(metadata, Some(ToolMetadataChange::Changes(_)));
                if !saved_separately || lifecycle.is_some() || checklist.is_some() {
                    persist_snapshot(
                        transaction,
                        owner,
                        &next,
                        exchange.tool_clock().instant(now),
                        metadata.is_some() && !saved_separately,
                        Some(&tool.output),
                    )?;
                }
                if let Some(attribution) = checklist {
                    super::super::checklist::attribute(transaction, owner.turn, attribution)?;
                }
                remove_confirmed_inputs(transaction, owner, inbox.as_deref(), completion)
            },
        )?;
        if let Some(inbox) = inbox {
            inbox.release_tool_confirmation(owner.turn.turn_id, owner.item_id);
        }
        Ok(())
    }

    /// Replace the selected output using the committed prefix accepted by the resident owner.
    pub(in crate::storage) fn event_save_tool_replacement(
        &mut self,
        exchange: &Exchange,
        replacement: &ToolOutputReplacement,
        checklist: Option<&ChecklistAttribution>,
    ) -> Result<()> {
        let call = &replacement.call;
        let (_, tool, execution) = exchange
            .tool_history_record(call)
            .context("accepted replacement has no owner")?;
        let owner = ToolOwner {
            turn: turn_owner(&exchange.session_id, call)?,
            item_id: call.item_id.as_str(),
        };
        let writer = self.connection.writer(&self.data_root)?;
        writer.commit_borrowed(
            crate::storage::writer::WriteScope::Session(exchange.session_id.clone()),
            |transaction| {
                entity::replace_output(
                    transaction,
                    owner,
                    replacement.preceding_bytes,
                    &replacement.preceding_digest,
                    &tool.output,
                )?;
                if let Some(attribution) = checklist {
                    let mut next = Snapshot::new(tool, execution);
                    next.tool.checklist_item_id = Some(attribution.target.clone());
                    let instant = exchange
                        .tool_clock()
                        .instant(crate::provider::retry::now_ms());
                    persist_snapshot(
                        transaction,
                        owner,
                        &next,
                        instant,
                        false,
                        Some(&tool.output),
                    )?;
                    super::super::checklist::attribute(transaction, owner.turn, attribution)?;
                }
                Ok(())
            },
        )
    }

    /// Commit a live append at its accepted byte offset and certify the resulting range.
    pub(in crate::storage) fn event_append_tool(
        connection: &Connection,
        session_id: &str,
        append: &ToolOutputAppend,
    ) -> Result<()> {
        let turn = turn_owner(session_id, &append.call)?;
        entity::append_output(
            connection,
            super::super::admission::row_id(turn.exchange_id)?,
            super::super::admission::row_id(turn.turn_id)?,
            append,
        )
    }

    /// Commit the first checklist attribution with its accepted output append.
    pub(in crate::storage) fn event_append_checklist_tool(
        &mut self,
        exchange: &Exchange,
        append: &ToolOutputAppend,
        attribution: &ChecklistAttribution,
    ) -> Result<()> {
        let now = crate::provider::retry::now_ms();
        let (_, tool, execution) = exchange
            .tool_history_record(&append.call)
            .context("accepted checklist attribution has no tool owner")?;
        let owner = ToolOwner {
            turn: turn_owner(&exchange.session_id, &append.call)?,
            item_id: append.call.item_id.as_str(),
        };
        let mut next = Snapshot::new(tool, execution);
        next.tool.checklist_item_id = Some(attribution.target.clone());
        let writer = self.connection.writer(&self.data_root)?;
        writer.commit_borrowed(
            WriteScope::Session(exchange.session_id.clone()),
            |transaction| {
                Self::event_append_tool(transaction, &exchange.session_id, append)?;
                persist_snapshot(
                    transaction,
                    owner,
                    &next,
                    exchange.tool_clock().instant(now),
                    false,
                    Some(&tool.output),
                )?;
                super::super::checklist::attribute(transaction, owner.turn, attribution)
            },
        )
    }

    /// Route a late native event through the original admitted tool and clock.
    pub(in crate::storage) fn event_update_settled_tool(
        &mut self,
        session_id: &str,
        call: ToolAddress,
        event: &ItemEvent,
        now: i64,
    ) -> Result<SettledToolUpdate> {
        let writer = self.connection.writer(&self.data_root)?;
        writer.commit_borrowed(WriteScope::Session(session_id.to_owned()), |transaction| {
            let turn = turn_owner(session_id, &call)?;
            let owner = ToolOwner {
                turn,
                item_id: call.item_id.as_str(),
            };
            match settled(transaction, turn)? {
                None => return Ok(SettledToolUpdate::Ignored),
                Some(false) => return Ok(SettledToolUpdate::Unresolved),
                Some(true) => {}
            }
            let read_input = matches!(
                event,
                ItemEvent::Tool {
                    event: forge_provider_api::ToolItemEvent::Input(
                        forge_provider_api::ToolInputUpdate::Text(_)
                    ),
                }
            );
            let Some(mut previous) = find_snapshot(transaction, owner, &call, read_input)? else {
                ensure!(
                    matches!(event, ItemEvent::Completed(_)),
                    "completed turn rejects tool events"
                );
                return Ok(SettledToolUpdate::Ignored);
            };
            if changes_file_snapshot(event)
                && let Some((_, changes)) = super::changes::current(transaction, owner)?
            {
                previous.tool.change = changes;
            }
            let exchange = ExchangeOwner {
                session_id: turn.session_id,
                exchange_id: turn.exchange_id,
            };
            let mut next = previous.clone();
            let clock = late_clock(transaction, exchange)?;
            let instant = clock.instant(now);
            if !next
                .execution
                .record_settled(&mut next.tool, &call, event, instant)?
            {
                return Ok(SettledToolUpdate::Ignored);
            }
            if completion_replaces_output(event) {
                let current = output_state(transaction, owner)?;
                if current.stream_id.is_none() || current.extent.digest != next.tool.output.digest()
                {
                    entity::replace_output(
                        transaction,
                        owner,
                        current.extent.bytes,
                        &current.extent.digest,
                        &next.tool.output,
                    )?;
                }
            }
            let elapsed_ms = clock.elapsed(now);
            let saved_output = std::mem::take(&mut next.tool.output);
            if read_input
                && let Some(change) =
                    ToolMetadataChange::prepare(&previous.tool, &previous.execution, event)
            {
                persist_input_change(transaction, owner, &change, &next.execution.input)?;
            }
            save_snapshot(transaction, owner, &previous, &next, instant)?;
            if previous.execution.outcome != next.execution.outcome {
                retain_late_outcome(transaction, exchange, &previous.tool, &next.tool)?;
            }
            next.tool.output = saved_output;
            let exchange_id = turn.exchange_id.to_owned();
            Ok(SettledToolUpdate::Updated {
                exchange_id,
                record: Box::new(CommittedBackgroundTool {
                    call,
                    tool: next.tool,
                    execution: next.execution,
                    elapsed_ms,
                }),
            })
        })
    }

    /// Append to the original background stream in writer order without opening its prefix.
    pub(in crate::storage) fn event_append_settled_tool(
        &self,
        session_id: &str,
        call: ToolAddress,
        delta: &str,
    ) -> Result<SettledToolAppend> {
        turn_owner(session_id, &call)?;
        let session_id = session_id.to_owned();
        let delta = delta.to_owned();
        let scope = WriteScope::Session(session_id.clone());
        self.connection
            .writer(&self.data_root)?
            .commit_scoped(scope, move |transaction| {
                let turn = turn_owner(&session_id, &call)?;
                match settled(transaction, turn)? {
                    None => return Ok(SettledToolAppend::Ignored),
                    Some(false) => return Ok(SettledToolAppend::Unresolved),
                    Some(true) => {}
                }
                let owner = ToolOwner {
                    turn,
                    item_id: call.item_id.as_str(),
                };
                let previous = snapshot(transaction, owner, &call)?;
                ensure_appendable(transaction, owner, &previous)?;
                if delta.is_empty() {
                    return Ok(SettledToolAppend::Ignored);
                }
                let current = output_state(transaction, owner)?;
                let offset = current.extent.bytes;
                let extent = current.extent.extend(&delta)?;
                let exchange_id = turn.exchange_id.to_owned();
                let turn_id = super::super::turn::presentation_id(transaction, turn)?;
                let output = ToolOutputAppend {
                    call,
                    turn_id,
                    offset,
                    preceding_digest: current.extent.digest,
                    bytes: extent.bytes,
                    characters: extent.characters,
                    delta,
                    digest: extent.digest,
                    hash_state: extent.hash_state,
                };
                Self::event_append_tool(transaction, &session_id, &output)?;
                Ok(SettledToolAppend::Appended {
                    exchange_id,
                    output: Box::new(output),
                })
            })
    }

    /// Replace historical output without redirecting writes to the latest exchange.
    pub(in crate::storage) fn event_replace_settled_tool(
        &mut self,
        session_id: &str,
        call: &ToolAddress,
        text: &str,
    ) -> Result<SettledToolReplacement> {
        let turn = turn_owner(session_id, call)?;
        let writer = self.connection.writer(&self.data_root)?;
        writer.commit_borrowed(WriteScope::Session(session_id.to_owned()), |transaction| {
            match settled(transaction, turn)? {
                None => return Ok(SettledToolReplacement::Ignored),
                Some(false) => return Ok(SettledToolReplacement::Unresolved),
                Some(true) => {}
            }
            let owner = ToolOwner {
                turn,
                item_id: call.item_id.as_str(),
            };
            let previous = snapshot(transaction, owner, call)?;
            ensure_appendable(transaction, owner, &previous)?;
            let current = output_state(transaction, owner)?;
            let output = ToolOutputText::from(text);
            if current.stream_id.is_some()
                && current.extent.bytes == output.len()
                && current.extent.digest == output.digest()
            {
                return Ok(SettledToolReplacement::Ignored);
            }
            entity::replace_output(
                transaction,
                owner,
                current.extent.bytes,
                &current.extent.digest,
                &output,
            )?;
            Ok(SettledToolReplacement::Replaced {
                exchange_id: turn.exchange_id.into(),
                output,
            })
        })
    }

    /// Find a byte page from the currently selected stream in one read snapshot.
    pub(in crate::storage) fn event_tool_output_bytes(
        &self,
        exchange: &str,
        turn: &str,
        tool: &str,
        offset: u64,
        limit: u64,
    ) -> Result<(Vec<u8>, u64)> {
        self.read_snapshot(|| {
            let Some(state) = output_by_native_address(&self.connection, exchange, turn, tool)?
            else {
                return Ok((Vec::new(), 0));
            };
            let total = u64::try_from(state.extent.bytes)?;
            if offset >= total || limit == 0 {
                return Ok((Vec::new(), total));
            }
            let stream_id = state
                .stream_id
                .context("nonempty tool text has no stream")?;
            let limit = limit.min(total - offset);
            let page = content::read_bytes(
                &self.connection,
                &stream_id,
                usize::try_from(offset)?,
                usize::try_from(limit)?,
            )?;
            ensure!(
                page.total == state.extent.bytes,
                "tool output exceeds its committed extent"
            );
            Ok((page.content, total))
        })
    }

    /// Find a character page from the same selected stream and extent.
    pub(in crate::storage) fn event_tool_output_page(
        &self,
        exchange: &str,
        turn: &str,
        tool: &str,
        offset: usize,
        limit: usize,
    ) -> Result<ToolOutputPage> {
        self.read_snapshot(|| {
            let state = output_by_native_address(&self.connection, exchange, turn, tool)?
                .unwrap_or_else(empty_output);
            ensure!(
                offset <= state.extent.characters,
                "output offset exceeds currently recorded text"
            );
            let Some(stream) = state.stream_id else {
                return Ok(ToolOutputPage {
                    output: String::new(),
                    next_offset: None,
                    total_chars: 0,
                });
            };
            let page = content::read_characters(&self.connection, &stream, offset, limit)?;
            ensure!(
                page.total == state.extent.characters,
                "tool output exceeds its committed extent"
            );
            Ok(ToolOutputPage {
                output: page.content,
                next_offset: page.next_offset,
                total_chars: page.total,
            })
        })
    }
}

fn turn_owner<'call>(session_id: &'call str, call: &'call ToolAddress) -> Result<TurnOwner<'call>> {
    let scope = &call.turn.scope;
    ensure!(
        scope.owner().session_id().as_str() == session_id,
        "tool update crosses original session"
    );
    Ok(TurnOwner {
        session_id,
        exchange_id: scope.exchange_id.as_str(),
        turn_id: scope.turn_id.as_str(),
    })
}

fn remove_confirmed_inputs(
    transaction: &HistoryTransaction<'_>,
    owner: ToolOwner<'_>,
    inbox: Option<&PendingInbox>,
    outcome: Option<&ToolOutcome>,
) -> Result<()> {
    if let Some(inbox) = inbox
        && matches!(outcome, Some(ToolOutcome::Succeeded))
    {
        for id in inbox.tool_confirmation_ids(owner.turn.turn_id, owner.item_id) {
            transaction.remove_pending(owner.turn.session_id, &id)?;
        }
    }
    Ok(())
}

fn persist_input_change(
    transaction: &Connection,
    owner: ToolOwner<'_>,
    change: &ToolMetadataChange,
    input: &ToolOutputText,
) -> Result<bool> {
    match change {
        ToolMetadataChange::InputAppended { prefix, delta } => {
            entity::write_input(transaction, owner, prefix, Some(delta), input)?;
        }
        ToolMetadataChange::InputReplaced(prefix) => {
            entity::write_input(transaction, owner, prefix, None, input)?;
        }
        ToolMetadataChange::Descriptor { .. }
        | ToolMetadataChange::Title { .. }
        | ToolMetadataChange::Arguments(_)
        | ToolMetadataChange::Changes(_) => return Ok(false),
    }
    Ok(true)
}

fn find_snapshot(
    connection: &Connection,
    owner: ToolOwner<'_>,
    call: &ToolAddress,
    read_input: bool,
) -> Result<Option<Snapshot>> {
    let details: Option<(i64, SavedSnapshot)> = connection
        .query_row(
            "SELECT execution_json, native_outcome_json, completed_at_ms, completed_active_ms,
                    input_stream_id, input_end_byte, id
             FROM tool_call
             WHERE session_id = ?1 AND exchange_id = ?2 AND turn_id = ?3 AND item_id = ?4",
            params![
                owner.turn.session_id,
                row_id(owner.turn.exchange_id)?,
                row_id(owner.turn.turn_id)?,
                owner.item_id,
            ],
            |row| Ok((row.get(6)?, SavedSnapshot::read(row, 0)?)),
        )
        .optional()?;
    let Some((id, details)) = details else {
        return Ok(None);
    };
    let Some(snapshot) = details.decode(connection, read_input)? else {
        return Ok(None);
    };
    ensure!(
        snapshot.execution.address == call.turn && snapshot.execution.item_id == call.item_id,
        "tool update has no exact native owner"
    );
    snapshot.execution.retain_saved_tool_id(id)?;
    Ok(Some(snapshot))
}

/// Read tools under the requested exchange without replaying native observations.
pub(in crate::storage::event_store) fn saved_for_exchange(
    connection: &Connection,
    exchange_id: i64,
    read_details: bool,
) -> Result<Vec<SavedTool>> {
    let mut statement = connection.prepare_cached(
        "SELECT turn_id, item_id, display_at_ms, output_stream_id, output_end_byte,
           execution_json, native_outcome_json, completed_at_ms, completed_active_ms,
           input_stream_id, input_end_byte, id, file_changes_stream_id, outcome_diagnostic
         FROM tool_call WHERE exchange_id = ?1 ORDER BY display_at_ms, id",
    )?;
    let mut rows = statement.query([exchange_id])?;
    let mut tools = Vec::new();
    while let Some(row) = rows.next()? {
        let stream_id: Option<String> = row.get(3)?;
        let output = stream_id
            .map(|stream_id| {
                row.get(4).map(|end_byte| StreamRange {
                    stream_id,
                    end_byte,
                })
            })
            .transpose()?;
        let id = row.get(11)?;
        let mut snapshot = SavedSnapshot::read(row, 5)?.decode(connection, read_details)?;
        if let Some(snapshot) = snapshot.as_mut() {
            snapshot.execution.retain_saved_tool_id(id)?;
            snapshot.tool.set_saved_diagnostic(row.get(13)?);
            if read_details {
                let stream: Option<String> = row.get(12)?;
                snapshot.tool.change = super::changes::read_changes(connection, stream.as_deref())?;
            }
        }
        tools.push(SavedTool {
            id,
            turn_id: row.get(0)?,
            item_id: ItemId::new(row.get::<_, String>(1)?)?,
            display_at_ms: row.get(2)?,
            snapshot,
            output,
        });
    }
    Ok(tools)
}

struct SavedSnapshot {
    execution_json: Option<String>,
    native_outcome_json: Option<String>,
    completed_at_ms: Option<i64>,
    completed_active_ms: Option<u64>,
    input_stream_id: Option<String>,
    input_end_byte: Option<usize>,
}

impl SavedSnapshot {
    fn read(row: &rusqlite::Row<'_>, start: usize) -> rusqlite::Result<Self> {
        Ok(Self {
            execution_json: row.get(start)?,
            native_outcome_json: row.get(start + 1)?,
            completed_at_ms: row.get(start + 2)?,
            completed_active_ms: row.get(start + 3)?,
            input_stream_id: row.get(start + 4)?,
            input_end_byte: row.get(start + 5)?,
        })
    }

    fn decode(self, connection: &Connection, read_input: bool) -> Result<Option<Snapshot>> {
        let Some(execution) = self.execution_json else {
            return Ok(None);
        };
        let mut snapshot: Snapshot = crate::codec::from_str(&execution)?;
        if read_input
            && let Some((stream, end_byte)) = self.input_stream_id.zip(self.input_end_byte)
            && end_byte != 0
        {
            let page = content::read_bytes(connection, &stream, 0, end_byte)?;
            ensure!(
                page.content.len() == end_byte,
                "tool input stream ends before its committed extent"
            );
            snapshot.execution.input = String::from_utf8(page.content)?.into();
        }
        if let Some(outcome) = self.native_outcome_json {
            let outcome: ToolOutcome = crate::codec::from_str(&outcome)?;
            snapshot.execution.restore_committed_finish(
                &mut snapshot.tool,
                outcome,
                self.completed_at_ms
                    .context("settled tool has no completion time")?,
                self.completed_active_ms,
            );
        }
        Ok(Some(snapshot))
    }
}

fn snapshot(connection: &Connection, owner: ToolOwner<'_>, call: &ToolAddress) -> Result<Snapshot> {
    find_snapshot(connection, owner, call, false)?
        .context("tool has no retained execution snapshot")
}

fn same_snapshot(old: &Snapshot, new: &Snapshot) -> Result<bool> {
    Ok(crate::codec::to_vec(&(&old.tool, &old.execution))?
        == crate::codec::to_vec(&(&new.tool, &new.execution))?)
}

fn save_snapshot(
    connection: &Connection,
    owner: ToolOwner<'_>,
    old: &Snapshot,
    new: &Snapshot,
    instant: ToolInstant,
) -> Result<()> {
    ensure!(
        old.execution.outcome.is_none() || old.execution.outcome == new.execution.outcome,
        "tool update changes a committed outcome"
    );
    if !same_snapshot(old, new)? {
        if old.tool.change != new.tool.change {
            owner.changes(connection, instant.wall_ms, &new.tool.change)?;
        }
        persist_snapshot(connection, owner, new, instant, false, None)?;
    }
    Ok(())
}

fn retain_late_outcome(
    transaction: &Connection,
    exchange: ExchangeOwner<'_>,
    previous: &ToolCall,
    current: &ToolCall,
) -> Result<()> {
    let previous = crate::exchange::ToolCounter::contribution(previous);
    let current = crate::exchange::ToolCounter::contribution(current);
    let success_delta = i64::try_from(current.completed)? - i64::try_from(previous.completed)?;
    let failure_delta = i64::try_from(current.failed)? - i64::try_from(previous.failed)?;
    let denial_delta = i64::try_from(current.denied)? - i64::try_from(previous.denied)?;
    if success_delta == 0 && failure_delta == 0 && denial_delta == 0 {
        return Ok(());
    }

    let exchange_id = row_id(exchange.exchange_id)?;
    let changed = transaction.execute(
        "UPDATE exchange_summary SET tool_success_count = tool_success_count + ?2,
           tool_failure_count = tool_failure_count + ?3, tool_denial_count = tool_denial_count + ?4
         WHERE exchange_id = ?1",
        params![exchange_id, success_delta, failure_delta, denial_delta],
    )?;
    if changed == 1 && (success_delta != 0 || denial_delta != 0) {
        let parent: Option<i64> = transaction
            .query_row(
                "SELECT assigning_exchange_id FROM exchange WHERE id = ?1 AND session_id = ?2
             AND history_disposition = 0 AND retracted_at_ms IS NULL",
                params![exchange_id, exchange.session_id],
                |row| row.get::<_, Option<i64>>(0),
            )
            .optional()?
            .flatten();
        if let Some(parent) = parent {
            transaction.execute(
                "UPDATE exchange_summary SET agent_tool_success_count = agent_tool_success_count + ?2,
                   agent_tool_denial_count = agent_tool_denial_count + ?3 WHERE exchange_id = ?1",
                params![parent, success_delta, denial_delta],
            )?;
        }
    }
    Ok(())
}

fn persist_snapshot(
    connection: &Connection,
    owner: ToolOwner<'_>,
    snapshot: &Snapshot,
    instant: ToolInstant,
    require_change: bool,
    expected_output: Option<&ToolOutputText>,
) -> Result<()> {
    let address = owner.display_owner()?;
    let tool = &snapshot.tool;
    let execution = &snapshot.execution;
    let background = execution.is_running_background(tool);
    let duration = tool.elapsed_ms(instant);
    let changed = connection.execute(
        "UPDATE tool_call SET execution_json = ?4, title = ?5, command_shell = ?6,
           started_at_ms = ?7, started_active_ms = ?8, completed_active_ms = ?9,
           background = ?10,
           duration_ms = CASE WHEN outcome IS NULL THEN ?11 ELSE duration_ms END
         WHERE exchange_id = ?1 AND turn_id = ?2 AND item_id = ?3
           AND (NOT ?12 OR execution_json IS NOT ?4)
           AND (?13 IS NULL OR (coalesce(output_end_byte, 0) = ?13
                                AND coalesce(output_digest, ?15) = ?14))",
        params![
            address.exchange_id,
            address.turn_id,
            owner.item_id,
            crate::codec::to_string(snapshot)?,
            execution.descriptor.title,
            descriptor_shell(&execution.descriptor),
            tool.started_at_ms,
            tool.started_active_ms,
            tool.completed_active_ms,
            background,
            duration,
            require_change,
            expected_output
                .map(ToolOutputText::len)
                .map(i64::try_from)
                .transpose()?,
            expected_output.map(ToolOutputText::digest),
            ToolOutputText::default().digest(),
        ],
    )?;
    ensure!(
        changed == 1,
        "tool update has no matching committed owner or output prefix"
    );
    if let Some(outcome) = &execution.outcome {
        owner.finish(
            connection,
            tool.completed_at_ms.unwrap_or(instant.wall_ms),
            &ToolFinish {
                outcome: outcome.clone(),
                observed_duration_ms: duration,
                cause: None,
            },
        )?;
    }
    Ok(())
}

fn settled(connection: &Connection, turn: TurnOwner<'_>) -> Result<Option<bool>> {
    Ok(connection
        .query_row(
            "SELECT finished_at_ms IS NOT NULL FROM turn WHERE id = ?1 AND exchange_id = ?2",
            params![row_id(turn.turn_id)?, row_id(turn.exchange_id)?],
            |row| row.get(0),
        )
        .optional()?)
}

fn ensure_appendable(
    connection: &Connection,
    owner: ToolOwner<'_>,
    previous: &Snapshot,
) -> Result<()> {
    if settled(connection, owner.turn)? == Some(true) {
        ensure!(
            previous.execution.is_running_background(&previous.tool),
            "completed turn rejects tool events"
        );
    }
    Ok(())
}

fn late_clock(connection: &Connection, owner: ExchangeOwner<'_>) -> Result<ToolClock> {
    let (elapsed_ms, closed_at_ms) = connection.query_row(
        "SELECT observed_elapsed_ms, closed_at_ms FROM exchange WHERE session_id = ?1 AND id = ?2",
        params![owner.session_id, row_id(owner.exchange_id)?],
        |row| Ok((row.get::<_, u64>(0)?, row.get::<_, Option<i64>>(1)?)),
    )?;
    Ok(ToolClock {
        clock: crate::exchange::ExchangeClock::Paused { elapsed_ms },
        running: false,
        completed_at_ms: closed_at_ms,
    })
}

fn completion_replaces_output(event: &ItemEvent) -> bool {
    use forge_provider_api::ItemCompletion;
    match event {
        ItemEvent::Completed(
            ItemCompletion::CommandExecution(completion)
            | ItemCompletion::FileChange(completion)
            | ItemCompletion::ToolCall(completion),
        ) => completion.output.is_some(),
        ItemEvent::Started(_)
        | ItemEvent::Tool { .. }
        | ItemEvent::Message { .. }
        | ItemEvent::Completed(
            ItemCompletion::UserMessage(_)
            | ItemCompletion::AgentMessage(_)
            | ItemCompletion::Reasoning(_),
        ) => false,
    }
}

fn changes_file_snapshot(event: &ItemEvent) -> bool {
    use forge_provider_api::{ItemCompletion, ToolItemEvent};
    match event {
        ItemEvent::Tool {
            event: ToolItemEvent::Changes(_),
        } => true,
        ItemEvent::Completed(
            ItemCompletion::CommandExecution(completion)
            | ItemCompletion::FileChange(completion)
            | ItemCompletion::ToolCall(completion),
        ) => !completion.changes.is_empty(),
        _ => false,
    }
}

fn empty_output() -> OutputState {
    OutputState {
        stream_id: None,
        extent: Extent::from_output(&ToolOutputText::default()),
    }
}

pub(super) fn output_state(connection: &Connection, owner: ToolOwner<'_>) -> Result<OutputState> {
    let row = connection.query_row(
        "SELECT output_stream_id, output_end_byte, output_character_end, output_digest, output_hash_state
         FROM tool_call WHERE session_id = ?1 AND exchange_id = ?2 AND turn_id = ?3 AND item_id = ?4",
        params![owner.turn.session_id, row_id(owner.turn.exchange_id)?, row_id(owner.turn.turn_id)?, owner.item_id],
        |row| {
            let stream_id: Option<String> = row.get(0)?;
            let Some(stream_id) = stream_id else {
                return Ok(empty_output());
            };
            Ok(OutputState {
                stream_id: Some(stream_id),
                extent: Extent {
                    bytes: row.get(1)?,
                    characters: row.get(2)?,
                    digest: row.get(3)?,
                    hash_state: row.get(4)?,
                },
            })
        },
    ).optional()?;
    row.context("tool output has no admitted owner")
}

/// Read the output of the tool under the addressed saved exchange and turn.
pub(in crate::storage::event_store) fn visit_output(
    connection: &Connection,
    exchange: &str,
    turn: &str,
    tool: &str,
    mut visit: impl FnMut(&str) -> Result<()>,
) -> Result<()> {
    const PAGE_CHARACTERS: usize = 4_000;
    let state = output_by_native_address(connection, exchange, turn, tool)?
        .context("tool opening does not belong to the selected exchange history")?;
    let Some(stream) = state.stream_id else {
        return Ok(());
    };
    let mut offset = 0;
    loop {
        let page = content::read_characters(connection, &stream, offset, PAGE_CHARACTERS)?;
        ensure!(
            page.total == state.extent.characters,
            "tool output exceeds its committed extent"
        );
        if !page.content.is_empty() {
            visit(&page.content)?;
        }
        let Some(next) = page.next_offset else {
            return Ok(());
        };
        offset = next;
    }
}

fn output_by_native_address(
    connection: &Connection,
    exchange: &str,
    turn: &str,
    item: &str,
) -> Result<Option<OutputState>> {
    let Some(turn) = super::super::turn::request_id(connection, exchange, turn)? else {
        return Ok(None);
    };
    let session: Option<String> = connection
        .query_row(
            "SELECT session_id FROM tool_call WHERE exchange_id = ?1 AND turn_id = ?2 AND item_id = ?3",
            params![row_id(exchange)?, row_id(&turn)?, item],
            |row| row.get(0),
        )
        .optional()?;
    session
        .map(|session| {
            output_state(
                connection,
                ToolOwner {
                    turn: TurnOwner {
                        session_id: &session,
                        exchange_id: exchange,
                        turn_id: &turn,
                    },
                    item_id: item,
                },
            )
        })
        .transpose()
}

#[cfg(test)]
mod tests;
