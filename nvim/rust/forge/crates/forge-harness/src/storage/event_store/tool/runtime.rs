use anyhow::{Context, Result, bail, ensure};
use forge_provider_api::{ItemEvent, ToolDescriptor};
use rusqlite::{Connection, OptionalExtension, TransactionBehavior, params};
use serde::{Deserialize, Serialize, Serializer};

use crate::{
    exchange::{
        ChecklistAttribution, CommittedBackgroundTool, Exchange, ExchangeState, ToolClock,
        ToolOutputAppend, ToolOutputReplacement,
    },
    provider::ScopeOwner,
    storage::{
        SqliteStore,
        tool_output::{
            SettledToolAppend, SettledToolReplacement, SettledToolUpdate, ToolOutputPage,
        },
    },
    turn::{ToolAddress, ToolCall, ToolExecution, ToolKind, ToolMetadataChange, ToolOutputText},
};

use super::super::{
    admission::read_id,
    content,
    exchange::{
        ExchangeOwner,
        runtime::{advance_observed_elapsed, clock_observation, retain_clock_observation},
    },
    turn::TurnOwner,
};
use super::{ToolActivity, ToolFinish, ToolOpening, ToolOutput, ToolOwner};

/// Retain execution facts needed to validate native callbacks after a turn ends.
#[derive(Deserialize, Serialize)]
pub(in crate::storage) struct Snapshot {
    #[serde(serialize_with = "serialize_tool_metadata")]
    pub(in crate::storage) tool: ToolCall,
    pub(in crate::storage) execution: ToolExecution,
    clock: ToolClock,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    occupied_generation: Option<u64>,
}

fn serialize_tool_metadata<S: Serializer>(
    tool: &ToolCall,
    serializer: S,
) -> std::result::Result<S::Ok, S::Error> {
    let mut metadata = tool.clone();
    metadata.change = Default::default();
    metadata.serialize(serializer)
}

/// Keep the stream's bounded digest checkpoint alongside its immutable chunk.
#[derive(Debug, Deserialize, Eq, PartialEq, Serialize)]
pub(in crate::storage) struct Extent {
    pub(in crate::storage) bytes: usize,
    pub(in crate::storage) characters: usize,
    digest: String,
    hash_state: Vec<u8>,
}

#[derive(Serialize)]
struct Metadata<'snapshot> {
    #[serde(flatten)]
    descriptor: &'snapshot ToolDescriptor,
    runtime: &'snapshot Snapshot,
}

struct OutputState {
    stream_id: Option<String>,
    extent: Extent,
}

impl Extent {
    fn from_output(output: &ToolOutputText) -> Self {
        Self {
            bytes: output.len(),
            characters: output.characters(),
            digest: output.digest().into(),
            hash_state: output.hash_state(),
        }
    }

    fn extend(&self, text: &str) -> Result<Self> {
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
    fn new(exchange: &Exchange, tool: &ToolCall, execution: &ToolExecution) -> Self {
        let mut tool = tool.clone();
        tool.output = ToolOutputText::default();
        Self {
            tool,
            execution: execution.clone(),
            clock: exchange.tool_clock(),
            occupied_generation: None,
        }
    }
}

impl SqliteStore {
    /// Commit the tool opening under the immutable native admission and group.
    pub(in crate::storage) fn event_admit_tool(
        &mut self,
        exchange: &Exchange,
        call: &ToolAddress,
        checklist: Option<&ChecklistAttribution>,
    ) -> Result<()> {
        let (_, tool, execution) = exchange
            .tool_history_record(call)
            .context("accepted tool admission has no owner")?;
        let turn = turn_owner(&exchange.session_id, call)?;
        let id = item_id(turn, call);
        let owner = ToolOwner { turn, item_id: &id };
        let mut runtime = Snapshot::new(exchange, tool, execution);
        if let Some(attribution) = checklist {
            runtime.tool.checklist_item_id = Some(attribution.target.clone());
        }
        let kind = match tool.kind.as_str() {
            "command" => ToolKind::CommandExecution,
            "file_change" => ToolKind::FileChange,
            "tool_call" => ToolKind::ToolCall,
            kind => bail!("unsupported tool kind {kind}"),
        };
        let now = crate::provider::retry::now_ms();
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        let opened = owner.open(
            &transaction,
            now,
            &ToolOpening {
                native_item_id: call.item_id.clone(),
                kind,
                descriptor: (*execution.descriptor).clone(),
                runtime: Some(runtime),
            },
        )?;
        super::super::question::position_for_tool(
            &transaction,
            turn,
            call.item_id.as_str(),
            opened,
            now,
        )?;
        if !tool.change.is_empty() {
            owner.changes(&transaction, now, &tool.change)?;
        }
        if !tool.output.is_empty() {
            let current = output_state(&transaction, owner)?;
            replace_output(&transaction, owner, &current, now, &tool.output)?;
        }
        persist_checklist(&transaction, owner, now, checklist)?;
        Self::write_event_exchange_clock(&transaction, exchange, now)?;
        transaction.commit()?;
        Ok(())
    }

    /// Apply a tool's accepted metadata or lifecycle update without moving its opening.
    pub(in crate::storage) fn event_save_existing_tool(
        &mut self,
        exchange: &Exchange,
        call: &ToolAddress,
        metadata: Option<&ToolMetadataChange>,
        checklist: Option<&ChecklistAttribution>,
    ) -> Result<()> {
        let (_, tool, execution) = exchange
            .tool_history_record(call)
            .context("accepted tool update has no owner")?;
        let turn = turn_owner(&exchange.session_id, call)?;
        let id = item_id(turn, call);
        let owner = ToolOwner { turn, item_id: &id };
        let now = crate::provider::retry::now_ms();
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        let previous = snapshot(&transaction, owner, call)?;
        let mut next = Snapshot::new(exchange, tool, execution);
        apply_attribution(&previous, &mut next, checklist)?;
        if let Some(metadata) = metadata {
            ensure!(
                metadata.matches(&previous.tool, &previous.execution),
                "tool metadata disagrees with its committed predecessor"
            );
        }
        let current = output_state(&transaction, owner)?;
        if current.extent.digest != tool.output.digest()
            || (current.stream_id.is_none() && execution.has_output_snapshot())
        {
            ensure!(
                metadata.is_none() && execution.has_output_snapshot(),
                "tool update changed its committed output prefix"
            );
            replace_output(&transaction, owner, &current, now, &tool.output)?;
        }
        save_snapshot(&transaction, owner, &previous, &next, now)?;
        persist_checklist(&transaction, owner, now, checklist)?;
        Self::write_event_exchange_clock(&transaction, exchange, now)?;
        if exchange.is_finished()
            && (previous.execution.outcome != next.execution.outcome
                || previous.tool.change != next.tool.change)
        {
            super::super::exchange_summary::refresh_closed(
                &transaction,
                ExchangeOwner {
                    session_id: turn.session_id,
                    exchange_id: turn.exchange_id,
                },
            )?;
        }
        transaction.commit()?;
        Ok(())
    }

    /// Replace the accepted output stream after validating the committed predecessor.
    pub(in crate::storage) fn event_save_tool_replacement(
        &mut self,
        exchange: &Exchange,
        replacement: &ToolOutputReplacement,
        checklist: Option<&ChecklistAttribution>,
    ) -> Result<()> {
        let (_, tool, _) = exchange
            .tool_history_record(&replacement.call)
            .context("accepted replacement has no owner")?;
        let call = &replacement.call;
        let turn = turn_owner(&exchange.session_id, call)?;
        let id = item_id(turn, call);
        let owner = ToolOwner { turn, item_id: &id };
        let now = crate::provider::retry::now_ms();
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        let previous = snapshot(&transaction, owner, call)?;
        let current = output_state(&transaction, owner)?;
        if current.stream_id.is_none()
            || current.extent.digest != tool.output.digest()
            || current.extent.bytes != tool.output.len()
        {
            ensure!(
                current.extent.bytes == replacement.preceding_bytes
                    && current.extent.digest == replacement.preceding_digest,
                "tool replacement disagrees with its committed prefix"
            );
            ensure_appendable(&transaction, owner, &previous)?;
            replace_output(&transaction, owner, &current, now, &tool.output)?;
        }
        advance_observed_elapsed(
            &transaction,
            ExchangeOwner {
                session_id: turn.session_id,
                exchange_id: turn.exchange_id,
            },
            exchange.metrics.observed_elapsed_ms,
            now,
        )?;
        if let Some(attribution) = checklist {
            let mut next = snapshot(&transaction, owner, call)?;
            apply_attribution(&previous, &mut next, Some(attribution))?;
            save_snapshot(&transaction, owner, &previous, &next, now)?;
        }
        persist_checklist(&transaction, owner, now, checklist)?;
        transaction.commit()?;
        Ok(())
    }

    /// Commit a live append at its accepted byte offset and certify the resulting range.
    pub(in crate::storage) fn event_append_tool(
        connection: &Connection,
        session_id: &str,
        append: &ToolOutputAppend,
        occurred_at_ms: i64,
    ) -> Result<()> {
        let call = &append.call;
        let turn = turn_owner(session_id, call)?;
        let id = item_id(turn, call);
        let owner = ToolOwner { turn, item_id: &id };
        let previous = snapshot(connection, owner, call)?;
        let current = output_state(connection, owner)?;
        let extent = Extent {
            bytes: append.bytes,
            characters: append.characters,
            digest: append.digest.clone(),
            hash_state: append.hash_state.clone(),
        };
        ensure!(
            append.offset.checked_add(append.delta.len()) == Some(extent.bytes),
            "invalid tool append extent"
        );
        if current.extent.bytes <= append.offset {
            ensure_appendable(connection, owner, &previous)?;
            ensure!(
                current.extent.extend(&append.delta)? == extent,
                "tool append disagrees with its committed prefix"
            );
        } else if current.extent.bytes == extent.bytes {
            ensure!(
                current.extent == extent,
                "tool append disagrees with the retained extent"
            );
        }
        append_output(
            connection,
            owner,
            &current,
            occurred_at_ms,
            append.offset,
            &append.delta,
            &extent,
        )?;
        Ok(())
    }

    /// Commit the first checklist attribution with its accepted output append.
    pub(in crate::storage) fn event_append_checklist_tool(
        &mut self,
        exchange: &Exchange,
        append: &ToolOutputAppend,
        attribution: &ChecklistAttribution,
    ) -> Result<()> {
        let now = crate::provider::retry::now_ms();
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        Self::event_append_tool(&transaction, &exchange.session_id, append, now)?;
        let turn = turn_owner(&exchange.session_id, &append.call)?;
        let id = item_id(turn, &append.call);
        let owner = ToolOwner { turn, item_id: &id };
        let previous = snapshot(&transaction, owner, &append.call)?;
        let mut next = snapshot(&transaction, owner, &append.call)?;
        apply_attribution(&previous, &mut next, Some(attribution))?;
        save_snapshot(&transaction, owner, &previous, &next, now)?;
        persist_checklist(&transaction, owner, now, Some(attribution))?;
        advance_observed_elapsed(
            &transaction,
            ExchangeOwner {
                session_id: turn.session_id,
                exchange_id: turn.exchange_id,
            },
            exchange.metrics.observed_elapsed_ms,
            now,
        )?;
        transaction.commit()?;
        Ok(())
    }

    /// Route a late native event through the original admitted tool and clock.
    pub(in crate::storage) fn event_update_settled_tool(
        &mut self,
        session_id: &str,
        call: ToolAddress,
        event: &ItemEvent,
        now: i64,
    ) -> Result<SettledToolUpdate> {
        let turn = turn_owner(session_id, &call)?;
        let id = item_id(turn, &call);
        let owner = ToolOwner { turn, item_id: &id };
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        match settled(&transaction, turn)? {
            None => return Ok(SettledToolUpdate::Ignored),
            Some(false) => return Ok(SettledToolUpdate::Unresolved),
            Some(true) => {}
        }
        let Some(previous) = find_snapshot(&transaction, owner, &call)? else {
            ensure!(
                matches!(event, ItemEvent::Completed(_)),
                "completed turn rejects tool events"
            );
            return Ok(SettledToolUpdate::Ignored);
        };
        let exchange = ExchangeOwner {
            session_id: turn.session_id,
            exchange_id: turn.exchange_id,
        };
        let mut observation = clock_observation(&transaction, exchange, i64::MAX)?
            .context("background tool has no retained exchange clock")?;
        let mut next = snapshot(&transaction, owner, &call)?;
        next.clock = late_clock(&transaction, exchange, observation.clock)?;
        let instant = next.clock.instant(now);
        if !next
            .execution
            .record_settled(&mut next.tool, &call, event, instant)?
        {
            return Ok(SettledToolUpdate::Ignored);
        }
        let current = output_state(&transaction, owner)?;
        if completion_replaces_output(event)
            && (current.stream_id.is_none() || current.extent.digest != next.tool.output.digest())
        {
            replace_output(&transaction, owner, &current, now, &next.tool.output)?;
        }
        let elapsed_ms = next.clock.elapsed(now);
        next.occupied_generation = observation.observe_background_tool(
            previous.occupied_generation,
            next.execution.is_running_background(&next.tool),
            elapsed_ms,
        )?;
        let saved_output = std::mem::take(&mut next.tool.output);
        save_snapshot(&transaction, owner, &previous, &next, now)?;
        retain_clock_observation(&transaction, exchange, now, &observation)?;
        if previous.execution.outcome != next.execution.outcome
            || previous.tool.change != next.tool.change
        {
            super::super::exchange_summary::refresh_closed(&transaction, exchange)?;
        }
        transaction.commit()?;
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
        self.connection
            .writer(&self.data_root)?
            .commit(move |transaction| {
                let turn = turn_owner(&session_id, &call)?;
                match settled(transaction, turn)? {
                    None => return Ok(SettledToolAppend::Ignored),
                    Some(false) => return Ok(SettledToolAppend::Unresolved),
                    Some(true) => {}
                }
                let id = item_id(turn, &call);
                let owner = ToolOwner { turn, item_id: &id };
                let previous = snapshot(transaction, owner, &call)?;
                ensure_appendable(transaction, owner, &previous)?;
                if delta.is_empty() {
                    return Ok(SettledToolAppend::Ignored);
                }
                let current = output_state(transaction, owner)?;
                let offset = current.extent.bytes;
                let extent = current.extent.extend(&delta)?;
                append_output(
                    transaction,
                    owner,
                    &current,
                    crate::provider::retry::now_ms(),
                    offset,
                    &delta,
                    &extent,
                )?;
                let exchange_id = turn.exchange_id.to_owned();
                let turn_id = super::super::turn::presentation_id(transaction, turn)?;
                Ok(SettledToolAppend::Appended {
                    exchange_id,
                    output: ToolOutputAppend {
                        call,
                        turn_id,
                        offset,
                        bytes: extent.bytes,
                        characters: extent.characters,
                        delta,
                        digest: extent.digest,
                        hash_state: extent.hash_state,
                    },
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
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        match settled(&transaction, turn)? {
            None => return Ok(SettledToolReplacement::Ignored),
            Some(false) => return Ok(SettledToolReplacement::Unresolved),
            Some(true) => {}
        }
        let id = item_id(turn, call);
        let owner = ToolOwner { turn, item_id: &id };
        let previous = snapshot(&transaction, owner, call)?;
        ensure_appendable(&transaction, owner, &previous)?;
        let current = output_state(&transaction, owner)?;
        let output = ToolOutputText::from(text);
        if current.stream_id.is_some()
            && current.extent.bytes == output.len()
            && current.extent.digest == output.digest()
        {
            return Ok(SettledToolReplacement::Ignored);
        }
        replace_output(
            &transaction,
            owner,
            &current,
            crate::provider::retry::now_ms(),
            &output,
        )?;
        transaction.commit()?;
        Ok(SettledToolReplacement::Replaced {
            exchange_id: turn.exchange_id.into(),
            output,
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
            let Some(state) =
                output_by_native_address(&self.connection, exchange, turn, tool, i64::MAX)?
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
            let state = output_by_native_address(&self.connection, exchange, turn, tool, i64::MAX)?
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

fn item_id(turn: TurnOwner<'_>, call: &ToolAddress) -> String {
    // Prefix the turn's length so native item and turn identifiers can contain any delimiter.
    format!(
        "tool:{}:{}{}",
        turn.turn_id.len(),
        turn.turn_id,
        call.item_id.as_str()
    )
}

/// Read the activation marker of one settled tool without opening its metadata or output.
pub(in crate::storage::event_store) fn background_occupancy_generation(
    connection: &Connection,
    session_id: &str,
    call: &ToolAddress,
    cutoff: i64,
) -> Result<Option<u64>> {
    let turn = turn_owner(session_id, call)?;
    let generation: Option<String> = connection
        .prepare_cached(
            "SELECT details -> '$.runtime.occupied_generation' FROM session_event
         WHERE session_id = ?1 AND exchange_id = ?2 AND turn_id = ?3 AND item_id = ?4
           AND kind = 'tool_metadata_changed' AND event_id <= ?5
         ORDER BY event_id DESC LIMIT 1",
        )?
        .query_row(
            params![
                turn.session_id,
                turn.exchange_id,
                turn.turn_id,
                item_id(turn, call),
                cutoff
            ],
            |row| row.get(0),
        )
        .optional()?
        .flatten();
    Ok(generation
        .as_deref()
        .map(serde_json::from_str)
        .transpose()?
        .flatten())
}

fn opening(connection: &Connection, owner: ToolOwner<'_>) -> Result<ToolOpening> {
    let details: String = connection
        .query_row(
            "SELECT details FROM session_event WHERE session_id = ?1 AND exchange_id = ?2
         AND turn_id = ?3 AND item_id = ?4 AND kind = 'tool_opened'",
            params![
                owner.turn.session_id,
                owner.turn.exchange_id,
                owner.turn.turn_id,
                owner.item_id
            ],
            |row| row.get(0),
        )
        .context("tool has no retained opening")?;
    Ok(crate::codec::from_str(&details)?)
}

fn find_snapshot(
    connection: &Connection,
    owner: ToolOwner<'_>,
    call: &ToolAddress,
) -> Result<Option<Snapshot>> {
    let details: Option<String> = connection
        .query_row(
            "SELECT json_extract(details, '$.runtime') FROM session_event
         WHERE session_id = ?1 AND exchange_id = ?2 AND turn_id = ?3 AND item_id = ?4
           AND kind IN ('tool_opened', 'tool_metadata_changed')
           AND json_extract(details, '$.runtime') IS NOT NULL ORDER BY event_id DESC LIMIT 1",
            params![
                owner.turn.session_id,
                owner.turn.exchange_id,
                owner.turn.turn_id,
                owner.item_id
            ],
            |row| row.get(0),
        )
        .optional()?;
    let Some(details) = details else {
        return Ok(None);
    };
    let mut snapshot: Snapshot = crate::codec::from_str(&details)?;
    ensure!(
        snapshot.execution.address == call.turn && snapshot.execution.item_id == call.item_id,
        "tool update has no exact native owner"
    );
    if let Some((_, changes)) = super::changes::current(connection, owner)? {
        snapshot.tool.change = changes;
    }
    Ok(Some(snapshot))
}

fn snapshot(connection: &Connection, owner: ToolOwner<'_>, call: &ToolAddress) -> Result<Snapshot> {
    find_snapshot(connection, owner, call)?.context("tool has no retained execution snapshot")
}

fn same_snapshot(old: &Snapshot, new: &Snapshot) -> Result<bool> {
    Ok(old.occupied_generation == new.occupied_generation
        && crate::codec::to_vec(&(&old.tool, &old.execution))?
            == crate::codec::to_vec(&(&new.tool, &new.execution))?)
}

fn save_snapshot(
    connection: &Connection,
    owner: ToolOwner<'_>,
    old: &Snapshot,
    new: &Snapshot,
    now: i64,
) -> Result<()> {
    ensure!(
        old.execution.outcome.is_none() || old.execution.outcome == new.execution.outcome,
        "tool update changes a committed outcome"
    );
    if same_snapshot(old, new)? {
        return Ok(());
    }
    let descriptor = &new.execution.descriptor;
    let metadata = Metadata {
        descriptor,
        runtime: new,
    };
    let details = crate::codec::to_string(&metadata)?;
    owner.insert(
        connection,
        now,
        "tool_metadata_changed",
        Some(&details),
        None,
    )?;
    owner.display_metadata(connection, descriptor)?;
    if old.tool.change != new.tool.change {
        owner.changes(connection, now, &new.tool.change)?;
    }
    let tool = &new.tool;
    if let Some(outcome) = &new.execution.outcome {
        owner.finish(
            connection,
            tool.completed_at_ms.unwrap_or(now),
            &ToolFinish {
                outcome: outcome.clone(),
                observed_duration_ms: tool.elapsed_ms(new.clock.instant(now)),
                cause: None,
            },
        )?;
    } else if let Some(started_at_ms) = tool.started_at_ms {
        let previous_background = old.execution.is_running_background(&old.tool);
        let background = new.execution.is_running_background(tool);
        if old.tool.started_at_ms != Some(started_at_ms) || previous_background != background {
            let observed_duration_ms = tool.elapsed_ms(new.clock.instant(now));
            let activity = if background {
                ToolActivity::Background {
                    started_active_ms: tool.started_active_ms,
                    observed_duration_ms,
                }
            } else {
                ToolActivity::Foreground {
                    started_active_ms: tool.started_active_ms.unwrap_or_default(),
                    observed_duration_ms,
                }
            };
            owner.activity(connection, now, activity)?;
        }
    }
    Ok(())
}

fn apply_attribution(
    previous: &Snapshot,
    next: &mut Snapshot,
    attribution: Option<&ChecklistAttribution>,
) -> Result<()> {
    if let Some(attribution) = attribution {
        ensure!(
            previous
                .tool
                .checklist_item_id
                .as_deref()
                .is_none_or(|id| id == attribution.target),
            "tool checklist attribution disagrees with its committed predecessor"
        );
        next.tool.checklist_item_id = Some(attribution.target.clone());
    } else {
        next.tool
            .checklist_item_id
            .clone_from(&previous.tool.checklist_item_id);
    }
    Ok(())
}

fn persist_checklist(
    connection: &Connection,
    owner: ToolOwner<'_>,
    now: i64,
    attribution: Option<&ChecklistAttribution>,
) -> Result<()> {
    if let Some(attribution) = attribution {
        let details = serde_json::to_string(&attribution.snapshot)?;
        let previous: Option<String> = connection.query_row(
            "SELECT details FROM session_event WHERE session_id = ?1 AND exchange_id = ?2
             AND item_id = ?3 AND kind = 'tool_checklist_attributed' ORDER BY event_id DESC LIMIT 1",
            params![owner.turn.session_id, owner.turn.exchange_id, owner.item_id],
            |row| row.get(0),
        ).optional()?;
        if let Some(previous) = previous {
            ensure!(
                previous == details,
                "tool checklist attribution conflicts with retained evidence"
            );
        } else {
            let exchange = ExchangeOwner {
                session_id: owner.turn.session_id,
                exchange_id: owner.turn.exchange_id,
            };
            let snapshot = super::super::checklist::visible(connection, exchange, i64::MAX)?
                .context("attributed tool has no retained checklist")?;
            let mut tracker = crate::exchange::ChecklistTracker::from_snapshot(snapshot);
            tracker.mark_attributed(&attribution.target);
            ensure!(
                tracker.snapshot() == &attribution.snapshot,
                "tool checklist attribution changed its committed predecessor"
            );
            owner.insert(
                connection,
                now,
                "tool_checklist_attributed",
                Some(&details),
                None,
            )?;
            super::super::checklist::record::write(
                connection,
                super::super::admission::row_id(owner.turn.exchange_id)?,
                &attribution.snapshot,
            )?;
        }
    }
    Ok(())
}

fn settled(connection: &Connection, turn: TurnOwner<'_>) -> Result<Option<bool>> {
    Ok(connection.query_row(
        "SELECT kind = 'turn_finished' FROM session_event WHERE session_id = ?1 AND exchange_id = ?2
         AND turn_id = ?3 AND kind IN ('turn_requested', 'turn_finished')
         ORDER BY event_id DESC LIMIT 1",
        params![turn.session_id, turn.exchange_id, turn.turn_id],
        |row| row.get(0),
    ).optional()?)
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

fn late_clock(
    connection: &Connection,
    owner: ExchangeOwner<'_>,
    clock: crate::exchange::ExchangeClock,
) -> Result<ToolClock> {
    let state = owner.state(connection)?;
    let completed_at_ms = match state {
        ExchangeState::Queued | ExchangeState::Running | ExchangeState::Finalizing => None,
        ExchangeState::Complete | ExchangeState::Failed | ExchangeState::Cancelled | ExchangeState::Interrupted => {
            connection.query_row(
                "SELECT occurred_at_ms FROM session_event WHERE session_id = ?1 AND exchange_id = ?2
                 AND kind = 'exchange_closed' ORDER BY event_id DESC LIMIT 1",
                params![owner.session_id, owner.exchange_id],
                |row| row.get(0),
            ).optional()?
        }
    };
    Ok(ToolClock {
        clock,
        running: state == ExchangeState::Running,
        completed_at_ms,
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

fn empty_output() -> OutputState {
    OutputState {
        stream_id: None,
        extent: Extent::from_output(&ToolOutputText::default()),
    }
}

fn output_state(connection: &Connection, owner: ToolOwner<'_>) -> Result<OutputState> {
    let row: Option<(String, String)> = connection.query_row(
        "SELECT stream_id, details FROM session_event WHERE session_id = ?1 AND exchange_id = ?2
         AND turn_id = ?3 AND item_id = ?4 AND kind = 'tool_output' ORDER BY event_id DESC LIMIT 1",
        params![owner.turn.session_id, owner.turn.exchange_id, owner.turn.turn_id, owner.item_id],
        |row| Ok((row.get(0)?, row.get(1)?)),
    ).optional()?;
    let Some((stream, details)) = row else {
        return Ok(empty_output());
    };
    Ok(OutputState {
        stream_id: Some(stream),
        extent: serde_json::from_str(&details)?,
    })
}

/// Read the latest output of a tool introduced at or before the visible boundary.
pub(in crate::storage::event_store) fn visit_output(
    connection: &Connection,
    exchange: &str,
    turn: &str,
    tool: &str,
    cutoff: i64,
    mut visit: impl FnMut(&str) -> Result<()>,
) -> Result<()> {
    const PAGE_CHARACTERS: usize = 4_000;
    let state = output_by_native_address(connection, exchange, turn, tool, cutoff)?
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
    cutoff: i64,
) -> Result<Option<OutputState>> {
    let turn = super::super::turn::request_id(connection, exchange, turn, cutoff)?;
    let owner: Option<(String, String, String)> = connection
        .query_row(
            "SELECT session_id, turn_id, item_id FROM session_event
         WHERE exchange_id = ?1 AND kind = 'tool_opened' AND turn_id = ?2
           AND json_extract(details, '$.native_item_id') = ?3 AND event_id <= ?4",
            params![exchange, turn, item, cutoff],
            |row| Ok((row.get(0)?, read_id(row, 1)?, row.get(2)?)),
        )
        .optional()?;
    owner
        .map(|(session, turn, id)| {
            output_state(
                connection,
                ToolOwner {
                    turn: TurnOwner {
                        session_id: &session,
                        exchange_id: exchange,
                        turn_id: &turn,
                    },
                    item_id: &id,
                },
            )
        })
        .transpose()
}

fn append_output(
    connection: &Connection,
    owner: ToolOwner<'_>,
    current: &OutputState,
    now: i64,
    offset: usize,
    text: &str,
    extent: &Extent,
) -> Result<()> {
    let stream = current.stream_id.as_deref().map_or_else(
        || std::borrow::Cow::Owned(uuid::Uuid::new_v4().to_string()),
        std::borrow::Cow::Borrowed,
    );
    owner.output_with_extent(
        connection,
        now,
        &stream,
        ToolOutput::Append { offset, text },
        Some(extent),
    )?;
    Ok(())
}

fn replace_output(
    connection: &Connection,
    owner: ToolOwner<'_>,
    current: &OutputState,
    now: i64,
    output: &ToolOutputText,
) -> Result<()> {
    let extent = Extent::from_output(output);
    if current.stream_id.is_some() && current.extent == extent {
        return Ok(());
    }
    owner.output_with_extent(
        connection,
        now,
        &uuid::Uuid::new_v4().to_string(),
        ToolOutput::Replace {
            previous_stream_id: current.stream_id.as_deref(),
            text: output,
        },
        Some(&extent),
    )?;
    Ok(())
}

#[cfg(test)]
mod tests;
