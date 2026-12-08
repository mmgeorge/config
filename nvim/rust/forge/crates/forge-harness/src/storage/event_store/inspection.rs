use std::path::Path;

use anyhow::{Context, Result};
use rusqlite::{Connection, params};

use crate::exchange::Exchange;

use super::{admission::read_id, exchange::hydrate, lineage, tool};

/// Visit each visible exchange in chronological order in the reader's snapshot.
pub(in crate::storage) fn exchanges(
    connection: &Connection,
    root: &Path,
    session: &str,
    mut visit: impl FnMut(&Exchange) -> Result<()>,
) -> Result<()> {
    let ranges = lineage::visible_ranges(connection, session)?;
    let mut statement = connection.prepare_cached(
        "SELECT exchange_id FROM session_event AS opened WHERE session_id = ?1
         AND kind = 'exchange_opened' AND event_id <= ?2
         AND NOT EXISTS (SELECT 1 FROM session_event AS retracted
             WHERE retracted.exchange_id = opened.exchange_id AND retracted.kind = 'exchange_retracted'
               AND retracted.event_id <= ?2)
         ORDER BY event_id",
    )?;
    for range in ranges.iter().rev() {
        let ids = statement
            .query_map(params![range.session_id, range.through_event_id], |row| {
                read_id(row, 0)
            })?;
        for id in ids {
            let exchange =
                hydrate::load_through(connection, &id?, Some(root), true, range.through_event_id)?
                    .context("visible exchange has no retained opening")?;
            visit(&exchange)?;
        }
    }
    Ok(())
}

/// Read an addressed exchange in the selected session's visible history.
pub(in crate::storage) fn exchange(
    connection: &Connection,
    root: &Path,
    session: &str,
    exchange: &str,
) -> Result<Option<Exchange>> {
    let Some((_, cutoff)) = lineage::visible_exchange(connection, session, exchange)? else {
        return Ok(None);
    };
    hydrate::load_through(connection, exchange, Some(root), true, cutoff)
}

/// Visit UTF-8 output ranges after verifying the originating tool's introduction.
pub(in crate::storage) fn output(
    connection: &Connection,
    session: &str,
    exchange: &str,
    turn: &str,
    tool: &str,
    visit: impl FnMut(&str) -> Result<()>,
) -> Result<()> {
    let (_, cutoff) = lineage::visible_exchange(connection, session, exchange)?
        .context("exchange does not belong to the selected session")?;
    tool::runtime::visit_output(connection, exchange, turn, tool, cutoff, visit)
}

#[cfg(test)]
mod tests {
    use forge_provider_api::{
        AgentMessageRole, ItemId, MessageClassification, ToolDescriptor, ToolOutcome,
        turn::{TurnCompletionReason, TurnOutcome},
    };

    use crate::{
        exchange::ExchangeState,
        turn::{MessageKind, MessageState, ToolKind, ToolOutputText},
    };

    use super::super::{
        exchange::{ExchangeOwner, Opening, OpeningInput, OpeningText},
        message::{self, MessageOwner, Placement},
        schema,
        tool::{ToolActivity, ToolFinish, ToolOpening, ToolOutput, ToolOwner},
        turn::{TurnFinish, TurnOwner, TurnTiming},
    };
    use super::*;

    #[test]
    fn fork_inspection_keeps_its_turn_cutoff_and_reads_late_tool_output() -> Result<()> {
        let mut connection = Connection::open_in_memory()?;
        schema::initialize_current(&mut connection)?;
        let transaction = connection.transaction()?;
        for session in ["source", "child", "unrelated"] {
            transaction.execute(
                "INSERT INTO session (id, workspace_path, name, session_type, provider, settings, deleted, created_at_ms, updated_at_ms)
                 VALUES (?1, '/workspace', 'Session', 0, 'codex', '{}', 0, 1, 1)",
                [session],
            )?;
        }
        let owner = ExchangeOwner {
            session_id: "source",
            exchange_id: "1",
        };
        owner.open_with_prompt(
            &transaction,
            1,
            &Opening {
                ordinal: 1,
                state: ExchangeState::Running,
                prompt_id: None,
                approval_mode: None,
                access_label: None,
                input: OpeningInput::UserText,
            },
            Some(OpeningText::Dispatched("Inspect the saved work")),
        )?;
        let first = started_turn(&transaction, "1", 2)?;
        let response = MessageOwner {
            turn: first,
            item_id: "first-message",
        };
        let text = "Visible response";
        response.open(
            &transaction,
            3,
            Placement::Message,
            &message::Opening {
                native_item_id: ItemId::new("first-message")?,
                kind: MessageKind::Assistant,
                classification: MessageClassification::Known(AgentMessageRole::Response),
                pending_check_ids: Vec::new(),
                body: message::BodyVersion {
                    byte_end: text.len(),
                },
            },
            text,
        )?;
        response.finish(&transaction, 4, MessageState::Completed)?;
        let inherited_tool = open_tool(&transaction, first, "visible-tool", 5)?;
        inherited_tool.activity(
            &transaction,
            5,
            ToolActivity::Foreground {
                started_active_ms: 5,
                observed_duration_ms: None,
            },
        )?;
        inherited_tool.activity(
            &transaction,
            6,
            ToolActivity::Background {
                started_active_ms: Some(5),
                observed_duration_ms: None,
            },
        )?;
        first.finish(
            &transaction,
            7,
            &TurnFinish {
                outcome: TurnOutcome::Completed {
                    stop_reason: TurnCompletionReason::Normal,
                },
                checkpoint_id: None,
                observed_duration_ms: Some(5),
                reported_duration_ms: None,
                cause: None,
            },
        )?;
        transaction.execute(
            "UPDATE session SET parent_id = 'source', session_type = 5 WHERE id = 'child'",
            [],
        )?;
        transaction.execute(
            "INSERT INTO fork (session_id, state, source_turn_id) VALUES ('child', 0, 1)",
            [],
        )?;
        let later = started_turn(&transaction, "2", 8)?;
        open_tool(&transaction, later, "hidden-tool", 9)?;
        let late_output = "café";
        inherited_tool.output(
            &transaction,
            10,
            "late-stream",
            ToolOutput::Append {
                offset: 0,
                text: late_output,
            },
        )?;
        let mut output_text = ToolOutputText::default();
        output_text.push_str(late_output);
        transaction.execute(
            "UPDATE session_event SET details = ?1 WHERE stream_id = 'late-stream'",
            [serde_json::json!({
                "bytes": output_text.len(),
                "characters": output_text.characters(),
                "digest": output_text.digest(),
                "hash_state": output_text.hash_state(),
            })
            .to_string()],
        )?;
        inherited_tool.finish(
            &transaction,
            11,
            &ToolFinish {
                outcome: ToolOutcome::Succeeded,
                observed_duration_ms: Some(5),
                cause: None,
            },
        )?;
        transaction.execute("UPDATE session SET deleted = 1 WHERE id = 'source'", [])?;

        let root = Path::new(".");
        let exchange =
            exchange(&transaction, root, "child", "1")?.context("missing inherited exchange")?;
        assert_eq!(exchange.prompt, "Inspect the saved work");
        assert_eq!(exchange.turn.len(), 1);
        assert_eq!(
            exchange.response().map(|(_, message)| message.text()),
            Some(text),
        );
        let turn = exchange.turn[0].id();
        assert_eq!(exchange.tools_for_turn(turn).count(), 1);
        let mut visited = String::new();
        output(&transaction, "child", "1", turn, "visible-tool", |text| {
            visited.push_str(text);
            Ok(())
        })?;
        assert_eq!(visited, late_output);
        assert!(
            output(
                &transaction,
                "child",
                "1",
                "1:turn:2",
                "hidden-tool",
                |_| Ok(())
            )
            .is_err()
        );
        assert!(
            output(
                &transaction,
                "unrelated",
                "1",
                turn,
                "visible-tool",
                |_| Ok(())
            )
            .is_err()
        );
        let mut exchange_ids = Vec::new();
        exchanges(&transaction, root, "child", |exchange| {
            exchange_ids.push(exchange.id.clone());
            Ok(())
        })?;
        assert_eq!(exchange_ids, ["1"]);
        Ok(())
    }

    fn started_turn<'turn>(
        connection: &Connection,
        id: &'turn str,
        started_at: i64,
    ) -> Result<TurnOwner<'turn>> {
        let turn = TurnOwner {
            session_id: "source",
            exchange_id: "1",
            turn_id: id,
        };
        turn.request(connection, started_at)?;
        turn.observe_timing(
            connection,
            started_at,
            TurnTiming {
                native_started_at_ms: Some(started_at),
                observed_duration_ms: None,
                access_label: None,
            },
        )?;
        Ok(turn)
    }

    fn open_tool<'tool>(
        connection: &Connection,
        turn: TurnOwner<'tool>,
        id: &'tool str,
        occurred_at: i64,
    ) -> Result<ToolOwner<'tool>> {
        let tool = ToolOwner { turn, item_id: id };
        tool.open(
            connection,
            occurred_at,
            &ToolOpening {
                native_item_id: ItemId::new(id)?,
                kind: ToolKind::CommandExecution,
                descriptor: ToolDescriptor {
                    name: "fixture".into(),
                    title: "Fixture tool".into(),
                    semantics: Default::default(),
                    arguments: forge_provider_api::InspectableArguments::new(
                        serde_json::Value::Null,
                    ),
                },
                runtime: None,
            },
        )?;
        Ok(tool)
    }
}
