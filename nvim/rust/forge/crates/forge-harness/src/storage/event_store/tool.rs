use anyhow::{Context, Result, ensure};
use forge_provider_api::{
    ItemId, ProviderChangeSet, ToolDescriptor, ToolOutcome, tool::ToolSemantics,
};
use rusqlite::{Connection, OptionalExtension, params};
use serde::{Deserialize, Serialize};

use crate::turn::ToolKind;

use super::{
    activity::{self, Activity, StreamRange, write as display_write},
    admission::{read_id, row_id},
    content,
    turn::{InterruptionCause, TurnOwner},
};

pub(super) mod changes;
pub(in crate::storage) mod runtime;
pub(super) mod timeout;

/// Describe a tool at its fixed introduction in the exchange history.
#[derive(Deserialize, Serialize)]
pub(super) struct ToolOpening {
    pub(super) native_item_id: ItemId,
    pub(super) kind: ToolKind,
    pub(super) descriptor: ToolDescriptor,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub(super) runtime: Option<runtime::Snapshot>,
}

/// Track execution and timing independently of the text a tool has produced.
#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(tag = "state", rename_all = "snake_case")]
pub(super) enum ToolActivity {
    /// Execution has been observed under the active exchange clock.
    Foreground {
        started_active_ms: u64,
        observed_duration_ms: Option<u64>,
    },
    /// Execution may continue while its exchange is closed.
    Background {
        started_active_ms: Option<u64>,
        observed_duration_ms: Option<u64>,
    },
}

/// Preserve the operation result and the last measured execution time.
#[derive(Debug, Deserialize, PartialEq, Serialize)]
pub(super) struct ToolFinish {
    pub(super) outcome: ToolOutcome,
    pub(super) observed_duration_ms: Option<u64>,
    pub(super) cause: Option<InterruptionCause>,
}

#[derive(Serialize)]
struct FinishObservation<'finish> {
    #[serde(flatten)]
    finish: &'finish ToolFinish,
    completion_output: Option<&'finish StreamRange>,
}

/// Find updates through their original tool opening even after its turn settles.
#[derive(Clone, Copy, Debug)]
pub(super) struct ToolOwner<'tool> {
    pub(super) turn: TurnOwner<'tool>,
    pub(super) item_id: &'tool str,
}

/// Distinguish extension of a committed stream from a new authoritative snapshot.
pub(super) enum ToolOutput<'text> {
    /// Append at an exact byte boundary on the selected stream.
    Append { offset: usize, text: &'text str },
    /// Change the selected stream, including when the replacement is empty.
    Replace {
        previous_stream_id: Option<&'text str>,
        text: &'text str,
    },
}

#[derive(Clone, Copy)]
enum Update<'tool> {
    Metadata(&'tool ToolDescriptor),
    Activity(ToolActivity),
    Finish(&'tool ToolFinish),
}

impl ToolOwner<'_> {
    /// Place one tool under the original admitted turn.
    pub(super) fn open(
        self,
        connection: &Connection,
        occurred_at_ms: i64,
        opening: &ToolOpening,
    ) -> Result<i64> {
        self.ensure_write(connection)?;
        let details = serde_json::to_string(opening)?;
        if let Some((event_id, exchange_id, turn_id, previous)) = connection
            .query_row(
                "SELECT event_id, exchange_id, turn_id, details FROM session_event
             WHERE session_id = ?1 AND item_id = ?2 AND kind = 'tool_opened'",
                params![self.turn.session_id, self.item_id],
                |row| {
                    Ok((
                        row.get::<_, i64>(0)?,
                        read_id(row, 1)?,
                        read_id(row, 2)?,
                        row.get::<_, String>(3)?,
                    ))
                },
            )
            .optional()?
        {
            ensure!(
                exchange_id == self.turn.exchange_id
                    && turn_id == self.turn.turn_id
                    && previous == details,
                "conflicting opening for tool {}",
                self.item_id
            );
            return Ok(event_id);
        }

        let event_id = connection.query_row(
            "INSERT INTO session_event (session_id, exchange_id, turn_id, item_id, kind, occurred_at_ms, details)
             SELECT session_id, exchange_id, turn_id, ?4, 'tool_opened', ?5, ?6
             FROM session_event WHERE session_id = ?1 AND exchange_id = ?2 AND turn_id = ?3
                 AND kind = 'turn_requested'
                 AND NOT EXISTS (SELECT 1 FROM session_event WHERE turn_id = ?3 AND kind = 'turn_finished')
             RETURNING event_id",
            params![self.turn.session_id, self.turn.exchange_id, self.turn.turn_id, self.item_id, occurred_at_ms, details],
            |row| row.get(0),
        ).optional()?.with_context(|| format!("tool {} has no executing turn", self.item_id))?;
        display_write::tool(
            connection,
            self.display_owner()?,
            display_write::Introduction {
                position: super::transcript::SourcePosition::at(event_id),
                display_at_ms: occurred_at_ms,
            },
            &activity::ToolCall {
                item_id: opening.native_item_id.as_str().to_owned(),
                kind: opening.kind,
                title: opening.descriptor.title.clone(),
                command_shell: descriptor_shell(&opening.descriptor).map(str::to_owned),
                outcome: None,
                outcome_diagnostic: None,
                duration_ms: None,
                output: None,
                file_changes: None,
            },
        )?;
        Ok(event_id)
    }

    /// Record a revised descriptor without moving the tool or its output.
    pub(super) fn metadata(
        self,
        connection: &Connection,
        occurred_at_ms: i64,
        descriptor: &ToolDescriptor,
    ) -> Result<i64> {
        self.update(connection, occurred_at_ms, Update::Metadata(descriptor))
    }

    /// Record a positive execution or backgrounding observation.
    pub(super) fn activity(
        self,
        connection: &Connection,
        occurred_at_ms: i64,
        activity: ToolActivity,
    ) -> Result<i64> {
        self.update(connection, occurred_at_ms, Update::Activity(activity))
    }

    /// Read the latest committed execution timing without inspecting output chunks.
    pub(super) fn observed_duration(self, connection: &Connection) -> Result<Option<u64>> {
        let activity: Option<String> = connection
            .query_row(
                "SELECT details FROM session_event WHERE session_id = ?1 AND exchange_id = ?2
                 AND turn_id = ?3 AND item_id = ?4 AND kind = 'tool_state_changed'
             ORDER BY event_id DESC LIMIT 1",
                params![
                    self.turn.session_id,
                    self.turn.exchange_id,
                    self.turn.turn_id,
                    self.item_id
                ],
                |row| row.get(0),
            )
            .optional()?;
        let activity = activity
            .as_deref()
            .map(serde_json::from_str::<ToolActivity>)
            .transpose()?;
        Ok(activity.and_then(|activity| match activity {
            ToolActivity::Foreground {
                observed_duration_ms,
                ..
            }
            | ToolActivity::Background {
                observed_duration_ms,
                ..
            } => observed_duration_ms,
        }))
    }

    /// Record the native file observations under their original operation.
    pub(super) fn changes(
        self,
        connection: &Connection,
        occurred_at_ms: i64,
        changes: &ProviderChangeSet,
    ) -> Result<i64> {
        self.ensure_write(connection)?;
        self.opening_id(connection)?;
        changes::record(connection, self, occurred_at_ms, changes)
    }

    /// Freeze the execution outcome while leaving the output stream readable and appendable.
    pub(super) fn finish(
        self,
        connection: &Connection,
        occurred_at_ms: i64,
        finish: &ToolFinish,
    ) -> Result<i64> {
        ensure!(
            finish.cause.is_none()
                || matches!(
                    finish.outcome,
                    ToolOutcome::Interrupted | ToolOutcome::Cancelled
                ),
            "tool interruption cause requires an interrupted or cancelled outcome"
        );
        self.update(connection, occurred_at_ms, Update::Finish(finish))
    }

    /// Commit output and its event together. An exact append retry writes neither again.
    pub(super) fn output(
        self,
        connection: &Connection,
        occurred_at_ms: i64,
        stream_id: &str,
        change: ToolOutput<'_>,
    ) -> Result<content::AppendDisposition> {
        self.output_with_extent(connection, occurred_at_ms, stream_id, change, None)
    }

    fn output_with_extent(
        self,
        connection: &Connection,
        occurred_at_ms: i64,
        stream_id: &str,
        change: ToolOutput<'_>,
        extent: Option<&runtime::Extent>,
    ) -> Result<content::AppendDisposition> {
        self.ensure_write(connection)?;
        self.opening_id(connection)?;
        ensure!(
            !stream_id.trim().is_empty(),
            "tool output stream identity is empty"
        );
        let current: Option<String> = connection
            .query_row(
                "SELECT stream_id FROM session_event WHERE session_id = ?1 AND item_id = ?2
                 AND kind = 'tool_output' ORDER BY event_id DESC LIMIT 1",
                params![self.turn.session_id, self.item_id],
                |row| row.get(0),
            )
            .optional()?;
        let is_new_stream = current.as_deref() != Some(stream_id);
        if is_new_stream {
            let already_used: bool = connection.query_row(
                "SELECT EXISTS(SELECT 1 FROM session_event WHERE stream_id = ?1)",
                [stream_id],
                |row| row.get(0),
            )?;
            ensure!(
                !already_used,
                "tool output stream {stream_id} already belongs to a previous output"
            );
        }

        let (disposition, end_byte) = match change {
            ToolOutput::Append { offset, text } => {
                ensure!(
                    current.is_none() || !is_new_stream,
                    "append targets an obsolete tool output stream"
                );
                let end_byte = offset
                    .checked_add(text.len())
                    .context("tool output byte end overflow")?;
                (
                    content::append(connection, stream_id, offset, text)?,
                    end_byte,
                )
            }
            ToolOutput::Replace {
                previous_stream_id,
                text,
            } => {
                ensure!(
                    is_new_stream && current.as_deref() == previous_stream_id,
                    "replacement targets an obsolete tool output stream"
                );
                let disposition = if text.is_empty() {
                    content::AppendDisposition::Written
                } else {
                    let result = content::append(connection, stream_id, 0, text)?;
                    ensure!(
                        result == content::AppendDisposition::Written,
                        "replacement stream already has content"
                    );
                    result
                };
                (disposition, text.len())
            }
        };
        if disposition == content::AppendDisposition::Written {
            let details = extent.map(serde_json::to_string).transpose()?;
            self.insert(
                connection,
                occurred_at_ms,
                "tool_output",
                details.as_deref(),
                Some(stream_id),
            )?;
            let native_item_id = self.native_item_id(connection)?;
            display_write::tool_output(
                connection,
                self.display_owner()?,
                &native_item_id,
                Some(&StreamRange {
                    stream_id: stream_id.to_owned(),
                    end_byte,
                }),
            )?;
        }
        Ok(disposition)
    }

    fn update(
        self,
        connection: &Connection,
        occurred_at_ms: i64,
        update: Update<'_>,
    ) -> Result<i64> {
        self.ensure_write(connection)?;
        self.opening_id(connection)?;
        if matches!(update, Update::Activity(_) | Update::Finish(_)) {
            let finished: Option<(i64, String)> = connection.query_row(
                "SELECT event_id, details FROM session_event WHERE session_id = ?1 AND item_id = ?2
                     AND kind = 'tool_finished' ORDER BY event_id DESC LIMIT 1",
                params![self.turn.session_id, self.item_id],
                |row| Ok((row.get(0)?, row.get(1)?)),
            ).optional()?;
            if let Some((event_id, existing)) = finished {
                ensure!(
                    matches!(update, Update::Finish(finish) if *finish == serde_json::from_str::<ToolFinish>(&existing)?),
                    "tool {} already settled",
                    self.item_id
                );
                return Ok(event_id);
            }
        }
        let row = self.display_row(connection)?;
        let Activity::Tool(mut tool) = row.activity else {
            unreachable!("tool display reader supplies only tools");
        };
        let (kind, details) = match update {
            Update::Metadata(descriptor) => {
                tool.title.clone_from(&descriptor.title);
                tool.command_shell = descriptor_shell(descriptor).map(str::to_owned);
                ("tool_metadata_changed", serde_json::to_string(descriptor)?)
            }
            Update::Activity(activity) => {
                tool.duration_ms = match activity {
                    ToolActivity::Foreground {
                        observed_duration_ms,
                        ..
                    }
                    | ToolActivity::Background {
                        observed_duration_ms,
                        ..
                    } => observed_duration_ms,
                };
                ("tool_state_changed", serde_json::to_string(&activity)?)
            }
            Update::Finish(finish) => {
                set_display_outcome(&mut tool, finish);
                if let Some(timeout) = timeout::for_item(
                    connection,
                    super::exchange::ExchangeOwner {
                        session_id: self.turn.session_id,
                        exchange_id: self.turn.exchange_id,
                    },
                    self.item_id,
                    i64::MAX,
                )? {
                    tool.outcome = Some(activity::ToolOutcome::Failed);
                    tool.outcome_diagnostic =
                        Some(crate::buffer::tool_outcome::timeout_line(&timeout));
                }
                (
                    "tool_finished",
                    serde_json::to_string(&FinishObservation {
                        finish,
                        completion_output: tool.output.as_ref(),
                    })?,
                )
            }
        };
        let event_id = self.insert(connection, occurred_at_ms, kind, Some(&details), None)?;
        display_write::tool(
            connection,
            self.display_owner()?,
            display_write::Introduction {
                position: row.position,
                display_at_ms: row.display_at_ms,
            },
            &tool,
        )?;
        Ok(event_id)
    }

    /// Update the saved tool heading for a committed runtime metadata snapshot.
    fn display_metadata(self, connection: &Connection, descriptor: &ToolDescriptor) -> Result<()> {
        let row = self.display_row(connection)?;
        let Activity::Tool(mut tool) = row.activity else {
            unreachable!("tool display reader supplies only tools");
        };
        tool.title.clone_from(&descriptor.title);
        tool.command_shell = descriptor_shell(descriptor).map(str::to_owned);
        display_write::tool(
            connection,
            self.display_owner()?,
            display_write::Introduction {
                position: row.position,
                display_at_ms: row.display_at_ms,
            },
            &tool,
        )?;
        Ok(())
    }

    fn display_owner(self) -> Result<display_write::TurnOwner> {
        Ok(display_write::TurnOwner {
            exchange_id: row_id(self.turn.exchange_id)?,
            turn_id: row_id(self.turn.turn_id)?,
        })
    }

    fn native_item_id(self, connection: &Connection) -> Result<String> {
        Ok(connection.query_row(
            "SELECT json_extract(details, '$.native_item_id') FROM session_event
             WHERE session_id = ?1 AND exchange_id = ?2 AND turn_id = ?3
               AND item_id = ?4 AND kind = 'tool_opened'",
            params![
                self.turn.session_id,
                self.turn.exchange_id,
                self.turn.turn_id,
                self.item_id
            ],
            |row| row.get(0),
        )?)
    }

    fn display_row(self, connection: &Connection) -> Result<activity::ActivityRow> {
        let native_item_id = self.native_item_id(connection)?;
        activity::tool(connection, row_id(self.turn.turn_id)?, &native_item_id)?
            .context("tool has no committed display row")
    }

    fn opening_id(self, connection: &Connection) -> Result<i64> {
        connection
            .query_row(
                "SELECT event_id FROM session_event WHERE session_id = ?1 AND exchange_id = ?2
                 AND turn_id = ?3 AND item_id = ?4 AND kind = 'tool_opened'",
                params![
                    self.turn.session_id,
                    self.turn.exchange_id,
                    self.turn.turn_id,
                    self.item_id
                ],
                |row| row.get(0),
            )
            .optional()?
            .with_context(|| format!("tool {} has no admitted owner", self.item_id))
    }

    fn insert(
        self,
        connection: &Connection,
        occurred_at_ms: i64,
        kind: &str,
        details: Option<&str>,
        stream_id: Option<&str>,
    ) -> Result<i64> {
        let event_id = connection.query_row(
            "INSERT INTO session_event (session_id, exchange_id, turn_id, item_id, kind, occurred_at_ms, details, stream_id)
             VALUES (?1, ?2, ?3, ?4, ?5, ?6, ?7, ?8) RETURNING event_id",
            params![self.turn.session_id, self.turn.exchange_id, self.turn.turn_id, self.item_id, kind, occurred_at_ms, details, stream_id],
            |row| row.get(0),
        )?;
        Ok(event_id)
    }

    fn ensure_write(self, connection: &Connection) -> Result<()> {
        ensure!(
            !connection.is_autocommit(),
            "tool events require a write transaction"
        );
        ensure!(
            !self.item_id.trim().is_empty(),
            "tool item identity is empty"
        );
        Ok(())
    }
}

/// Persist the same host approval and timeout diagnostics that the live tool renderer uses.
pub(super) fn retain_host_diagnostics(
    connection: &Connection,
    exchange: &crate::exchange::Exchange,
) -> Result<()> {
    ensure!(
        !connection.is_autocommit(),
        "tool diagnostics require an owner transaction"
    );
    if exchange.approval_resolution.is_empty() && exchange.tool_timeout.is_empty() {
        return Ok(());
    }
    let exchange_id = row_id(&exchange.id)?;
    for (turn, tool) in exchange.tools() {
        let call = crate::exchange::ThoughtCall {
            id: &tool.id,
            turn,
            tool,
        };
        let Some(diagnostic) = crate::buffer::tool_outcome::outcome_line(exchange, &call) else {
            continue;
        };
        let turn_id = row_id(turn.provider().scope.turn_id.as_str())?;
        connection.execute(
            "UPDATE tool_call SET outcome_diagnostic = ?4,
                outcome = CASE WHEN ?5 THEN 1 ELSE outcome END
             WHERE exchange_id = ?1 AND turn_id = ?2 AND item_id = ?3",
            params![
                exchange_id,
                turn_id,
                tool.id,
                diagnostic,
                crate::buffer::tool_outcome::timed_out(exchange, &call).is_some(),
            ],
        )?;
    }
    Ok(())
}

fn descriptor_shell(descriptor: &ToolDescriptor) -> Option<&str> {
    match &descriptor.semantics {
        ToolSemantics::Command { shell, .. } => shell.as_deref(),
        ToolSemantics::Other | ToolSemantics::Read { .. } => None,
    }
}

fn set_display_outcome(tool: &mut activity::ToolCall, finish: &ToolFinish) {
    tool.outcome = Some(match finish.outcome {
        ToolOutcome::Succeeded => activity::ToolOutcome::Succeeded,
        ToolOutcome::Failed { .. } => activity::ToolOutcome::Failed,
        ToolOutcome::Denied { .. } => activity::ToolOutcome::Denied,
        ToolOutcome::Cancelled => activity::ToolOutcome::Cancelled,
        ToolOutcome::Interrupted => activity::ToolOutcome::Interrupted,
    });
    tool.outcome_diagnostic = crate::buffer::tool_outcome::native_outcome_line(&finish.outcome);
    tool.duration_ms = finish.observed_duration_ms;
}

#[cfg(test)]
mod tests {
    use forge_provider_api::InspectableArguments;
    use serde_json::Value;

    use super::*;

    #[test]
    fn late_and_replaced_output_keep_the_original_tool_placement() -> Result<()> {
        let mut connection = Connection::open_in_memory()?;
        super::super::schema::initialize_current(&mut connection)?;
        let transaction = connection.transaction()?;
        transaction.execute_batch(
            "INSERT INTO session (id, workspace_path, name, session_type, provider, settings, deleted, created_at_ms, updated_at_ms)
             VALUES ('source', '/workspace', 'Source', 0, 'codex', '{}', 0, 1, 1);
             INSERT INTO exchange (id, session_id, state, opened_at_ms, opening_kind)
             VALUES (1, 'source', 1, 1, 0);
             INSERT INTO turn (id, exchange_id, state, provider, requested_at_ms) VALUES (1, 1, 1, 'codex', 1);
             INSERT INTO session_event (session_id, exchange_id, turn_id, kind, occurred_at_ms)
             VALUES ('source', 1, 1, 'turn_requested', 1);",
        )?;
        let turn = TurnOwner {
            session_id: "source",
            exchange_id: "1",
            turn_id: "1",
        };
        let tool = ToolOwner {
            turn,
            item_id: "tool",
        };
        let mut descriptor = ToolDescriptor {
            name: "read".to_owned(),
            title: "Read".to_owned(),
            semantics: Default::default(),
            arguments: InspectableArguments::new(Value::Null),
        };
        let opening = ToolOpening {
            native_item_id: ItemId::new("native-tool")?,
            kind: ToolKind::ToolCall,
            descriptor: descriptor.clone(),
            runtime: None,
        };
        let opening_id = tool.open(&transaction, 2, &opening)?;
        tool.activity(
            &transaction,
            3,
            ToolActivity::Foreground {
                started_active_ms: 1,
                observed_duration_ms: None,
            },
        )?;
        tool.activity(
            &transaction,
            4,
            ToolActivity::Background {
                started_active_ms: Some(1),
                observed_duration_ms: Some(1),
            },
        )?;
        let first = tool.output(
            &transaction,
            5,
            "initial",
            ToolOutput::Append {
                offset: 0,
                text: "old",
            },
        )?;
        assert_eq!(first, content::AppendDisposition::Written);
        let finish = ToolFinish {
            outcome: ToolOutcome::Succeeded,
            observed_duration_ms: Some(3),
            cause: None,
        };
        let finish_id = tool.finish(&transaction, 6, &finish)?;
        assert_eq!(tool.finish(&transaction, 7, &finish)?, finish_id);
        assert!(
            tool.activity(
                &transaction,
                7,
                ToolActivity::Foreground {
                    started_active_ms: 2,
                    observed_duration_ms: None,
                }
            )
            .is_err()
        );
        let append = tool.output(
            &transaction,
            8,
            "initial",
            ToolOutput::Append {
                offset: 3,
                text: " output",
            },
        )?;
        assert_eq!(append, content::AppendDisposition::Written);
        let replay = tool.output(
            &transaction,
            8,
            "initial",
            ToolOutput::Append {
                offset: 3,
                text: " output",
            },
        )?;
        assert_eq!(replay, content::AppendDisposition::Replayed);
        descriptor.title = "Read workspace file".to_owned();
        tool.metadata(&transaction, 9, &descriptor)?;
        tool.changes(&transaction, 9, &ProviderChangeSet::default())?;
        tool.output(
            &transaction,
            10,
            "replacement",
            ToolOutput::Replace {
                previous_stream_id: Some("initial"),
                text: "",
            },
        )?;
        assert!(
            tool.output(
                &transaction,
                11,
                "initial",
                ToolOutput::Append {
                    offset: 10,
                    text: "late"
                }
            )
            .is_err()
        );

        let mut statement = transaction.prepare(
            "SELECT event_id, kind, stream_id FROM session_event WHERE item_id = 'tool' ORDER BY event_id",
        )?;
        let events: Vec<(i64, String, Option<String>)> = statement
            .query_map([], |row| Ok((row.get(0)?, row.get(1)?, row.get(2)?)))?
            .collect::<rusqlite::Result<_>>()?;
        assert_eq!(events.first().map(|event| event.0), Some(opening_id));
        let output_streams: Vec<&str> = events
            .iter()
            .filter_map(|event| event.2.as_deref())
            .collect();
        assert_eq!(output_streams, ["initial", "initial", "replacement"]);
        assert_eq!(
            content::read_characters(&transaction, "initial", 0, 10)?.content,
            "old output"
        );
        assert_eq!(
            content::read_characters(&transaction, "replacement", 0, 1)?.content,
            ""
        );
        let pin: String = transaction.query_row(
            "SELECT json_extract(details, '$.completion_output') FROM session_event WHERE event_id = ?1",
            [finish_id],
            |row| row.get(0),
        )?;
        assert_eq!(
            serde_json::from_str::<StreamRange>(&pin)?,
            StreamRange {
                stream_id: "initial".to_owned(),
                end_byte: 3
            },
        );
        let row =
            activity::tool(&transaction, 1, "native-tool")?.context("saved tool is missing")?;
        assert_eq!(row.position.event_id, opening_id);
        let Activity::Tool(saved) = row.activity else {
            panic!("activity is not a tool");
        };
        assert_eq!(
            saved.output,
            Some(StreamRange {
                stream_id: "replacement".to_owned(),
                end_byte: 0
            }),
        );
        assert_eq!(saved.title, "Read workspace file");
        Ok(())
    }
}
