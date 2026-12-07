use super::decode_current_session;
use crate::{
    exchange::{ConversationSection, Exchange},
    session::HarnessSession,
};
use anyhow::{Context, Result, ensure};
use rusqlite::{OptionalExtension, params};
use std::path::{Path, PathBuf};

/// Reads committed history without initializing schemas, hydrating output, or acquiring ownership.
pub(crate) struct SessionReader {
    connection: super::database::HistoryConnection,
    root: PathBuf,
}

impl SessionReader {
    pub(crate) fn open(root: &Path) -> Result<Self> {
        let connection = super::database::HistoryConnection::read_only(root)?;
        connection.execute_batch("BEGIN DEFERRED")?;
        Ok(Self {
            connection,
            root: root.to_path_buf(),
        })
    }

    pub(crate) fn sessions(
        &self,
        mut visit: impl FnMut(HarnessSession) -> Result<()>,
    ) -> Result<()> {
        if self.connection.uses_event_history() {
            for session in super::event_store::session::list_unowned(&self.connection)? {
                visit(session)?;
            }
            return Ok(());
        }
        let mut statement = self
            .connection
            .prepare("SELECT payload FROM session_record ORDER BY updated_at_ms DESC,id")?;
        for row in statement.query_map([], |row| row.get::<_, String>(0))? {
            if let Some(session) = decode_current_session(&row?)? {
                visit(session)?;
            }
        }
        Ok(())
    }

    pub(crate) fn session(&self, id: &str) -> Result<HarnessSession> {
        if self.connection.uses_event_history() {
            return super::event_store::session::load_projection(&self.connection, id, None)?
                .context("session does not exist");
        }
        let payload: String = self
            .connection
            .query_row(
                "SELECT payload FROM session_record WHERE id=?1",
                [id],
                |row| row.get(0),
            )
            .optional()?
            .context("session does not exist")?;
        decode_current_session(&payload)?.context("session has an incompatible format")
    }

    /// Visit each conversation section while its original exchange is loaded.
    pub(crate) fn exchanges(
        &self,
        session: &HarnessSession,
        mut visit: impl FnMut(ConversationSection<'_>) -> Result<()>,
    ) -> Result<()> {
        if self.connection.uses_event_history() {
            return super::event_store::inspection::exchanges(
                &self.connection,
                &self.root,
                &session.id,
                |exchange| visit_sections(exchange, &mut visit),
            );
        }
        let mut statement = self.connection.prepare(
            "SELECT payload FROM exchange_record WHERE session_id=?1 AND agent_id=?2 ORDER BY ordinal,id",
        )?;
        for row in statement.query_map(params![session.id, session.primary_agent_id], |row| {
            row.get::<_, String>(0)
        })? {
            let exchange = super::history_message::decode(&self.connection, &row?)?;
            visit_sections(&exchange, &mut visit)?;
        }
        Ok(())
    }

    pub(crate) fn exchange(&self, session: &str, id: &str) -> Result<Exchange> {
        if let Some(exchange) = self.exchange_history(session, id)? {
            if let Some(section) = exchange
                .conversation_sections()
                .and_then(|mut sections| sections.next())
            {
                return Ok(section.snapshot());
            }
            return Ok(exchange);
        }
        if let Some((owner, input_id)) = id.split_once(":follow-up:")
            && let Some(exchange) = self.exchange_history(session, owner)?
        {
            return exchange
                .conversation_sections()
                .and_then(|mut sections| {
                    sections.find(|section| section.starts_with_input(input_id))
                })
                .map(|section| section.snapshot())
                .context("follow-up does not belong to the selected exchange");
        }
        anyhow::bail!("exchange does not belong to the selected session")
    }

    fn exchange_history(&self, session: &str, id: &str) -> Result<Option<Exchange>> {
        if self.connection.uses_event_history() {
            return super::event_store::inspection::exchange(
                &self.connection,
                &self.root,
                session,
                id,
            );
        }
        let payload: Option<String> = self
            .connection
            .query_row(
                "SELECT payload FROM exchange_record WHERE session_id=?1 AND id=?2",
                params![session, id],
                |row| row.get(0),
            )
            .optional()?;
        payload
            .map(|payload| super::history_message::decode(&self.connection, &payload))
            .transpose()
    }

    pub(crate) fn task(&self, session: &HarnessSession) -> Result<serde_json::Value> {
        let Some(task) = &session.active_task else {
            return Ok(serde_json::Value::Null);
        };
        Ok(
            serde_json::json!({"revision":task.revision,"kind":task.kind(),"status":task.status(),"title":task.title()}),
        )
    }

    pub(crate) fn output(
        &self,
        session: &str,
        exchange: &str,
        turn: &str,
        tool: &str,
        mut visit: impl FnMut(&str) -> Result<()>,
    ) -> Result<()> {
        if self.connection.uses_event_history() {
            return super::event_store::inspection::output(
                &self.connection,
                session,
                exchange,
                turn,
                tool,
                visit,
            );
        }
        let mut statement = self.connection.prepare(
            "SELECT byte_offset,length(cast(output AS BLOB)) FROM tool_output_chunk
             WHERE exchange_id=?1 AND turn_id=?2 AND tool_id=?3 ORDER BY byte_offset",
        )?;
        let mut expected = 0i64;
        for row in statement.query_map(params![exchange, turn, tool], |row| {
            Ok((row.get::<_, i64>(0)?, row.get::<_, i64>(1)?))
        })? {
            let (byte_offset, bytes) = row?;
            ensure!(
                byte_offset == expected,
                "tool output has discontinuous stored chunks"
            );
            expected = expected
                .checked_add(bytes)
                .context("tool output offset overflow")?;
            let mut offset = 0i64;
            while offset < bytes {
                let window: Vec<u8> = self.connection.query_row(
                    "SELECT substr(cast(output AS BLOB),?5,16003) FROM tool_output_chunk
                     WHERE exchange_id=?1 AND turn_id=?2 AND tool_id=?3 AND byte_offset=?4",
                    params![exchange, turn, tool, byte_offset, offset + 1],
                    |row| row.get(0),
                )?;
                let valid = match std::str::from_utf8(&window) {
                    Ok(text) => text.len(),
                    Err(error) if error.error_len().is_none() => error.valid_up_to(),
                    Err(error) => return Err(error).context("stored tool output is not UTF-8"),
                };
                ensure!(valid > 0, "stored output ended inside a UTF-8 character");
                offset += valid as i64;
                visit(std::str::from_utf8(&window[..valid])?)?;
            }
        }
        Ok(())
    }
}

fn visit_sections(
    exchange: &Exchange,
    visit: &mut impl FnMut(ConversationSection<'_>) -> Result<()>,
) -> Result<()> {
    if let Some(sections) = exchange.conversation_sections() {
        for section in sections {
            visit(section)?;
        }
        return Ok(());
    }
    visit(ConversationSection::whole(exchange))
}
