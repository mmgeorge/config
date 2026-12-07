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
        for session in super::event_store::session::list_unowned(&self.connection)? {
            visit(session)?;
        }
        return Ok(());
    }

    pub(crate) fn session(&self, id: &str) -> Result<HarnessSession> {
        return super::event_store::session::load_projection(&self.connection, id, None)?
            .context("session does not exist");
    }

    /// Visit each conversation section while its original exchange is loaded.
    pub(crate) fn exchanges(
        &self,
        session: &HarnessSession,
        mut visit: impl FnMut(ConversationSection<'_>) -> Result<()>,
    ) -> Result<()> {
        return super::event_store::inspection::exchanges(
            &self.connection,
            &self.root,
            &session.id,
            |exchange| visit_sections(exchange, &mut visit),
        );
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
        return super::event_store::inspection::exchange(&self.connection, &self.root, session, id);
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
        return super::event_store::inspection::output(
            &self.connection,
            session,
            exchange,
            turn,
            tool,
            visit,
        );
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
