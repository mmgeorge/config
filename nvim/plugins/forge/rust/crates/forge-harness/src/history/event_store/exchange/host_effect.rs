use super::super::{checkpoint::EditsSummary, exchange_summary};
use super::ExchangeOwner;
use crate::error::{Context, Result, ensure};
use crate::{
    history::objects::ObjectStore,
    session::provider::ScopeOwner,
    session::tools::lsp::HostFileChange,
    session::{Exchange, HistoryDisposition, HostFileChangeEdit, ProviderDiffBuilder},
};
use forge_history::exchange::host_effect;
pub(in crate::history::event_store) use host_effect::read_saved;
use rusqlite::Connection;

/// Commit one prepared host callback under its original invocation and exchange.
pub(in crate::history) fn record(
    connection: &Connection,
    objects: &ObjectStore,
    exchange: &Exchange,
    edit: HostFileChangeEdit,
    occurred_at_ms: i64,
) -> Result<()> {
    if exchange.is_finished() {
        host_effect::require_current(connection, exchange)?;
    }
    write(connection, objects, exchange, edit, occurred_at_ms)?;
    if exchange.is_finished() && matches!(edit, HostFileChangeEdit::Append { .. }) {
        exchange_summary::refresh_closed(
            connection,
            ExchangeOwner {
                session_id: &exchange.session_id,
                exchange_id: &exchange.id,
            },
        )?;
    }
    Ok(())
}

/// Write a prepared host callback as part of an exchange close transaction.
pub(in crate::history::event_store) fn write(
    connection: &Connection,
    objects: &ObjectStore,
    exchange: &Exchange,
    edit: HostFileChangeEdit,
    occurred_at_ms: i64,
) -> Result<()> {
    ensure!(
        !connection.is_autocommit(),
        "host file effect requires a transaction"
    );
    let position = edit.position();
    let change = exchange
        .host_file_changes
        .get(position)
        .context("missing staged host file change")?;
    let owner = change.scope.owner();
    ensure!(
        owner.session_id().as_str() == exchange.session_id
            && owner.agent_id().as_str() == exchange.agent_id
            && change.scope.exchange_id.as_str() == exchange.id
            && exchange.disposition() == HistoryDisposition::Current,
        "host file effect crosses original exchange ownership"
    );
    host_effect::write(connection, objects, exchange, edit, occurred_at_ms, heading)
        .map_err(crate::HarnessError::from)
}

fn heading(change: &HostFileChange) -> Option<String> {
    let patch = ProviderDiffBuilder::build_changes(&change.changes)?;
    match EditsSummary::from_patch(&patch) {
        EditsSummary::Compared {
            files,
            additions,
            deletions,
        } if files != 0 => {
            let unit = if files == 1 { "file" } else { "files" };
            Some(format!(
                "Host file changes {files} {unit} +{additions} -{deletions}"
            ))
        }
        EditsSummary::Unavailable { reason, .. } => {
            Some(format!("Host file changes: preview unavailable ({reason})"))
        }
        EditsSummary::Compared { .. } => None,
    }
}
