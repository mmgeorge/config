//! Query active Background conversations without loading their task history.
use super::{SessionType, row::read_json};
use crate::state_code::StateCode;
use anyhow::Result;
use rusqlite::{Connection, params};
use serde::de::DeserializeOwned;

pub struct BackgroundSession<Settings> {
    pub id: String,
    pub workspace: String,
    pub name: String,
    pub provider: String,
    pub settings: Settings,
    pub updated_at_ms: i64,
}

/// List the active Background conversations saved in the workspace, newest activity first.
pub fn background_catalog<Settings: DeserializeOwned>(
    connection: &Connection,
    workspace: &str,
) -> Result<Vec<BackgroundSession<Settings>>> {
    let mut statement = connection.prepare_cached(
        "SELECT id, workspace_path, name, provider, settings, updated_at_ms
         FROM session WHERE workspace_path = ?1 AND session_type = ?2 AND deleted = 0
         ORDER BY updated_at_ms DESC, id DESC",
    )?;
    let sessions = statement.query_map(
        params![workspace, StateCode(SessionType::Background)],
        |row| {
            let settings: Settings = read_json(4, &row.get::<_, String>(4)?)?;
            Ok(BackgroundSession {
                id: row.get(0)?,
                workspace: row.get(1)?,
                name: row.get(2)?,
                provider: row.get(3)?,
                settings,
                updated_at_ms: row.get(5)?,
            })
        },
    )?;
    Ok(sessions.collect::<rusqlite::Result<_>>()?)
}
