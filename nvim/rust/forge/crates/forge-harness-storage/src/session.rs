//! Decode persisted session creation and fork lifecycle records.
use crate::state_code::{StateCode, StoredState, UnknownStateCode};

pub mod background;
pub mod configuration;
pub mod metadata;
pub mod observation;
pub mod record;
pub mod row;
pub mod subagent;

/// Identify how a session was created and retain its immediate source or spawning session.
#[derive(Clone, Debug, Eq, PartialEq)]
pub enum SessionParent {
    Conversation,
    Aside(String),
    Background,
    Subagent(String),
    Fork(String),
    InlineDiscussion(Option<String>),
}

#[derive(Clone, Copy)]
pub enum SessionType {
    Conversation,
    Aside,
    Background,
    Subagent,
    Fork,
    InlineDiscussion,
}

/// Identify a persisted fork lifecycle state without decoding its preparation.
#[derive(Clone, Copy)]
pub enum ForkState {
    Ready,
    WaitingForTurn,
    TurnUnavailable,
    Preparing,
    Failed,
    ReadyCopied,
}

impl SessionParent {
    /// Decode the persisted creation type and validate its parent relationship.
    pub fn decode(
        row: &rusqlite::Row<'_>,
        kind_column: usize,
        parent_column: usize,
    ) -> rusqlite::Result<Self> {
        let StateCode(kind) = row.get::<_, StateCode<SessionType>>(kind_column)?;
        let parent = row.get(parent_column)?;
        match (kind, parent) {
            (SessionType::Conversation, None) => Ok(Self::Conversation),
            (SessionType::Background, None) => Ok(Self::Background),
            (SessionType::Aside, Some(parent)) => Ok(Self::Aside(parent)),
            (SessionType::Subagent, Some(parent)) => Ok(Self::Subagent(parent)),
            (SessionType::Fork, Some(parent)) => Ok(Self::Fork(parent)),
            (SessionType::InlineDiscussion, parent) => Ok(Self::InlineDiscussion(parent)),
            _ => Err(rusqlite::Error::FromSqlConversionFailure(
                parent_column,
                rusqlite::types::Type::Text,
                std::io::Error::new(
                    std::io::ErrorKind::InvalidData,
                    "session creation type disagrees with its stored parent",
                )
                .into(),
            )),
        }
    }

    /// Get the persisted type code and immediate parent for session insertion.
    pub fn columns(&self) -> (i64, Option<&str>) {
        let (kind, parent) = match self {
            Self::Conversation => (SessionType::Conversation, None),
            Self::Aside(parent) => (SessionType::Aside, Some(parent.as_str())),
            Self::Background => (SessionType::Background, None),
            Self::Subagent(parent) => (SessionType::Subagent, Some(parent.as_str())),
            Self::Fork(parent) => (SessionType::Fork, Some(parent.as_str())),
            Self::InlineDiscussion(parent) => (SessionType::InlineDiscussion, parent.as_deref()),
        };
        (kind.storage_code(), parent)
    }

    /// Get the immediate history source for a creation type that inherits a timeline.
    pub fn history_source(&self) -> Option<&str> {
        match self {
            Self::Aside(parent) | Self::Fork(parent) => Some(parent),
            Self::InlineDiscussion(parent) => parent.as_deref(),
            Self::Conversation | Self::Background | Self::Subagent(_) => None,
        }
    }
}

impl StoredState for SessionType {
    fn storage_code(self) -> i64 {
        match self {
            Self::Conversation => 0,
            Self::Aside => 1,
            Self::Background => 2,
            Self::Subagent => 4,
            Self::Fork => 5,
            Self::InlineDiscussion => 6,
        }
    }

    fn decode_storage_code(code: i64) -> Result<Self, UnknownStateCode> {
        match code {
            0 => Ok(Self::Conversation),
            1 => Ok(Self::Aside),
            2 => Ok(Self::Background),
            4 => Ok(Self::Subagent),
            5 => Ok(Self::Fork),
            6 => Ok(Self::InlineDiscussion),
            _ => Err(UnknownStateCode::new("SessionType", code)),
        }
    }
}

impl StoredState for ForkState {
    fn storage_code(self) -> i64 {
        match self {
            Self::Ready => 0,
            Self::WaitingForTurn => 1,
            Self::TurnUnavailable => 2,
            Self::Preparing => 3,
            Self::Failed => 4,
            Self::ReadyCopied => 5,
        }
    }

    fn decode_storage_code(code: i64) -> Result<Self, UnknownStateCode> {
        match code {
            0 => Ok(Self::Ready),
            1 => Ok(Self::WaitingForTurn),
            2 => Ok(Self::TurnUnavailable),
            3 => Ok(Self::Preparing),
            4 => Ok(Self::Failed),
            5 => Ok(Self::ReadyCopied),
            _ => Err(UnknownStateCode::new("ForkState", code)),
        }
    }
}

/// Read the original task payload. A missing session differs from an empty task slot.
pub fn task_payload(
    connection: &rusqlite::Connection,
    id: &str,
) -> rusqlite::Result<Option<String>> {
    connection.query_row(
        "SELECT task FROM session WHERE id = ?1 AND deleted = 0",
        [id],
        |row| row.get(0),
    )
}

/// Decode the task held by an available session.
pub fn task<T: serde::de::DeserializeOwned>(
    connection: &rusqlite::Connection,
    id: &str,
) -> anyhow::Result<Option<T>> {
    use anyhow::Context;
    use rusqlite::OptionalExtension;
    let payload = task_payload(connection, id)
        .optional()?
        .context("task session is unavailable")?;
    payload
        .map(|value| serde_json::from_str(&value).context("decode session task"))
        .transpose()
}

#[cfg(test)]
mod tests {
    use super::task_payload;

    #[test]
    fn task_slot_distinguishes_an_empty_task_from_an_unavailable_session() -> anyhow::Result<()> {
        let connection = crate::tests::history_database()?;
        crate::tests::seed_session(&connection, "source")?;
        assert_eq!(task_payload(&connection, "source")?, None);
        let stored = r#"{ "id": "original" }"#;
        connection.execute("UPDATE session SET task = ?1 WHERE id = 'source'", [stored])?;
        assert_eq!(
            task_payload(&connection, "source")?.as_deref(),
            Some(stored)
        );
        connection.execute("UPDATE session SET deleted = 1 WHERE id = 'source'", [])?;
        for id in ["source", "missing"] {
            assert!(matches!(
                task_payload(&connection, id),
                Err(rusqlite::Error::QueryReturnedNoRows)
            ));
        }
        Ok(())
    }
}
