//! Preserve session and exchange boundaries for timeline observations.
pub mod order;
use crate::error::{Result, ensure};
use serde::{Deserialize, Serialize};
use std::sync::Arc;

/// Records a durable session action at its captured session or exchange boundary.
#[derive(Clone, Debug, Deserialize, Serialize, PartialEq)]
#[serde(tag = "kind", rename_all = "snake_case")]
pub enum SessionEventKind {
    /// Show a recorded approval independently of the eventual task transition.
    TaskAdvancement {
        message: String,
    },
    TaskFinished {
        outcome: crate::task::TaskOutcome,
    },
    TaskStarted {
        start: crate::task::TaskStart,
        prompt: String,
    },
    /// Retains one configuration operation at a stable position throughout restart and resumption.
    Configuration {
        /// Identifies the durable task transition that owns cleanup and application.
        operation_id: String,
        /// Records application and resumption outcomes without creating model prompts.
        state: String,
        /// Names changed fields without retaining credentials or raw configuration.
        field: Vec<String>,
        /// Explains a failure or interruption when present.
        reason: Option<String>,
    },
    /// Retains an explicitly requested compaction without creating a user exchange.
    Compaction {
        compaction: Box<forge_provider_api::Compaction>,
    },
    Renamed {
        name: String,
    },
}

/// Retains a session action and the timeline boundary that owns its presentation.
#[derive(Clone, Debug, Deserialize, Serialize, PartialEq)]
pub struct SessionEventRecord {
    pub id: String,
    pub session_id: String,
    pub owner: TimelineOwner,
    pub created_at_ms: i64,
    #[serde(flatten)]
    pub detail: SessionEventKind,
}

/// Records the destination selected by a producer before work starts.
#[derive(Clone, Debug, Eq, PartialEq, Deserialize, Serialize)]
#[serde(tag = "kind", rename_all = "snake_case", deny_unknown_fields)]
pub enum TimelineOwner {
    Session {
        session_id: String,
    },
    Exchange {
        session_id: String,
        exchange_id: String,
        node_count: usize,
    },
}

impl TimelineOwner {
    pub fn session(session_id: &str) -> Self {
        Self::Session {
            session_id: session_id.into(),
        }
    }

    pub fn exchange(exchange: &crate::Exchange) -> Self {
        Self::Exchange {
            session_id: exchange.session_id.clone(),
            exchange_id: exchange.id.clone(),
            node_count: exchange.source_node_count(),
        }
    }

    pub fn session_id(&self) -> &str {
        match self {
            Self::Session { session_id } | Self::Exchange { session_id, .. } => session_id,
        }
    }

    pub fn exchange_id(&self) -> Option<&str> {
        match self {
            Self::Session { .. } => None,
            Self::Exchange { exchange_id, .. } => Some(exchange_id),
        }
    }

    pub fn validate_exchange(&self, exchange: &crate::Exchange) -> Result<()> {
        let Self::Exchange {
            session_id,
            exchange_id,
            node_count,
        } = self
        else {
            crate::error::bail!("a session event cannot be attached to an exchange");
        };
        ensure!(
            session_id == &exchange.session_id && exchange_id == &exchange.id,
            "timeline event has a different exchange owner"
        );
        ensure!(
            *node_count <= exchange.source_node_count(),
            "timeline event references an unavailable source position"
        );
        Ok(())
    }
}

/// Carries owned side effects in the same ordered sequence as provider content.
/// Retained views share the event through `Arc`.
#[derive(Debug, Deserialize, Serialize, PartialEq)]
#[serde(tag = "kind", rename_all = "snake_case")]
pub enum TimelineEvent {
    Check { run: Arc<crate::checks::CheckRun> },
    Session { event: Box<SessionEventRecord> },
}

impl TimelineEvent {
    pub fn id(&self) -> &str {
        match self {
            Self::Check { run } => &run.id,
            Self::Session { event } => &event.id,
        }
    }

    pub fn owner(&self) -> &TimelineOwner {
        match self {
            Self::Check { run } => &run.owner,
            Self::Session { event } => &event.owner,
        }
    }

    pub fn created_at_ms(&self) -> i64 {
        match self {
            Self::Check { run } => run.started_at_ms,
            Self::Session { event } => event.created_at_ms,
        }
    }
}
