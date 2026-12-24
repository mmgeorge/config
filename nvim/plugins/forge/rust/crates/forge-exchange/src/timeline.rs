//! Preserve session and exchange boundaries for timeline observations.
pub mod compaction;
pub mod order;
use crate::error::{Result, ensure};
use serde::{Deserialize, Serialize};
use std::sync::Arc;

/// One ordered entry in a session transcript.
#[derive(Clone, Debug, Deserialize, Serialize, PartialEq)]
#[serde(tag = "kind", rename_all = "snake_case")]
pub enum TimelineEntry {
    Exchange {
        id: String,
        created_at_ms: i64,
        exchange: Arc<crate::Exchange>,
        #[serde(default)]
        agent_summaries: Vec<crate::agent::ChildSummary>,
    },
    SessionEvent {
        id: String,
        created_at_ms: i64,
        event: SessionEventRecord,
    },
    Checks {
        id: String,
        created_at_ms: i64,
        run: Box<crate::checks::model::CheckRun>,
    },
}

impl TimelineEntry {
    /// Get the owned identity used by timeline updates.
    pub fn id(&self) -> String {
        self.id_ref().to_owned()
    }

    /// Borrow the stable identity.
    pub fn id_ref(&self) -> &str {
        match self {
            Self::Exchange { id, .. } | Self::SessionEvent { id, .. } | Self::Checks { id, .. } => {
                id
            }
        }
    }

    /// Borrow the exchange for an exchange entry.
    pub fn exchange(&self) -> Option<&crate::Exchange> {
        match self {
            Self::Exchange { exchange, .. } => Some(exchange.as_ref()),
            _ => None,
        }
    }

    /// Borrow a writable exchange, copying it only when shared.
    pub fn exchange_mut(&mut self) -> Option<&mut crate::Exchange> {
        match self {
            Self::Exchange { exchange, .. } => Some(Arc::make_mut(exchange)),
            _ => None,
        }
    }

    /// Get the order used to merge retained entries with saved history.
    pub fn display_order(&self) -> Option<order::DisplayOrder> {
        use order::{DisplayKind, DisplayOrder};
        let kind = match self {
            Self::Exchange { .. } => DisplayKind::Exchange,
            Self::Checks { .. } | Self::SessionEvent { .. } => DisplayKind::Notice,
        };
        let id = self.id_ref().rsplit(':').next()?.parse().ok()?;
        Some(DisplayOrder(self.created_at_ms(), kind, id))
    }

    /// Get the chronological sort key for a session timeline.
    pub fn order_key(&self) -> (i64, Option<order::DisplayOrder>, &str) {
        // Synthetic exchanges without a database ID retain admission order on ties.
        let fallback = match self {
            Self::Exchange { .. } => "",
            Self::SessionEvent { .. } | Self::Checks { .. } => self.id_ref(),
        };
        (self.created_at_ms(), self.display_order(), fallback)
    }

    fn created_at_ms(&self) -> i64 {
        match self {
            Self::Exchange { created_at_ms, .. }
            | Self::SessionEvent { created_at_ms, .. }
            | Self::Checks { created_at_ms, .. } => *created_at_ms,
        }
    }
}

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

/// Retains a session action and its position in the transcript.
#[derive(Clone, Debug, Deserialize, Serialize, PartialEq)]
pub struct SessionEventRecord {
    pub id: String,
    pub session_id: String,
    #[serde(rename = "owner")]
    pub placement: TimelinePlacement,
    pub created_at_ms: i64,
    #[serde(flatten)]
    pub detail: SessionEventKind,
}

/// Locate an event in a session or after a source entry in an exchange.
#[derive(Clone, Debug, Eq, PartialEq, Deserialize, Serialize)]
#[serde(tag = "kind", rename_all = "snake_case", deny_unknown_fields)]
pub enum TimelinePlacement {
    Session {
        session_id: String,
    },
    Exchange {
        session_id: String,
        exchange_id: String,
        node_count: usize,
    },
}

impl TimelinePlacement {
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

    /// Check the session and exchange IDs and get the recorded source position.
    pub fn validate_exchange(&self, exchange: &crate::Exchange) -> Result<usize> {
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
            "timeline event belongs to a different exchange"
        );
        ensure!(
            *node_count <= exchange.source_node_count(),
            "timeline event references an unavailable source position"
        );
        Ok(*node_count)
    }
}

/// A saved session notice or legacy check anchored among provider messages.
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

    pub fn placement(&self) -> &TimelinePlacement {
        match self {
            Self::Check { run } => &run.placement,
            Self::Session { event } => &event.placement,
        }
    }

    pub fn created_at_ms(&self) -> i64 {
        match self {
            Self::Check { run } => run.started_at_ms,
            Self::Session { event } => event.created_at_ms,
        }
    }
}
