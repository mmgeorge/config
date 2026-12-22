use serde::{Deserialize, Serialize};
use std::time::Duration;

/// Disposable-state contract shared by databases, journals, plans, and captured files.
pub const VERSION: u32 = 117;

/// Host retry schedule for one admitted provider request.
#[derive(Clone, Debug, serde::Deserialize, Eq, PartialEq, serde::Serialize)]
pub struct ProviderRetry {
    /// One-based retry number, excluding the initial attempt.
    pub attempt: usize,
    /// Maximum retries for this request.
    pub max_attempts: usize,
    /// Deadline for the delay, absent once the retry is running.
    pub retry_at_ms: Option<i64>,
}

/// Retain which invocation exceeded its deadline after the watchdog that observed it is gone.
///
/// Providers report a stopped invocation as interrupted, which says nothing about why it stopped,
/// so the exchange keeps this record to mark the tool failed and to show the reason in its
/// transcript.
#[derive(Clone, Debug, serde::Deserialize, Eq, PartialEq, serde::Serialize)]
pub struct ToolTimeoutRecord {
    pub thread_id: forge_provider_api::ThreadId,
    pub turn_id: forge_provider_api::TurnId,
    pub item_id: forge_provider_api::ItemId,
    pub title: String,
    pub timeout_ms: u64,
    pub observed_at_ms: i64,
}

impl ToolTimeoutRecord {
    /// Name the configured duration the invocation exceeded, such as `10m` or `1m 30s`.
    pub fn timeout_label(&self) -> String {
        timeout_label(Duration::from_millis(self.timeout_ms))
    }
}

/// Format a configured timeout in the whole units `/config` accepts.
pub fn timeout_label(duration: Duration) -> String {
    let seconds = duration.as_secs();
    let (hours, minutes, seconds) = (seconds / 3600, seconds % 3600 / 60, seconds % 60);
    let label = [(hours, "h"), (minutes, "m"), (seconds, "s")]
        .into_iter()
        .filter(|(amount, _)| *amount > 0)
        .map(|(amount, unit)| format!("{amount}{unit}"))
        .collect::<Vec<_>>()
        .join(" ");
    if label.is_empty() {
        format!("{}ms", duration.as_millis())
    } else {
        label
    }
}

#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum ExchangeOutcome {
    Complete,
    Failed,
    Cancelled,
    Interrupted,
    Unknown,
}

impl ExchangeOutcome {
    pub fn state(self) -> ExchangeState {
        match self {
            Self::Complete => ExchangeState::Complete,
            Self::Failed => ExchangeState::Failed,
            Self::Cancelled => ExchangeState::Cancelled,
            Self::Interrupted => ExchangeState::Interrupted,
            Self::Unknown => ExchangeState::Unknown,
        }
    }
}

impl TryFrom<ExchangeState> for ExchangeOutcome {
    type Error = crate::ExchangeError;

    fn try_from(state: ExchangeState) -> Result<Self, Self::Error> {
        match state {
            ExchangeState::Complete => Ok(Self::Complete),
            ExchangeState::Failed => Ok(Self::Failed),
            ExchangeState::Cancelled => Ok(Self::Cancelled),
            ExchangeState::Interrupted => Ok(Self::Interrupted),
            ExchangeState::Unknown => Ok(Self::Unknown),
            _ => crate::error::bail!("exchange state has no terminal outcome"),
        }
    }
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
/// Resolves work and waits independently from the elapsed-time clock.
pub enum ExchangeActivity {
    /// The open exchange owns provider or Harness processing.
    Active,
    /// Permission admission waits for a user decision.
    AwaitingApproval,
    /// A question waits without an active clarification execution.
    AwaitingInput,
    /// Delegated execution owns the parent's pending result.
    WaitingForAgent,
    /// An interrupted provider execution awaits explicit resumption.
    Paused,
    /// Provider context compaction owns the live status.
    Compacting {
        /// Provider receipt time that starts the current compaction interval.
        started_at_ms: i64,
    },
    /// The exchange has no active execution ownership.
    Settled,
}

/// Retain cleanup reporting independently of native completion and execution admission.
#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum ExchangeCollection {
    /// The owner is waiting for native work and callbacks to settle.
    Pending,
    /// Native work has ended; the owner is draining or committing host settlement.
    Settling,
    /// The response deadline expired while cleanup still owns its resources.
    TimedOut,
}

impl ExchangeCollection {
    /// Name the one collection state a reader is told about, a cleanup past its deadline.
    ///
    /// A collection still in progress has no label of its own. Ending a turn takes the
    /// provider some time, and the reader is not shown that interval: a cancelled exchange
    /// reads as cancelled and a turn stopped to run again reads as running from the moment
    /// the collection begins. A label such as `Stopping` once named the interval and renamed
    /// the status row and the exchange heading under the reader on every interrupt.
    pub fn overdue_label(self) -> Option<&'static str> {
        match self {
            Self::Pending | Self::Settling => None,
            Self::TimedOut => Some("Cleanup timed out - provider state uncertain"),
        }
    }
}

/// Represents whether an interaction can still receive provider turns.
#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum ExchangeState {
    Queued,
    Running,
    Finalizing,
    Complete,
    Failed,
    Cancelled,
    Interrupted,
    Unknown,
}

#[derive(Clone, Copy, Debug, Default, Deserialize, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
/// Records rollback disposition independently from execution completion.
pub enum HistoryDisposition {
    #[default]
    /// The exchange still belongs to the current workspace history.
    Current,
    /// The workspace was restored to the beginning of this exchange.
    RolledBack,
    /// A preceding rollback replaced this exchange's workspace history.
    Superseded,
}

/// Represents one review comment anchored to an interaction diff.
#[derive(Clone, Debug, Deserialize, Serialize, PartialEq)]
pub struct ExchangeComment {
    pub id: String,
    pub exchange_id: String,
    pub file_path: String,
    pub old_line: Option<u32>,
    pub new_line: Option<u32>,
    pub body: String,
    pub created_at_ms: i64,
}
