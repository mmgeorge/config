use super::{ExchangeOutcome, ExchangeState, HistoryDisposition};
use serde::{Deserialize, Serialize};

#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(from = "ClockRecord", into = "ClockRecord")]
/// Owns the active interval or accumulated paused time without a separate running flag.
pub enum ExchangeClock {
    Paused { elapsed_ms: u64 },
    Running { elapsed_ms: u64, started_at_ms: i64 },
}

/// The fixed-size clock data needed by a tool after its provider turn has left memory.
#[derive(Clone, Copy, Deserialize, Serialize)]
pub struct ToolClock {
    pub clock: ExchangeClock,
    pub running: bool,
    pub(crate) completed_at_ms: Option<i64>,
}

impl ToolClock {
    /// Check whether the exchange is running and its elapsed time is advancing.
    pub fn is_ticking(&self) -> bool {
        self.running && matches!(self.clock, ExchangeClock::Running { .. })
    }

    pub fn elapsed(&self, now_ms: i64) -> u64 {
        if self.running {
            self.clock.elapsed(now_ms)
        } else {
            self.clock.duration_ms()
        }
    }

    pub fn instant(&self, now_ms: i64) -> crate::turn::ToolInstant {
        let since_settled = if self.running {
            0
        } else {
            self.completed_at_ms
                .map_or(0, |at| now_ms.saturating_sub(at).max(0) as u64)
        };
        crate::turn::ToolInstant {
            wall_ms: now_ms,
            active_ms: Some(self.elapsed(now_ms).saturating_add(since_settled)),
        }
    }
}

#[derive(Deserialize, Serialize)]
struct ClockRecord {
    #[serde(default)]
    duration_ms: u64,
    #[serde(default)]
    execution_started_at_ms: Option<i64>,
}

impl ExchangeClock {
    pub fn duration_ms(&self) -> u64 {
        match self {
            Self::Paused { elapsed_ms } | Self::Running { elapsed_ms, .. } => *elapsed_ms,
        }
    }
    pub fn started_at_ms(&self) -> Option<i64> {
        match self {
            Self::Running { started_at_ms, .. } => Some(*started_at_ms),
            Self::Paused { .. } => None,
        }
    }
    pub fn resume(&mut self, now_ms: i64) {
        if let Self::Paused { elapsed_ms } = self {
            *self = Self::Running {
                elapsed_ms: *elapsed_ms,
                started_at_ms: now_ms,
            };
        }
    }
    pub(crate) fn pause(&mut self, now_ms: i64) {
        let elapsed_ms = self.duration_ms().saturating_add(
            self.started_at_ms()
                .map_or(0, |started| now_ms.saturating_sub(started).max(0) as u64),
        );
        *self = Self::Paused { elapsed_ms };
    }
    pub fn elapsed(&self, now_ms: i64) -> u64 {
        self.duration_ms().saturating_add(
            self.started_at_ms()
                .map_or(0, |started| now_ms.saturating_sub(started).max(0) as u64),
        )
    }
}

impl From<ClockRecord> for ExchangeClock {
    fn from(record: ClockRecord) -> Self {
        match record.execution_started_at_ms {
            Some(started_at_ms) => Self::Running {
                elapsed_ms: record.duration_ms,
                started_at_ms,
            },
            None => Self::Paused {
                elapsed_ms: record.duration_ms,
            },
        }
    }
}
impl From<ExchangeClock> for ClockRecord {
    fn from(clock: ExchangeClock) -> Self {
        Self {
            duration_ms: clock.duration_ms(),
            execution_started_at_ms: clock.started_at_ms(),
        }
    }
}

#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(try_from = "PhaseRecord", into = "PhaseRecord")]
/// Couple terminal outcomes to their recorded history.
pub enum ExchangePhase {
    Queued,
    Running,
    Finalizing(ExchangeOutcome),
    Finished(FinishedExchange),
}

/// Retain the outcome, history disposition, and any available finish time.
#[derive(Clone, Debug, Eq, PartialEq)]
pub struct FinishedExchange {
    outcome: ExchangeOutcome,
    completed_at_ms: Option<i64>,
    disposition: HistoryDisposition,
    finalized: bool,
}

#[derive(Deserialize, Serialize)]
struct PhaseRecord {
    state: ExchangeState,
    #[serde(default)]
    disposition: HistoryDisposition,
    completed_at_ms: Option<i64>,
    #[serde(default)]
    finalization_outcome: Option<ExchangeOutcome>,
}

impl ExchangePhase {
    pub fn state(&self) -> ExchangeState {
        match self {
            Self::Queued => ExchangeState::Queued,
            Self::Running => ExchangeState::Running,
            Self::Finalizing(_) => ExchangeState::Finalizing,
            Self::Finished(exchange) => exchange.outcome.state(),
        }
    }

    pub(crate) fn completed_at_ms(&self) -> Option<i64> {
        match self {
            Self::Finished(exchange) => exchange.completed_at_ms,
            _ => None,
        }
    }

    pub(crate) fn outcome(&self) -> Option<ExchangeOutcome> {
        match self {
            Self::Finalizing(outcome) => Some(*outcome),
            Self::Finished(exchange) if exchange.finalized => Some(exchange.outcome),
            _ => None,
        }
    }

    pub fn disposition(&self) -> HistoryDisposition {
        match self {
            Self::Finished(exchange) => exchange.disposition,
            _ => HistoryDisposition::Current,
        }
    }

    pub fn complete(&mut self, outcome: ExchangeOutcome, timestamp: i64) {
        let finalized = matches!(self, Self::Finalizing(_));
        *self = Self::Finished(FinishedExchange {
            outcome,
            completed_at_ms: Some(timestamp),
            disposition: HistoryDisposition::Current,
            finalized,
        });
    }

    pub(crate) fn set_disposition(
        &mut self,
        disposition: HistoryDisposition,
    ) -> crate::error::Result<()> {
        let Self::Finished(exchange) = self else {
            crate::error::bail!("running exchange cannot leave current history");
        };
        exchange.disposition = disposition;
        Ok(())
    }

    #[cfg(any(test, feature = "test-fixtures"))]
    pub fn fixture(
        state: ExchangeState,
        timestamp: Option<i64>,
        outcome: Option<ExchangeOutcome>,
    ) -> Self {
        PhaseRecord {
            state,
            completed_at_ms: timestamp,
            finalization_outcome: outcome,
            disposition: HistoryDisposition::Current,
        }
        .try_into()
        .expect("valid fixture phase")
    }
}

impl TryFrom<PhaseRecord> for ExchangePhase {
    type Error = &'static str;

    fn try_from(record: PhaseRecord) -> Result<Self, Self::Error> {
        Ok(match record.state {
            ExchangeState::Queued => Self::Queued,
            ExchangeState::Running => Self::Running,
            ExchangeState::Finalizing => Self::Finalizing(
                record
                    .finalization_outcome
                    .ok_or("finalizing exchange has no outcome")?,
            ),
            ExchangeState::Complete
            | ExchangeState::Failed
            | ExchangeState::Cancelled
            | ExchangeState::Interrupted
            | ExchangeState::Unknown => {
                let outcome = match record.state {
                    ExchangeState::Complete => ExchangeOutcome::Complete,
                    ExchangeState::Failed => ExchangeOutcome::Failed,
                    ExchangeState::Cancelled => ExchangeOutcome::Cancelled,
                    ExchangeState::Unknown => ExchangeOutcome::Unknown,
                    _ => ExchangeOutcome::Interrupted,
                };
                Self::Finished(FinishedExchange {
                    outcome,
                    completed_at_ms: record.completed_at_ms,
                    disposition: record.disposition,
                    finalized: record.finalization_outcome.is_some(),
                })
            }
        })
    }
}

impl From<ExchangePhase> for PhaseRecord {
    fn from(phase: ExchangePhase) -> Self {
        Self {
            state: phase.state(),
            completed_at_ms: phase.completed_at_ms(),
            disposition: phase.disposition(),
            finalization_outcome: phase.outcome(),
        }
    }
}
