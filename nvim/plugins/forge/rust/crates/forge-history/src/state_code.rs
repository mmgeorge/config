//! Encode domain facts using the original SQLite column discriminants.

use forge_checks::CheckState;
use forge_exchange::{
    ExchangeOutcome, ExchangeState, HistoryDisposition,
    question::{AnswerRoute, QuestionMessageKind, QuestionRequirement},
    task::TaskKind,
    turn::MessageState,
};
use forge_protocol::ResolutionSource;
use forge_provider_api::ServiceTier;
use rusqlite::types::{FromSql, FromSqlError, FromSqlResult, ToSql, ToSqlOutput, ValueRef};

/// An integer a stored-state decoder does not recognize.
#[derive(Debug, Eq, PartialEq, thiserror::Error)]
#[error("unknown {state} storage code {code}")]
pub struct UnknownStateCodeError {
    state: &'static str,
    code: i64,
}

impl UnknownStateCodeError {
    /// Create a decoding error for an unassigned value in a stored enum.
    pub fn new(state: &'static str, code: i64) -> Self {
        Self { state, code }
    }
}

/// Map each domain variant to its assigned SQLite integer.
pub trait StoredState: Copy {
    /// Get the code assigned to this variant in the persisted schema.
    fn storage_code(self) -> i64;

    /// Decode a code from SQLite, rejecting any value outside the known variants.
    fn decode_storage_code(code: i64) -> Result<Self, UnknownStateCodeError>;
}

/// Use a domain value as an integer-backed SQLite parameter or result.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub struct StateCode<T>(
    /// Decoded domain state.
    pub T,
);

impl<T: StoredState> ToSql for StateCode<T> {
    fn to_sql(&self) -> rusqlite::Result<ToSqlOutput<'_>> {
        Ok(ToSqlOutput::from(self.0.storage_code()))
    }
}

impl<T: StoredState> FromSql for StateCode<T> {
    fn column_result(value: ValueRef<'_>) -> FromSqlResult<Self> {
        T::decode_storage_code(value.as_i64()?)
            .map(Self)
            .map_err(|error| FromSqlError::Other(Box::new(error)))
    }
}

#[macro_export]
macro_rules! stored_state {
    ($state:ident { $($variant:ident = $code:literal),+ $(,)? }) => {
        impl $crate::state_code::StoredState for $state {
            fn storage_code(self) -> i64 {
                match self {
                    $(Self::$variant => $code),+
                }
            }

            fn decode_storage_code(code: i64) -> Result<Self, $crate::state_code::UnknownStateCodeError> {
                match code {
                    $($code => Ok(Self::$variant),)+
                    _ => Err($crate::state_code::UnknownStateCodeError::new(stringify!($state), code)),
                }
            }
        }
    };
}

/// The persisted source of an exchange's opening.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum OpeningKind {
    /// The user submitted a prompt or structured reply.
    User,
    /// A parent exchange assigned work to a managed child.
    Delegated,
    /// A task started in the exchange.
    TaskStarted,
    /// A task advanced through a new exchange.
    TaskContinuation,
}

stored_state!(OpeningKind {
    User = 0,
    Delegated = 1,
    TaskStarted = 2,
    TaskContinuation = 3,
});

stored_state!(TaskKind {
    Plan = 0,
    Implement = 1,
    Goal = 2,
});

stored_state!(CheckState {
    Pending = 0,
    Running = 1,
    Passed = 2,
    Failed = 3,
    Blocked = 4,
    Interrupted = 5,
    Skipped = 6,
    ConfigurationError = 7,
    ExecutionError = 8,
    Stale = 9,
    Stopped = 10,
});

stored_state!(HistoryDisposition {
    Current = 0,
    RolledBack = 1,
    Superseded = 2,
});

stored_state!(ServiceTier {
    Standard = 0,
    Fast = 1,
    Ultrafast = 2,
});

stored_state!(ExchangeState {
    Queued = 0,
    Running = 1,
    Finalizing = 2,
    Complete = 3,
    Failed = 4,
    Cancelled = 5,
    Interrupted = 6,
    Unknown = 7,
});

impl StoredState for ExchangeOutcome {
    fn storage_code(self) -> i64 {
        self.state().storage_code()
    }

    fn decode_storage_code(code: i64) -> Result<Self, UnknownStateCodeError> {
        let error = || UnknownStateCodeError::new("ExchangeOutcome", code);
        let state = ExchangeState::decode_storage_code(code).map_err(|_| error())?;
        Self::try_from(state).map_err(|_| error())
    }
}

stored_state!(MessageState {
    Streaming = 0,
    Completed = 1,
    Interrupted = 2,
});

stored_state!(ResolutionSource { User = 0, Timeout = 1 });
stored_state!(QuestionRequirement { Optional = 0, Required = 1 });
stored_state!(AnswerRoute { Message = 0, ToolResult = 1 });
stored_state!(QuestionMessageKind { Clarification = 0, Reply = 1, Answer = 2, Correction = 3 });
