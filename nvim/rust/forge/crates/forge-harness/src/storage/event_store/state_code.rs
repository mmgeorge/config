//! Stable integer codes for v108 lifecycle columns.

use forge_provider_api::{ChecklistStatus, ServiceTier};
use rusqlite::types::{FromSql, FromSqlError, FromSqlResult, ToSql, ToSqlOutput, ValueRef};

use super::check::CheckRunState;
use crate::{
    checks::CheckState,
    exchange::{ExchangeOutcome, ExchangeState, HistoryDisposition},
    plan::PlanState,
    task::TaskKind,
};

/// An integer a stored-state decoder does not recognize.
#[derive(Debug, Eq, PartialEq, thiserror::Error)]
#[error("unknown {state} storage code {code}")]
pub(super) struct UnknownStateCode {
    state: &'static str,
    code: i64,
}

impl UnknownStateCode {
    /// Create a decoding error for an unassigned value in a stored enum.
    pub(super) fn new(state: &'static str, code: i64) -> Self {
        Self { state, code }
    }
}

/// Map each domain variant to its assigned SQLite integer.
pub(super) trait StoredState: Copy {
    /// Get the code assigned to this variant in the persisted schema.
    fn storage_code(self) -> i64;

    /// Decode a code from SQLite, rejecting any value outside the known variants.
    fn decode_storage_code(code: i64) -> Result<Self, UnknownStateCode>;
}

/// Use a domain value as an integer-backed SQLite parameter or result.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub(in crate::storage) struct StateCode<T>(
    /// Decoded domain state.
    pub(in crate::storage) T,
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

macro_rules! stored_state {
    ($state:ident { $($variant:ident = $code:literal),+ $(,)? }) => {
        impl $crate::storage::event_store::state_code::StoredState for $state {
            fn storage_code(self) -> i64 {
                match self {
                    $(Self::$variant => $code),+
                }
            }

            fn decode_storage_code(code: i64) -> Result<Self, $crate::storage::event_store::state_code::UnknownStateCode> {
                match code {
                    $($code => Ok(Self::$variant),)+
                    _ => Err($crate::storage::event_store::state_code::UnknownStateCode::new(stringify!($state), code)),
                }
            }
        }
    };
}
pub(super) use stored_state;

/// The persisted source of an exchange's opening.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub(super) enum OpeningKind {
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

impl StoredState for CheckRunState {
    fn storage_code(self) -> i64 {
        match self {
            Self::Command(state) => state.storage_code(),
            Self::Collecting => 11,
        }
    }

    fn decode_storage_code(code: i64) -> Result<Self, UnknownStateCode> {
        if code == 11 {
            return Ok(Self::Collecting);
        }
        CheckState::decode_storage_code(code)
            .map(Self::Command)
            .map_err(|_| UnknownStateCode::new("CheckRunState", code))
    }
}

stored_state!(PlanState {
    ConfiguringChecks = 0,
    Generating = 1,
    AwaitingInput = 2,
    AwaitingReview = 3,
    Revising = 4,
    Accepted = 5,
    Rejected = 6,
    Cancelled = 7,
    Failed = 8,
});

stored_state!(ChecklistStatus {
    Pending = 0,
    InProgress = 1,
    Completed = 2,
    Superseded = 3,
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
});

impl StoredState for ExchangeOutcome {
    fn storage_code(self) -> i64 {
        self.state().storage_code()
    }

    fn decode_storage_code(code: i64) -> Result<Self, UnknownStateCode> {
        let error = || UnknownStateCode::new("ExchangeOutcome", code);
        let state = ExchangeState::decode_storage_code(code).map_err(|_| error())?;
        Self::try_from(state).map_err(|_| error())
    }
}

#[cfg(test)]
mod tests {
    use rusqlite::{Connection, params};

    use super::*;

    #[test]
    fn stored_states_round_trip_assigned_codes() -> rusqlite::Result<()> {
        let connection = Connection::open_in_memory()?;
        let check_states = [
            CheckState::Pending,
            CheckState::Running,
            CheckState::Passed,
            CheckState::Failed,
            CheckState::Blocked,
            CheckState::Interrupted,
            CheckState::Skipped,
            CheckState::ConfigurationError,
            CheckState::ExecutionError,
            CheckState::Stale,
            CheckState::Stopped,
        ];
        assert_codes(&connection, 0, check_states)?;
        assert_codes(&connection, 0, check_states.map(CheckRunState::Command))?;
        assert_codes(&connection, 11, [CheckRunState::Collecting])?;
        assert_codes(
            &connection,
            0,
            [
                PlanState::ConfiguringChecks,
                PlanState::Generating,
                PlanState::AwaitingInput,
                PlanState::AwaitingReview,
                PlanState::Revising,
                PlanState::Accepted,
                PlanState::Rejected,
                PlanState::Cancelled,
                PlanState::Failed,
            ],
        )?;
        assert_codes(
            &connection,
            0,
            [
                ChecklistStatus::Pending,
                ChecklistStatus::InProgress,
                ChecklistStatus::Completed,
                ChecklistStatus::Superseded,
            ],
        )?;
        assert_codes(
            &connection,
            0,
            [
                HistoryDisposition::Current,
                HistoryDisposition::RolledBack,
                HistoryDisposition::Superseded,
            ],
        )?;
        assert_codes(
            &connection,
            0,
            [
                ServiceTier::Standard,
                ServiceTier::Fast,
                ServiceTier::Ultrafast,
            ],
        )?;
        assert_codes(
            &connection,
            0,
            [
                ExchangeState::Queued,
                ExchangeState::Running,
                ExchangeState::Finalizing,
                ExchangeState::Complete,
                ExchangeState::Failed,
                ExchangeState::Cancelled,
                ExchangeState::Interrupted,
            ],
        )?;
        assert_codes(
            &connection,
            3,
            [
                ExchangeOutcome::Complete,
                ExchangeOutcome::Failed,
                ExchangeOutcome::Cancelled,
                ExchangeOutcome::Interrupted,
            ],
        )?;
        Ok(())
    }

    #[test]
    fn nullable_codes_distinguish_unknown_values_and_zero_from_absence() -> rusqlite::Result<()> {
        let connection = Connection::open_in_memory()?;
        let absence = connection.query_row("SELECT NULL", [], |row| {
            row.get::<_, Option<StateCode<ServiceTier>>>(0)
        })?;
        assert_eq!(absence, None);
        let zero = connection.query_row("SELECT 0", [], |row| {
            row.get::<_, Option<StateCode<ServiceTier>>>(0)
        })?;
        assert_eq!(zero, Some(StateCode(ServiceTier::Standard)));
        let error = connection
            .query_row("SELECT 256", [], |row| {
                row.get::<_, Option<StateCode<ServiceTier>>>(0)
            })
            .unwrap_err();
        let rusqlite::Error::FromSqlConversionFailure(_, _, source) = error else {
            panic!("expected typed conversion error, found {error:?}");
        };
        assert_eq!(
            source.downcast_ref::<UnknownStateCode>(),
            Some(&UnknownStateCode {
                state: "ServiceTier",
                code: 256,
            })
        );
        assert!(ExchangeOutcome::decode_storage_code(2).is_err());
        assert!(CheckState::decode_storage_code(11).is_err());
        Ok(())
    }

    fn assert_codes<T: StoredState + Eq + std::fmt::Debug>(
        connection: &Connection,
        first_code: i64,
        states: impl IntoIterator<Item = T>,
    ) -> rusqlite::Result<()> {
        for (state, code) in states.into_iter().zip(first_code..) {
            let (encoded, decoded) =
                connection.query_row("SELECT ?1, ?2", params![StateCode(state), code], |row| {
                    Ok((row.get::<_, i64>(0)?, row.get::<_, StateCode<T>>(1)?.0))
                })?;
            assert_eq!(encoded, code);
            assert_eq!(decoded, state);
        }
        Ok(())
    }
}
