//! Encode Harness session states that live alongside persisted exchange records.
#[cfg(test)]
use crate::checks::CheckState;
#[cfg(test)]
use crate::exchange::{ExchangeOutcome, ExchangeState, HistoryDisposition};
#[cfg(test)]
use crate::plan::PlanState;
#[cfg(test)]
use forge_harness_storage::check::CheckRunState;
pub(in crate::storage) use forge_harness_storage::state_code::*;
#[cfg(test)]
use forge_provider_api::ServiceTier;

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
            Some(&UnknownStateCode::new("ServiceTier", 256))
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
