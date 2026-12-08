use super::event_store::{
    admission::{read_id, read_optional_id, row_id},
    state_code::StateCode,
};
use super::*;
use std::sync::Arc;

#[derive(Clone, Copy, PartialEq, Eq)]
struct StorageVersion {
    external: i64,
    local: u64,
}

pub(super) struct CurrentExchangeCache {
    session_id: String,
    version: StorageVersion,
    state: Arc<CurrentExchangeState>,
}

#[derive(Default, PartialEq)]
pub(crate) struct CurrentExchangeState {
    pub(crate) latest: Option<AdmissionExchange>,
    pending: Option<String>,
}

#[derive(Clone, Deserialize, PartialEq)]
pub(crate) struct AdmissionExchange {
    pub(crate) id: String,
    pub(crate) state: crate::exchange::ExchangeState,
    pub(crate) disposition: crate::exchange::HistoryDisposition,
    pub(crate) check_setup: Option<crate::checks::CheckSetupState>,
    pub(crate) created_at_ms: i64,
}

pub(crate) struct ExchangeFrontier {
    pub(crate) id: String,
    pub(crate) state: crate::exchange::ExchangeState,
    pub(crate) turn_count: usize,
    pub(crate) last_turn: Option<crate::provider::TurnAddress>,
}

impl SqliteStore {
    /// Read the latest root exchange and its turn boundary without opening its content.
    pub(crate) fn latest_exchange_frontier(
        &self,
        session_id: &str,
    ) -> Result<Option<ExchangeFrontier>> {
        return self.event_exchange_frontier(session_id);
    }

    fn event_exchange_frontier(&self, session_id: &str) -> Result<Option<ExchangeFrontier>> {
        let record = self
            .connection
            .query_row(
                "WITH latest AS (
                 SELECT id, state FROM exchange
                 WHERE session_id = ?1 AND retracted_at_ms IS NULL
                 ORDER BY opening_source_event_id DESC LIMIT 1
             ), started AS (
                 SELECT turn.id FROM latest JOIN turn ON turn.exchange_id = latest.id
                 WHERE turn.started_at_ms IS NOT NULL
             )
             SELECT latest.id, latest.state, (SELECT count(*) FROM started),
                 (SELECT id FROM started ORDER BY id DESC LIMIT 1)
             FROM latest",
                [session_id],
                |row| {
                    Ok((
                        read_id(row, 0)?,
                        row.get::<_, StateCode<crate::exchange::ExchangeState>>(1)?
                            .0,
                        row.get::<_, i64>(2)?,
                        read_optional_id(row, 3)?,
                    ))
                },
            )
            .optional()?;
        record
            .map(|(id, state, turn_count, last_turn)| {
                let last_turn = last_turn
                    .map(|turn_id| {
                        let turn_id = forge_provider_api::TurnId::new(turn_id)?;
                        let thread_id = crate::provider::ThreadOwner::root(session_id).thread_id();
                        Ok::<_, anyhow::Error>(crate::provider::TurnAddress {
                            scope: forge_provider_api::InvocationScope {
                                thread_id: thread_id.clone(),
                                exchange_id: id.as_str().into(),
                                turn_id: turn_id.clone(),
                            },
                            thread_id,
                            turn_id,
                        })
                    })
                    .transpose()?;
                Ok(ExchangeFrontier {
                    id,
                    state,
                    turn_count: usize::try_from(turn_count)?,
                    last_turn,
                })
            })
            .transpose()
    }

    /// Reuses current admission state until this connection or another writer changes storage.
    /// Refreshes only admission fields and pending-question identity on one read snapshot.
    /// Failed refreshes retain the previous cache but return the storage error to the caller.
    pub(crate) fn current_exchange_state(
        &self,
        session_id: &str,
    ) -> Result<Arc<CurrentExchangeState>> {
        let version = StorageVersion {
            external: self
                .connection
                .pragma_query_value(None, "data_version", |row| row.get(0))?,
            local: self.connection.total_changes(),
        };
        // A caller-owned transaction can roll back or hold an older snapshot. Never let it
        // consume or publish the cache used by subsequent autocommit reads.
        if !self.connection.is_autocommit() {
            return self.read_current_exchange_state(session_id).map(Arc::new);
        }
        if let Some(cached) = self.current_exchange.borrow().as_ref()
            && cached.session_id == session_id
            && cached.version == version
        {
            return Ok(cached.state.clone());
        }
        // Capture the version before opening the snapshot. A concurrent commit can cause
        // an extra refresh, but cannot label an old snapshot with the newer version.
        let refreshed = self.read_snapshot(|| self.read_current_exchange_state(session_id))?;
        let state = match self.current_exchange.borrow().as_ref() {
            Some(cached) if cached.session_id == session_id && *cached.state == refreshed => {
                cached.state.clone()
            }
            _ => Arc::new(refreshed),
        };
        *self.current_exchange.borrow_mut() = Some(CurrentExchangeCache {
            session_id: session_id.to_owned(),
            version,
            state: state.clone(),
        });
        Ok(state)
    }

    /// Check whether retained conversation history follows this exchange for the same agent.
    pub(crate) fn has_later_current_exchange(&self, exchange: &Exchange) -> Result<bool> {
        return Ok(self.connection.query_row(
            "SELECT EXISTS (
                    SELECT 1 FROM exchange AS candidate
                    WHERE candidate.session_id = ?1
                       AND candidate.history_disposition = 0
                       AND candidate.retracted_at_ms IS NULL
                       AND candidate.opening_source_event_id > (
                           SELECT opening_source_event_id FROM exchange
                           WHERE id = ?2 AND session_id = ?1
                       )
                 )",
            params![exchange.session_id, row_id(&exchange.id)?],
            |row| row.get(0),
        )?);
    }

    /// Check automatic naming eligibility without loading root content or output.
    pub(crate) fn has_current_root_exchange(&self, session_id: &str) -> Result<bool> {
        return Ok(self.connection.query_row(
            "SELECT EXISTS (
                    SELECT 1 FROM exchange WHERE session_id = ?1 AND history_disposition = 0
                    AND retracted_at_ms IS NULL
                 )",
            [session_id],
            |row| row.get(0),
        )?);
    }

    /// Read the exact exchange header that authorizes delivery of a completed check result.
    pub(crate) fn accepts_check_result(&self, session_id: &str, exchange_id: &str) -> Result<bool> {
        self.event_accepts_check_result(session_id, exchange_id)
    }

    pub(crate) fn latest_exchange(&self, session_id: &str) -> Result<Option<Exchange>> {
        let read = || {
            let id: Option<String> = self
                .connection
                .query_row(
                    "SELECT id FROM exchange WHERE session_id = ?1 AND retracted_at_ms IS NULL
                     ORDER BY opening_source_event_id DESC LIMIT 1",
                    [session_id],
                    |row| read_id(row, 0),
                )
                .optional()?;
            return match id {
                Some(id) => self.load_event_exchange(&id),
                None => Ok(None),
            };
        };
        if self.connection.is_autocommit() {
            self.read_snapshot(read)
        } else {
            read()
        }
    }

    pub(crate) fn exchange_in_state(
        &self,
        session_id: &str,
        state: crate::exchange::ExchangeState,
    ) -> Result<Option<Exchange>> {
        let read = || {
            return match self.exchange_id_in_state(session_id, state)? {
                Some(id) if state == crate::exchange::ExchangeState::Finalizing => {
                    self.load_event_exchange_metadata(&id)
                }
                Some(id) => self.load_event_exchange(&id),
                None => Ok(None),
            };
        };
        if self.connection.is_autocommit() {
            self.read_snapshot(read)
        } else {
            read()
        }
    }

    /// Identify the next root exchange that needs settlement without loading its history.
    pub(crate) fn exchange_id_in_state(
        &self,
        session_id: &str,
        state: crate::exchange::ExchangeState,
    ) -> Result<Option<String>> {
        return Ok(self
            .connection
            .query_row(
                "SELECT id FROM exchange WHERE session_id = ?1 AND state = ?2
                 AND retracted_at_ms IS NULL ORDER BY opening_source_event_id LIMIT 1",
                params![session_id, StateCode(state)],
                |row| read_id(row, 0),
            )
            .optional()?);
    }

    pub(crate) fn pending_exchange(&self, session_id: &str) -> Result<Option<Exchange>> {
        return self.read_snapshot(|| {
            match self.event_latest_interaction_elicitation(session_id)? {
                Some((id, _)) => self.load_exchange(&id),
                None => Ok(None),
            }
        });
    }

    fn read_current_exchange_state(&self, session_id: &str) -> Result<CurrentExchangeState> {
        let latest = self
            .connection
            .query_row(
                "SELECT id, state, history_disposition, opened_at_ms FROM exchange
             WHERE session_id = ?1 AND retracted_at_ms IS NULL
             ORDER BY opening_source_event_id DESC LIMIT 1",
                [session_id],
                |row| {
                    Ok(AdmissionExchange {
                        id: read_id(row, 0)?,
                        state: row
                            .get::<_, StateCode<crate::exchange::ExchangeState>>(1)?
                            .0,
                        disposition: row
                            .get::<_, StateCode<crate::exchange::HistoryDisposition>>(2)?
                            .0,
                        check_setup: None,
                        created_at_ms: row.get(3)?,
                    })
                },
            )
            .optional()?;
        let pending = self.event_waiting_exchanges(session_id)?.pop();
        return Ok(CurrentExchangeState { latest, pending });
    }
}
