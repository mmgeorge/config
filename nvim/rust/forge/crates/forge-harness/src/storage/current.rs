use super::*;
use forge_harness_storage::exchange::current as admission;
pub(crate) use forge_harness_storage::exchange::current::CurrentExchangeState;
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

pub(crate) struct ExchangeFrontier {
    pub(crate) id: String,
    pub(crate) turn_count: usize,
    pub(crate) last_turn: Option<crate::provider::TurnAddress>,
}

impl SqliteStore {
    /// Read the latest root exchange and its turn boundary without opening its content.
    pub(crate) fn latest_exchange_frontier(
        &self,
        session_id: &str,
    ) -> Result<Option<ExchangeFrontier>> {
        let record = admission::latest_exchange_frontier(&self.connection, session_id)?;
        record
            .map(
                |admission::ExchangeFrontier {
                     id,
                     turn_count,
                     last_turn,
                 }| {
                    let last_turn = last_turn
                        .map(|turn_id| {
                            let turn_id = forge_provider_api::TurnId::new(turn_id)?;
                            let thread_id =
                                crate::provider::ThreadOwner::root(session_id).thread_id();
                            Ok::<_, crate::HarnessError>(crate::provider::TurnAddress {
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
                        turn_count: usize::try_from(turn_count)?,
                        last_turn,
                    })
                },
            )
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

    /// Check automatic naming eligibility without loading root content or output.
    pub(crate) fn has_current_root_exchange(&self, session_id: &str) -> Result<bool> {
        admission::has_current_root_exchange(&self.connection, session_id)
            .map_err(crate::HarnessError::from)
    }

    pub(crate) fn latest_exchange(&self, session_id: &str) -> Result<Option<Exchange>> {
        let read = || {
            let id = admission::latest_exchange_id(&self.connection, session_id)?;
            match id {
                Some(id) => self.load_event_exchange(&id),
                None => Ok(None),
            }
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
        let read = || match self.exchange_id_in_state(session_id, state)? {
            Some(id) if state == crate::exchange::ExchangeState::Finalizing => {
                self.load_event_exchange_metadata(&id)
            }
            Some(id) => self.load_event_exchange(&id),
            None => Ok(None),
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
        let Some(resident) = self.resident_admission(session_id)? else {
            return Ok(None);
        };
        for id in resident.open_exchange_ids()? {
            if admission::exchange_in_state(&self.connection, session_id, &id, state)? {
                return Ok(Some(id));
            }
        }
        Ok(None)
    }

    pub(crate) fn pending_exchange(&self, session_id: &str) -> Result<Option<Exchange>> {
        self.read_snapshot(
            || match self.event_latest_interaction_elicitation(session_id)? {
                Some((id, _)) => self.load_exchange(&id),
                None => Ok(None),
            },
        )
    }

    fn read_current_exchange_state(&self, session_id: &str) -> Result<CurrentExchangeState> {
        admission::read_current_exchange_state(&self.connection, session_id)
            .map_err(crate::HarnessError::from)
    }
}
