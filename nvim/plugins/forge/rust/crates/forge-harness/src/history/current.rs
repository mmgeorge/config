use super::*;
use forge_history::exchange::current as admission;

impl SqliteStore {
    pub(crate) fn follow_up_check_setup(
        &self,
        session_id: &str,
    ) -> Result<Option<(forge_exchange::checks::CheckSetupState, i64)>> {
        Ok(admission::follow_up_check_setup(
            &self.connection,
            session_id,
        )?)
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
                Some(id) => self.load_exchange(&id),
                None => Ok(None),
            }
        };
        if self.connection.is_autocommit() {
            self.read_snapshot(read)
        } else {
            read()
        }
    }

    pub(crate) fn pending_exchange(&self, session_id: &str) -> Result<Option<Exchange>> {
        self.read_snapshot(|| match self.latest_exchange_elicitation(session_id)? {
            Some((id, _)) => self.load_exchange(&id),
            None => Ok(None),
        })
    }
}
