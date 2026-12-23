//! Read the session snapshot for the check completion RPC.

use super::*;

impl SessionState {
    /// Read the current snapshot after verifying workspace restoration has settled.
    pub(crate) fn check_completion_snapshot(&self) -> Result<LiveSessionSnapshot> {
        self.require_restore_recovered()?;
        self.snapshot()
    }
}
