use super::turn::addressed_owner;
use crate::error::Result;
use crate::storage::SqliteStore;
use forge_exchange::ThreadUsageBaseline;
pub(in crate::storage) use forge_harness_storage::usage::{
    SessionTokenSpend, SettledUsage, UsageTurn, commit_completion, commit_resident_usage,
    retain_baseline,
};
use forge_provider_api::{TurnAddress, TurnUsageReport};
impl SqliteStore {
    /// Sum committed token expenditure for the root and its managed descendants.
    pub(crate) fn session_token_spend(&self, root: &str) -> Result<SessionTokenSpend> {
        let mut spend = SessionTokenSpend::default();
        self.usage_turns(root, false, |turn| {
            spend.add(
                turn.profile.is_some(),
                [turn.breakdown[0], turn.breakdown[1]],
            );
            Ok(())
        })?;
        Ok(spend)
    }

    /// Read usage-bearing turns and their original session identities from one snapshot.
    pub(crate) fn usage_turns(
        &self,
        root: &str,
        include_model: bool,
        mut add: impl FnMut(UsageTurn<'_>) -> Result<()>,
    ) -> Result<()> {
        self.read_snapshot(|| {
            forge_harness_storage::usage::usage_turns(
                &self.connection,
                root,
                include_model,
                |turn| add(turn).map_err(forge_harness_storage::StorageError::from),
            )
            .map_err(crate::HarnessError::from)
        })
    }
    /// Load the latest visible cumulative baseline once when an owner attaches or rewinds.
    pub(crate) fn following_session_metrics(
        &self,
        session_id: &str,
    ) -> Result<Option<(String, Vec<ThreadUsageBaseline>)>> {
        self.read_snapshot(|| {
            forge_harness_storage::usage::following_session_metrics(&self.connection, session_id)
                .map_err(crate::HarnessError::from)
        })
    }
    pub(in crate::storage) fn save_event_settled_usage(
        &mut self,
        session_id: &str,
        address: &TurnAddress,
        report: &TurnUsageReport,
    ) -> Result<SettledUsage> {
        let owner = addressed_owner(session_id, address)?;
        forge_harness_storage::usage::save_settled_usage(
            &mut self.connection,
            owner,
            address,
            report,
        )
        .map_err(crate::HarnessError::from)
    }
}
