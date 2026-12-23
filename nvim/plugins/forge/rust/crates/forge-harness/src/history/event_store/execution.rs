use crate::error::Result;
use crate::{
    history::{SqliteStore, writer::HistoryWriter},
    session::provider::ScopeOwner,
};
use forge_provider_api::InvocationScope;

use super::turn::{TurnFinish, TurnOwner};

impl SqliteStore {
    /// Settle a dispatched request for which the adapter proved non-consumption and collection.
    pub(crate) async fn persist_unconsumed_turn(
        root: &std::path::Path,
        scope: InvocationScope,
        failure: forge_provider_api::ProviderFailure,
        occurred_at_ms: i64,
    ) -> Result<()> {
        let root = root.to_owned();
        tokio::task::spawn_blocking(move || {
            HistoryWriter::for_root(&root)?.commit(move |transaction| {
                let owner = scope.owner();
                let turn = TurnOwner {
                    session_id: owner.session_id().as_str(),
                    exchange_id: scope.exchange_id.as_str(),
                    turn_id: scope.turn_id.as_str(),
                };
                let changed = super::turn::record::settle(
                    transaction,
                    turn,
                    occurred_at_ms,
                    None,
                    &TurnFinish {
                        outcome: forge_provider_api::turn::TurnOutcome::Failed {
                            error: failure,
                            retry: forge_provider_api::turn::RetryDecision::NotAllowed,
                        },
                        checkpoint_id: None,
                        observed_duration_ms: None,
                        reported_duration_ms: None,
                        cause: None,
                    },
                )?;
                forge_history::ensure!(
                    changed || super::turn::record::retained_finish(transaction, turn)?.is_some(),
                    "non-consumption evidence has no admitted turn"
                );
                Ok(())
            })
        })
        .await?
        .map_err(crate::HarnessError::from)
    }
}
