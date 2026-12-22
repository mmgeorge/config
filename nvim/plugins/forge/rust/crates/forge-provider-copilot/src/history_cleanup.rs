//! Collect private native history after its session releases the SDK router.

use crate::handle::CopilotClient;
use crate::runtime::CopilotRuntime;
use copilot_sdk::SessionId;
use forge_provider_api::{ProviderError, ProviderFailureKind, ProviderOperation};
use forge_provider_runtime::error::{LockUnpoisoned, failure};
use std::sync::Arc;

#[derive(Clone)]
enum Stage {
    Pending,
    Deleting(Arc<crate::runtime::CopilotRuntime>),
    Stopping {
        runtime: Arc<crate::runtime::CopilotRuntime>,
        deletion: Result<(), ProviderError>,
    },
    Complete,
}

/// Retain a private history deletion and its cleanup client across cancellation.
pub(super) struct HistoryCleanup {
    state: std::sync::Mutex<Stage>,
}

impl Default for HistoryCleanup {
    fn default() -> Self {
        Self {
            state: std::sync::Mutex::new(Stage::Pending),
        }
    }
}

impl HistoryCleanup {
    /// Get the retained cleanup runtime if history removal outlived its waiter.
    pub(super) fn active_runtime(&self) -> Option<Arc<crate::runtime::CopilotRuntime>> {
        match &*self.state.lock_unpoisoned() {
            Stage::Deleting(runtime) | Stage::Stopping { runtime, .. } => Some(runtime.clone()),
            Stage::Pending | Stage::Complete => None,
        }
    }

    /// Delete the selected private history and collect any independent cleanup process.
    pub(super) async fn delete(
        &self,
        original: &CopilotClient,
        id: &SessionId,
        workspace: &str,
        factory: Option<&CopilotRuntime>,
    ) -> Result<(), ProviderError> {
        // The retained close task is the only writer. Instance recovery can take a snapshot.
        let mut state = self.state.lock_unpoisoned().clone();
        if matches!(state, Stage::Complete) {
            return Ok(());
        }
        if !original.generation.is_collected() {
            delete_native_history(&original.inner, id).await?;
            *self.state.lock_unpoisoned() = Stage::Complete;
            return Ok(());
        }
        if matches!(state, Stage::Pending) {
            let factory = factory.ok_or_else(|| {
                failure(
                    ProviderOperation::ThreadClose,
                    ProviderFailureKind::Transport,
                )
            })?;
            state = Stage::Deleting(Arc::new(factory.cleanup_runtime()));
            *self.state.lock_unpoisoned() = state.clone();
        }
        if let Stage::Deleting(runtime) = state {
            let deletion = match runtime.client(workspace).await {
                Ok(client) => delete_native_history(&client.inner, id).await,
                Err(error) => Err(error),
            };
            state = Stage::Stopping { runtime, deletion };
            *self.state.lock_unpoisoned() = state.clone();
        }
        let Stage::Stopping { runtime, deletion } = state else {
            unreachable!("history cleanup retains its active stage");
        };
        if let Err(collection) = runtime.shutdown().await {
            return Err(match deletion {
                Ok(()) => collection,
                Err(deletion) => ProviderError::Combined {
                    primary: Box::new(deletion),
                    secondary: vec![collection],
                },
            });
        }
        *self.state.lock_unpoisoned() = if deletion.is_ok() {
            Stage::Complete
        } else {
            Stage::Pending
        };
        deletion
    }
}

/// Accept only the native not-found proof as successful idempotent history deletion.
async fn delete_native_history(
    client: &copilot_sdk::Client,
    id: &SessionId,
) -> Result<(), ProviderError> {
    match client.delete_session(id).await {
        Ok(()) => Ok(()),
        Err(error)
            if matches!(
                error.kind(),
                copilot_sdk::ErrorKind::Session(copilot_sdk::SessionErrorKind::NotFound(_))
            ) =>
        {
            Ok(())
        }
        Err(error) => Err(crate::error::sdk_failure(
            ProviderOperation::ThreadClose,
            ProviderFailureKind::Transport,
            error,
        )),
    }
}
