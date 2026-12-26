//! Rewind persisted thread history.

use super::CopilotProvider;
use forge_provider_api::session::BindingId;
use forge_provider_api::{ProviderError, ProviderOperation, ThreadRewindRequest};

const OPERATION: ProviderOperation = ProviderOperation::ThreadRewind;

impl CopilotProvider {
    /// Rewind an idle binding's thread to a recorded turn checkpoint.
    pub(super) async fn rewind_thread(
        &self,
        id: &BindingId,
        request: ThreadRewindRequest,
    ) -> Result<(), ProviderError> {
        let binding = self.binding(id, OPERATION)?;
        let _admission = binding.admission.lock().await;
        binding.require_open(OPERATION)?;
        binding.require_idle(OPERATION)?;
        binding
            .thread(OPERATION)?
            .rewind_after(request.after.as_ref().map(|checkpoint| checkpoint.as_str()))
            .await
    }
}
