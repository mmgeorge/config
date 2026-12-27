//! Rewind persisted thread history.

use {
  super::CopilotProvider,
  forge_provider_api::{ProviderError, ProviderOperation, ThreadRewindRequest, session::BindingId},
};

const OPERATION: ProviderOperation = ProviderOperation::ThreadRewind;

/// Rewind an idle binding's thread to a recorded turn checkpoint.
pub(super) async fn rewind_thread(
  adapter: &CopilotProvider,
  id: &BindingId,
  request: ThreadRewindRequest,
) -> Result<(), ProviderError> {
  let binding = adapter.binding(id, OPERATION)?;
  let _admission = binding.admission.lock().await;
  binding.require_open(OPERATION)?;
  binding.require_idle(OPERATION)?;
  binding
    .thread(OPERATION)?
    .rewind_after(request.after.as_ref().map(|checkpoint| checkpoint.as_str()))
    .await
}
