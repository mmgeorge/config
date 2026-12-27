//! Compact the history of an idle session.

use {
  super::CopilotProvider,
  forge_provider_api::{
    CompactionRequest, CompactionResult, EventScope, ProviderError, ProviderErrorKind,
    ProviderOperation, session::BindingId,
  },
  forge_provider_runtime::{error::failure, running_operation},
};

const OPERATION: ProviderOperation = ProviderOperation::ThreadCompact;

pub(super) async fn compact_history(
  adapter: &CopilotProvider,
  id: &BindingId,
  request: CompactionRequest,
) -> Result<CompactionResult, ProviderError> {
  let operation = running_operation::current()
    .ok_or_else(|| failure(OPERATION, ProviderErrorKind::OperationConflict))?;
  request.validate_context(&operation.context)?;
  let binding = adapter.binding(id, OPERATION)?;
  if !matches!(&request.scope, EventScope::SessionOperation { thread_id, .. } if thread_id == &binding.owner)
  {
    return Err(failure(OPERATION, ProviderErrorKind::WrongInvocation));
  }
  binding.fence_on_interrupt();
  let _admission = binding.admission.lock().await;
  binding.require_open(OPERATION)?;
  binding.require_idle(OPERATION)?;
  binding
    .compact(operation.context.id().as_str().to_owned())
    .await
}
