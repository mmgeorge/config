//! Read the active session’s native task list.

use super::CopilotProvider;
use forge_provider_api::session::BindingId;
use forge_provider_api::{OperationContext, ProviderError, ProviderOperation};
use forge_provider_runtime::running_operation;

pub(super) async fn read_todos(
    adapter: &CopilotProvider,
    context: OperationContext,
    id: &BindingId,
) -> Result<Vec<forge_provider_api::Todo>, ProviderError> {
    let operation = ProviderOperation::GetTodos;
    let cancellation = context.cancellation().clone();
    let provider = adapter.clone();
    let id = id.clone();
    adapter.operations
        .run_native(context, operation, async move {
            running_operation::check()?;
            let thread = provider.binding(&id, operation)?.thread(operation)?;
            tokio::select! {
                biased;
                _ = cancellation.cancelled() => Err(ProviderError::Cancelled),
                result = thread.get_todos() => result,
            }
        })
        .await
}
