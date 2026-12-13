use super::*;

impl MockProvider {
    pub(super) async fn todos(
        &self,
        context: OperationContext,
        binding: &BindingId,
    ) -> Result<Vec<forge_provider_api::Todo>, ProviderError> {
        let operation = ProviderOperation::GetTodos;
        context.check_admission(operation)?;
        let session = self.binding(binding, operation).await?;
        ensure_open(&session, operation)?;
        Ok(session.todos.lock().await.clone())
    }
}
