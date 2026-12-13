use super::*;

impl MockProvider {
    pub(super) async fn list_terminals(
        &self,
        context: OperationContext,
        binding: &BindingId,
    ) -> Result<forge_provider_api::terminal::TerminalInventory, ProviderError> {
        let payload = binding.clone();
        let operation = MockOperation::new(context.clone());
        let native_operation = operation.clone();
        let native = self.clone();
        let native_binding = binding.clone();

        self.operations
            .terminal_list
            .observe(
                context,
                ProviderOperation::TerminalList,
                payload,
                async move {
                    let completed = native_operation.clone();
                    let result = native
                        .terminal_list_native(native_operation, &native_binding)
                        .await;
                    completed.complete();
                    result
                },
                move |reason| {
                    let (observation, dispatched) =
                        operation.interrupt(reason, ProviderOperation::TerminalList);
                    Interruption::new(observation, async move {
                        match dispatched {
                            NativeDispatch::Preparing => Ok(()),
                            NativeDispatch::Dispatched => Ok(()),
                        }
                    })
                },
            )
            .await
    }

    async fn terminal_list_native(
        &self,
        operation: MockOperation,
        _binding: &BindingId,
    ) -> Result<forge_provider_api::terminal::TerminalInventory, ProviderError> {
        operation.admit(ProviderOperation::TerminalList)?;
        Err(
            capability::UnsupportedCapability(capability::ProviderFeature::BackgroundTerminals)
                .into(),
        )
    }

    pub(super) async fn terminate_terminal(
        &self,
        context: OperationContext,
        binding: &BindingId,
        terminal: &forge_provider_api::terminal::TerminalId,
    ) -> Result<(), ProviderError> {
        let payload = (binding.clone(), terminal.clone());
        let operation = MockOperation::new(context.clone());
        let native_operation = operation.clone();
        let native = self.clone();
        let native_binding = binding.clone();
        let native_terminal = terminal.clone();

        self.operations
            .terminal_terminate
            .observe(
                context,
                ProviderOperation::TerminalTerminate,
                payload,
                async move {
                    let completed = native_operation.clone();
                    let result = native
                        .terminal_terminate_native(
                            native_operation,
                            &native_binding,
                            &native_terminal,
                        )
                        .await;
                    completed.complete();
                    result
                },
                move |reason| {
                    let (observation, dispatched) =
                        operation.interrupt(reason, ProviderOperation::TerminalTerminate);
                    Interruption::new(observation, async move {
                        match dispatched {
                            NativeDispatch::Preparing => Ok(()),
                            NativeDispatch::Dispatched => Ok(()),
                        }
                    })
                },
            )
            .await
    }

    async fn terminal_terminate_native(
        &self,
        operation: MockOperation,
        _binding: &BindingId,
        _terminal: &forge_provider_api::terminal::TerminalId,
    ) -> Result<(), ProviderError> {
        operation.admit(ProviderOperation::TerminalTerminate)?;
        Err(
            capability::UnsupportedCapability(capability::ProviderFeature::BackgroundTermination)
                .into(),
        )
    }
}
