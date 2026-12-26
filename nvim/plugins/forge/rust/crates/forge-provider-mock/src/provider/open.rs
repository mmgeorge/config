use super::*;

impl MockProvider {
    pub(super) async fn open(
        &self,
        request: SessionRequest,
    ) -> Result<OpenedSession, ProviderError> {
        let _admission = self.admission.lock().await;
        let binding = BindingId::new(uuid::Uuid::new_v4().to_string()).expect("UUID is nonempty");
        self.validate_open(&request).await?;
        self.install_session(request, binding).await
    }

    async fn validate_open(&self, request: &SessionRequest) -> Result<(), ProviderError> {
        running_operation::check()?;
        if self
            .shutting_down
            .load(std::sync::atomic::Ordering::Acquire)
        {
            return Err(failure(
                ProviderOperation::ThreadOpen,
                ProviderErrorKind::BindingClosed,
            ));
        }
        validate_model_selection(&request.configuration.model)?;
        let isolated = matches!(request.history, SessionHistory::Temporary);
        if isolated && (!request.tools.is_empty() || request.tool_endpoint.is_some()) {
            return Err(failure(
                ProviderOperation::ThreadOpen,
                ProviderErrorKind::Policy,
            ));
        }
        if self
            .thread_bindings
            .lock()
            .await
            .contains_key(&request.thread_id)
        {
            return Err(failure(
                ProviderOperation::ThreadOpen,
                ProviderErrorKind::ResourceConflict,
            ));
        }
        Ok(())
    }

    async fn install_session(
        &self,
        request: SessionRequest,
        binding_id: BindingId,
    ) -> Result<OpenedSession, ProviderError> {
        let isolated = matches!(request.history, SessionHistory::Temporary);
        let provider_session_id = request.history.resume_id().cloned().or_else(|| {
            Some(
                uuid::Uuid::new_v4()
                    .to_string()
                    .try_into()
                    .expect("UUID is nonempty"),
            )
        });
        let binding = SessionBinding {
            thread_id: request.thread_id.clone(),
            id: binding_id.clone(),
            provider_session_id,
        };
        let owner_scope = EventScope::Binding {
            thread_id: request.thread_id.clone(),
        };
        let (sink, events) = events::channel(binding_id.clone(), owner_scope);
        let SessionConfiguration {
            model,
            access,
            approval,
            resources: _,
        } = request.configuration;
        let session = Arc::new(MockSession {
            todos: Mutex::new(Vec::new()),
            binding: binding.clone(),
            thread_id: request.thread_id.clone(),
            accepted_inputs: self.accepted_inputs.clone(),
            sink,
            _resource_lease: request.resource_lease,
            model: Mutex::new(model),
            invocation_model: Mutex::new(None),
            access: Mutex::new(access),
            approval: Mutex::new(approval),
            state: std::sync::Mutex::new(MockBindingState::Open),
            isolated,
            settlements: Mutex::new(HashMap::new()),
            terminal: Mutex::new(None),
            operation: Mutex::new(()),
            admission: Mutex::new(()),
            active: Mutex::new(None),
            collection_barrier: Mutex::new(None),
            control: self.control.clone(),
        });
        let mut bindings = self.bindings.lock().await;
        let mut thread_bindings = self.thread_bindings.lock().await;
        running_operation::start_mutation()?;
        let identity_writer = session.sink.activity_writer();
        bindings.insert(binding_id.clone(), session);
        thread_bindings.insert(request.thread_id, binding_id);
        drop(thread_bindings);
        drop(bindings);
        if let Some(history) = &binding.provider_session_id {
            identity_writer
                .send_wait(AdapterActivity::Thread {
                    thread_id: binding.thread_id.clone(),
                    event: ThreadEvent::IdentityResolved(history.clone()),
                })
                .await?;
        }
        Ok(OpenedSession {
            binding,
            capabilities: mock_capabilities(),
            events,
        })
    }

    /// Close an allocated open result after its allocation boundary has completed.
    pub(super) async fn close_bound_thread(
        &self,
        thread_id: &ThreadId,
    ) -> Result<(), ProviderError> {
        let admission = self.admission.lock().await;
        let binding = self.thread_bindings.lock().await.get(thread_id).cloned();
        drop(admission);
        match binding {
            Some(binding) => self.close_binding(&binding).await,
            None => Ok(()),
        }
    }
}
