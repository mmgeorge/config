use super::matcher::PermissionRequest;
use crate::error::Result;
use crate::session::ApprovalMode;
use crate::session::provider::approval::{
    ApprovalCancellation, ApprovalResolution, Approvals, protected_target,
};
use crate::session::provider::{HarnessEventSink, ProviderError};
use async_trait::async_trait;
use forge_provider_api::permissions::{PermissionResponse, PermissionTarget, ProviderPermissions};
use std::sync::{Arc, Mutex as StandardMutex};

#[derive(Clone)]
struct PermissionState {
    callback_permit: Option<crate::session::tasks::TaskCallbackPermit>,
    checkpoint: Option<crate::session::checkpoints::ToolGate>,
    thread: Option<crate::session::provider::ThreadIdentity>,
    approval_mode: ApprovalMode,
    approval_source: crate::session::provider::ApprovalSource,
    lsp_mutations: bool,
    /// Reject every native tool, command, and file request, as Background generation requires.
    tool_free: bool,
    event_sink: Option<HarnessEventSink>,
}

#[derive(Clone, Copy, Eq, PartialEq)]
enum PermissionOrigin {
    Ordinary,
    SessionStorage,
}

/// Own the authorization and checkpoint context used by native provider callbacks.
pub(crate) struct ProviderPermissionContext {
    approvals: Arc<Approvals>,
    host_tools: Box<[&'static str]>,
    state: StandardMutex<PermissionState>,
    provider_fence: std::sync::OnceLock<Arc<std::sync::atomic::AtomicBool>>,
    cancellation: Arc<ApprovalCancellation>,
    tool_admission: Option<Arc<crate::session::provider::tool_admission::ToolAdmission>>,
    ownership: Option<Arc<StandardMutex<forge_provider_bindings::ownership::OwnershipRegistry>>>,
}

impl ProviderPermissionContext {
    /// Check immutable invocation routing before or after an asynchronous permission decision.
    fn matches_scope(&self, scope: &forge_provider_api::InvocationScope) -> bool {
        !self.cancellation.is_cancelled()
            && self
                .provider_fence
                .get()
                .is_none_or(|fence| !fence.load(std::sync::atomic::Ordering::Acquire))
            && self.state.lock().is_ok_and(|state| {
                state
                    .event_sink
                    .as_ref()
                    .and_then(|sink| sink.scope().invocation())
                    .is_some_and(|active| active == scope)
            })
    }

    /// Create a callback that can start accepting requests when the provider opens.
    pub(crate) fn new(approvals: Arc<Approvals>) -> Self {
        Self {
            approvals,
            host_tools: Box::new([]),
            provider_fence: std::sync::OnceLock::new(),
            cancellation: Arc::new(ApprovalCancellation::default()),
            tool_admission: None,
            ownership: None,
            state: StandardMutex::new(PermissionState {
                callback_permit: None,
                checkpoint: None,
                thread: None,
                approval_mode: ApprovalMode::Ask,
                approval_source: crate::session::provider::ApprovalSource::Managed,
                lsp_mutations: false,
                tool_free: false,
                event_sink: None,
            }),
        }
    }

    /// Bind host-tool identities from the catalog advertised for this invocation.
    pub(crate) fn with_host_tools(
        mut self,
        definitions: &[forge_provider_api::control::ControlToolDefinition],
    ) -> Self {
        self.host_tools = definitions
            .iter()
            .map(|definition| definition.name)
            .collect();
        self
    }

    /// Attach the root foreground's permission settlement tracker before callbacks bind.
    pub(crate) fn track_tool_work(
        mut self,
        tool_admission: Option<Arc<crate::session::provider::tool_admission::ToolAdmission>>,
    ) -> Self {
        self.tool_admission = tool_admission;
        self
    }

    /// Reject every later request from this invocation, including those of its native children.
    ///
    /// Background generation returns text only, so no provider tool may run on its behalf,
    /// whatever saved rules, approval mode, or access scope would otherwise allow.
    pub(crate) fn deny_all_tools(&self) -> Result<()> {
        self.state
            .lock()
            .map_err(|_| crate::error::HarnessError::Poisoned("permission state lock poisoned"))?
            .tool_free = true;
        Ok(())
    }

    /// Bind the exact provider quarantine latch before admitting native callbacks.
    pub(crate) fn bind_provider_fence(
        &self,
        fence: Arc<std::sync::atomic::AtomicBool>,
    ) -> Result<()> {
        self.provider_fence.set(fence).map_err(|_| {
            crate::error::HarnessError::Rejected(
                "provider permission fence already installed".to_owned(),
            )
        })
    }

    /// Bind callbacks to the current invocation while retaining its native session directory.
    pub(crate) fn configure(
        &self,
        thread: crate::session::provider::ThreadIdentity,
        approval_mode: ApprovalMode,
        _workspace: String,
        event_sink: Option<HarnessEventSink>,
    ) -> Result<()> {
        crate::error::ensure!(
            !self.cancellation.is_cancelled(),
            "provider permission context is retired"
        );
        let mut state = self.state.lock().map_err(|_| {
            crate::error::HarnessError::Poisoned("provider permission context lock poisoned")
        })?;
        self.approvals
            .record_approval_mode(&thread, approval_mode)?;
        *state = PermissionState {
            callback_permit: None,
            checkpoint: None,
            thread: Some(thread),
            approval_mode,
            approval_source: crate::session::provider::ApprovalSource::Managed,
            lsp_mutations: false,
            tool_free: false,
            event_sink,
        };
        Ok(())
    }
}

impl ProviderPermissionContext {
    /// Cancel callbacks before disconnecting the provider.
    pub(crate) fn retire(&self) -> Result<()> {
        self.cancellation.cancel()
    }

    /// Capture the checkpoint and task permit before provider callbacks can run.
    pub(crate) fn bind_context(
        &self,
        context: Option<&crate::session::tools::ControlTurnContext>,
    ) -> Result<()> {
        let mut state = self.state.lock().map_err(|_| {
            crate::error::HarnessError::Poisoned("provider permission context lock poisoned")
        })?;
        state.checkpoint = context.and_then(|context| context.checkpoint.clone());
        state.lsp_mutations = context.is_some_and(|context| {
            crate::session::tools::lsp::allowed_mode(context.mode)
                && !context.question_discussion
                && context.lsp.as_ref().is_some_and(|scope| scope.available())
        });
        state.callback_permit = context.and_then(|context| context.callback_permit());
        Ok(())
    }
}

#[async_trait]
impl ProviderPermissions for ProviderPermissionContext {
    async fn before_child_tool(
        &self,
        parent: &forge_provider_api::InvocationScope,
        child: &forge_provider_api::TurnAddress,
    ) -> Result<(), ProviderError> {
        if !self.live_child(parent, child) {
            return Err(ProviderError::Cancelled);
        }
        self.before_tool(parent).await?;
        if !self.live_child(parent, child) {
            return Err(ProviderError::Cancelled);
        }
        Ok(())
    }

    async fn authorize_child_tool(
        &self,
        parent: &forge_provider_api::InvocationScope,
        child: &forge_provider_api::TurnAddress,
        request: PermissionRequest,
    ) -> PermissionResponse {
        if request.target_list.iter().any(|target| {
            matches!(target,
                PermissionTarget::HostTool { name } if !self.child_tool(name)
            )
        }) {
            return PermissionResponse::Deny {
                reason: Some("This tool requires the main agent.".into()),
            };
        }
        if self.before_child_tool(parent, child).await.is_err() {
            return PermissionResponse::Cancelled;
        }
        let response = self
            .authorize_request(parent, request, PermissionOrigin::Ordinary, Some(child))
            .await;
        if !self.live_child(parent, child) {
            return PermissionResponse::Cancelled;
        }
        response
    }

    async fn before_tool(
        &self,
        scope: &forge_provider_api::InvocationScope,
    ) -> std::result::Result<(), ProviderError> {
        if !self.matches_scope(scope) {
            return Err(ProviderError::Cancelled);
        }
        let checkpoint = self
            .state
            .lock()
            .map(|state| state.checkpoint.clone())
            .map_err(|_| {
                ProviderError::from(forge_provider_api::ProviderOperationError::new(
                    forge_provider_api::ProviderOperation::TurnStart,
                    forge_provider_api::ProviderErrorKind::Rejected,
                ))
                .with_source(std::sync::PoisonError::new(()))
            })?;
        if let Some(gate) = checkpoint {
            let mut cancelled = self.cancellation.subscribe();
            let result = tokio::select! {
                biased;
                _ = cancelled.wait_for(|cancelled| *cancelled) => return Err(ProviderError::Cancelled),
                result = gate.wait() => result,
            };
            result.map_err(|error| {
                ProviderError::from(forge_provider_api::ProviderOperationError::new(
                    forge_provider_api::ProviderOperation::TurnStart,
                    forge_provider_api::ProviderErrorKind::Rejected,
                ))
                .with_source(error)
            })?;
        }
        if !self.matches_scope(scope) {
            return Err(ProviderError::Cancelled);
        }
        Ok(())
    }

    async fn authorize(
        &self,
        scope: &forge_provider_api::InvocationScope,
        request: PermissionRequest,
    ) -> PermissionResponse {
        self.authorize_request(scope, request, PermissionOrigin::Ordinary, None)
            .await
    }

    async fn authorize_session_storage(
        &self,
        scope: &forge_provider_api::InvocationScope,
        request: PermissionRequest,
    ) -> PermissionResponse {
        self.authorize_request(scope, request, PermissionOrigin::SessionStorage, None)
            .await
    }
}

impl ProviderPermissionContext {
    /// Keep the original thread binding across retries.
    pub(crate) fn with_ownership(
        mut self,
        ownership: Arc<StandardMutex<forge_provider_bindings::ownership::OwnershipRegistry>>,
    ) -> Self {
        self.ownership = Some(ownership);
        self
    }

    pub(crate) fn child_tool(&self, name: &str) -> bool {
        self.host_tools.contains(&name) && forge_tools::Catalog.allows_child(name)
    }

    pub(crate) fn child_sink(
        &self,
        parent: &forge_provider_api::InvocationScope,
        child: &forge_provider_api::TurnAddress,
    ) -> Option<HarnessEventSink> {
        let proof = self
            .ownership
            .as_ref()?
            .lock()
            .ok()?
            .live_child(parent, child)
            .ok()?;
        let state = self.state.lock().ok()?;
        state.event_sink.as_ref()?.child_event_sink(&proof).ok()
    }

    pub(crate) fn live_child(
        &self,
        parent: &forge_provider_api::InvocationScope,
        child: &forge_provider_api::TurnAddress,
    ) -> bool {
        self.matches_scope(parent)
            && self.ownership.as_ref().is_some_and(|registry| {
                registry
                    .lock()
                    .is_ok_and(|registry| registry.live_child(parent, child).is_ok())
            })
    }

    /// Trace the permission decision without retaining the command or file targets.
    #[tracing::instrument(level = "trace", skip_all, fields(
        session_id = self.state.lock().ok().and_then(|state| {
            state.thread.as_ref().map(|thread| thread.session_id().to_string())
        }),
        provider = request.provider.as_str(),
        exchange_id = scope.exchange_id.as_str(),
        turn_id = child.map_or(scope, |child| &child.scope).turn_id.as_str(),
        request_id = request.id.as_str(),
        item_id = match &request.subject {
            forge_provider_api::permissions::PermissionSubject::Tool(id) => Some(id.as_str()),
            forge_provider_api::permissions::PermissionSubject::Unattached => None,
        },
    ))]
    async fn authorize_request(
        &self,
        scope: &forge_provider_api::InvocationScope,
        request: PermissionRequest,
        origin: PermissionOrigin,
        child: Option<&forge_provider_api::TurnAddress>,
    ) -> PermissionResponse {
        tracing::trace!(
            event_name = "adapter.permission.request",
            direction = "incoming"
        );
        let started = std::time::Instant::now();
        let response = self.decide_request(scope, request, origin, child).await;
        let (outcome, error) = match &response {
            PermissionResponse::Allow => ("allowed", None),
            PermissionResponse::Deny { reason } => ("denied", reason.as_deref()),
            PermissionResponse::Cancelled => ("cancelled", None),
        };
        tracing::trace!(
            event_name = "adapter.permission.response",
            direction = "outgoing",
            duration_ms = started.elapsed().as_millis() as u64,
            outcome,
            error,
        );
        response
    }

    /// Answer a request and record any refusal made before it reaches `Approvals`.
    async fn decide_request(
        &self,
        scope: &forge_provider_api::InvocationScope,
        request: PermissionRequest,
        origin: PermissionOrigin,
        child: Option<&forge_provider_api::TurnAddress>,
    ) -> PermissionResponse {
        let recorded = request.clone();
        let mut call = match self.tool_admission.as_ref() {
            Some(tool_admission) => match tool_admission
                .permission_call(child.map_or(scope, |child| &child.scope), &request.subject)
            {
                Ok(Some(call)) => Some(call),
                Ok(None) => {
                    return Denial::unavailable(
                        "Harness is changing write scope. Retry on the resumed turn.",
                    )
                    .response(None);
                }
                Err(error) => {
                    return Denial::unavailable(format!(
                        "Harness could not admit this permission request: {error}"
                    ))
                    .response(None);
                }
            },
            None => None,
        };
        let response = match self.evaluate_request(scope, request, origin, child).await {
            RequestDecision::Respond(response) => response,
            RequestDecision::Refuse {
                denial,
                response,
                event_sink,
                approval_source,
            } => {
                // A failed record leaves the provider's own denial on the row; the refusal stands.
                let _ = Approvals::record_policy_denial(
                    event_sink.as_ref(),
                    &recorded,
                    &denial.row_reason(),
                    approval_source,
                );
                response
            }
        };
        if matches!(response, PermissionResponse::Allow)
            && let Some(call) = &mut call
        {
            call.allow();
        }
        response
    }

    async fn evaluate_request(
        &self,
        scope: &forge_provider_api::InvocationScope,
        mut request: PermissionRequest,
        origin: PermissionOrigin,
        child: Option<&forge_provider_api::TurnAddress>,
    ) -> RequestDecision {
        if !self.matches_scope(scope) {
            return RequestDecision::Respond(
                Denial::unavailable("Provider session observation was retired.").response(None),
            );
        }
        for target in &mut request.target_list {
            if let PermissionTarget::HostTool { name } = target
                && !self.host_tools.contains(&name.as_str())
            {
                *target = PermissionTarget::Tool {
                    target: std::mem::take(name),
                };
            }
        }
        let (bound_mode, approval_source, event_sink, thread, callback_permit, tool_free) =
            match self.state.lock() {
                Ok(state) => (
                    state.approval_mode,
                    state.approval_source,
                    state.event_sink.clone(),
                    state.thread.clone(),
                    state.callback_permit.clone(),
                    state.tool_free,
                ),
                Err(_) => {
                    return RequestDecision::Respond(
                        Denial::unavailable("Harness permission context is unavailable.")
                            .response(None),
                    );
                }
            };
        let (event_sink, approval_source) = if let Some(child) = child {
            let Some(sink) = self.child_sink(scope, child) else {
                return RequestDecision::Respond(PermissionResponse::Cancelled);
            };
            (
                Some(sink),
                crate::session::provider::ApprovalSource::Provider,
            )
        } else {
            (event_sink, approval_source)
        };
        // A mode change also applies to callbacks already bound to this turn.
        let current_mode = || {
            thread
                .as_ref()
                .map(|thread| self.approvals.approval_mode(thread))
                .transpose()
                .map(|mode| mode.flatten().unwrap_or(bound_mode))
        };
        let approval_mode = match current_mode() {
            Ok(mode) => mode,
            Err(error) => {
                return RequestDecision::Respond(
                    Denial::unavailable(format!("Harness could not verify approval mode: {error}"))
                        .response(None),
                );
            }
        };
        let refuse = |denial: Denial| RequestDecision::Refuse {
            response: denial.response(Some(approval_mode)),
            denial,
            event_sink: event_sink.clone(),
            approval_source,
        };
        let mutating = origin != PermissionOrigin::SessionStorage
            && (request.target_list.is_empty()
                || request.target_list.iter().any(|target| match target {
                    PermissionTarget::Read { .. } => false,
                    PermissionTarget::UnknownFile { operation } => {
                        *operation != crate::session::approvals::directory::DirectoryOperation::Read
                    }
                    PermissionTarget::HostTool { name } => !forge_tools::is_read_only(name),
                    PermissionTarget::Unknown
                    | PermissionTarget::Command { .. }
                    | PermissionTarget::Write { .. }
                    | PermissionTarget::Network { .. }
                    | PermissionTarget::Mcp { .. }
                    | PermissionTarget::Elevate { .. }
                    | PermissionTarget::Tool { .. } => true,
                }));
        if mutating
            && let Some(permit) = &callback_permit
            && let Err(error) = permit.admit_mutation()
        {
            return refuse(Denial::policy(error.to_string()));
        }
        if tool_free {
            return refuse(Denial::policy(
                "Background generation has no tools. Return only the requested text from the supplied evidence.",
            ));
        }
        if let Some(permit) = &callback_permit
            && let Err(error) = permit.validate_scope()
        {
            return refuse(Denial::unavailable(format!(
                "Task authority changed before permission approval: {error:#}"
            )));
        }
        let shell_writer = request.target_list.iter().find_map(|target| match target {
            crate::session::approvals::matcher::PermissionTarget::Command { command, shell } => {
                crate::session::approvals::command::shell_file_writer(
                    command,
                    shell.unwrap_or_default(),
                )
            }
            _ => None,
        });
        // Writes-off decides first: a shell writer is still a write, and sending the model to a
        // file-editing tool that writes-off would refuse next only delays the real answer.
        if shell_writer.is_some()
            || request.target_list.iter().any(|target| {
                matches!(
                    target,
                    crate::session::approvals::matcher::PermissionTarget::Write { .. }
                        | crate::session::approvals::matcher::PermissionTarget::UnknownFile {
                            operation:
                                crate::session::approvals::directory::DirectoryOperation::Write
                        }
                )
            })
        {
            match self.approvals.writes_disabled(Some(scope)) {
                Ok(true) => return refuse(Denial::writes_off()),
                Ok(false) => {}
                Err(error) => {
                    return refuse(Denial::unavailable(format!(
                        "Harness permission evaluation failed: {error:#}"
                    )));
                }
            }
        }
        if let Some(writer) = shell_writer {
            return refuse(Denial::shell_writer(writer));
        }
        let protected = match self.approvals.store().read() {
            Ok(store) => protected_target(&request, &store),
            Err(_) => {
                return refuse(Denial::unavailable(
                    "Harness permission store is unavailable.",
                ));
            }
        };
        if protected {
            return refuse(Denial::policy("The target is protected by Harness."));
        }
        // Rename owns path authorization after the server computes the complete edit set.
        // Never open a generic host-tool approval before that fail-closed check.
        let is_rename = request.target_list.len() == 1
            && matches!(&request.target_list[0],
            crate::session::approvals::matcher::PermissionTarget::HostTool { name } if crate::session::tools::lsp::is_mutation(name));
        let lsp_mutations = if is_rename {
            match self.state.lock() {
                Ok(state) => state.lsp_mutations,
                Err(error) => {
                    return refuse(Denial::unavailable(format!(
                        "LSP rename permission state is unavailable: {error}"
                    )));
                }
            }
        } else {
            false
        };
        if lsp_mutations {
            let permission_store = self.approvals.store();
            let evaluation = permission_store
                .read()
                .map(|store| store.compiled().evaluate(&request));
            return match evaluation {
                Ok(Ok(evaluation))
                    if evaluation.decision
                        == crate::session::approvals::document::PermissionDecision::Allow
                        || (evaluation.decision
                            == crate::session::approvals::document::PermissionDecision::Ask
                            && evaluation.matched_pattern_list.is_empty()) =>
                {
                    RequestDecision::Respond(PermissionResponse::Allow)
                }
                Ok(Err(error)) => refuse(Denial::unavailable(format!(
                    "LSP rename policy evaluation failed: {error}"
                ))),
                Err(error) => refuse(Denial::unavailable(format!(
                    "LSP rename policy store is unavailable: {error}"
                ))),
                _ => refuse(Denial::policy(
                    "LSP rename is not allowed by the saved tool policy.",
                )),
            };
        }
        if origin == PermissionOrigin::SessionStorage {
            if request.target_list.is_empty()
                || request.target_list.iter().any(|target| {
                    !matches!(
                        target,
                        crate::session::approvals::matcher::PermissionTarget::Read { .. }
                            | crate::session::approvals::matcher::PermissionTarget::Write { .. }
                    )
                })
            {
                return refuse(Denial::policy(
                    "Invalid session storage permission request.",
                ));
            }
            let evaluation = self
                .approvals
                .store()
                .read()
                .map_err(|_| {
                    crate::error::HarnessError::Rejected("permission store unavailable".to_owned())
                })
                .and_then(|store| {
                    store
                        .compiled()
                        .evaluate(&request)
                        .map_err(crate::error::HarnessError::from)
                });
            return match evaluation {
                Ok(evaluation)
                    if evaluation.decision
                        != crate::session::approvals::document::PermissionDecision::Deny =>
                {
                    if !self.matches_scope(scope) {
                        refuse(Denial::unavailable(
                            "Provider session observation was retired.",
                        ))
                    } else {
                        RequestDecision::Respond(PermissionResponse::Allow)
                    }
                }
                Ok(_) => refuse(Denial::policy(
                    "Harness permission policy rejects this session file.",
                )),
                Err(error) => refuse(Denial::unavailable(format!(
                    "Harness permission evaluation failed: {error:#}"
                ))),
            };
        }
        let approval = self.approvals.authorize_scoped(
            approval_mode,
            request,
            child.cloned(),
            event_sink.as_ref(),
            Some(self.cancellation.clone()),
            approval_source,
        );
        let deny = |denial: Denial| RequestDecision::Respond(denial.response(Some(approval_mode)));
        tokio::pin!(approval);
        let mut cancelled = self.cancellation.subscribe();
        let resolution = tokio::select! {
            resolution = &mut approval => resolution,
            _ = async { let _ = cancelled.wait_for(|cancelled| *cancelled).await; } => {
                if let Err(error) = self.approvals.cancel_provider_approvals(&self.cancellation) {
                    return deny(Denial::unavailable(format!(
                        "Harness could not retire the pending approval: {error:#}"
                    )));
                }
                return RequestDecision::Respond(PermissionResponse::Cancelled);
            }
        };
        match resolution {
            Ok(
                ApprovalResolution::AllowOnce
                | ApprovalResolution::AllowExact
                | ApprovalResolution::AllowBroad,
            ) => {
                if !self.matches_scope(scope) {
                    if self.cancellation.is_cancelled() {
                        return RequestDecision::Respond(PermissionResponse::Cancelled);
                    }
                    return deny(Denial::unavailable(
                        "Provider session observation was retired while approval was pending.",
                    ));
                }
                if let Some(permit) = &callback_permit
                    && let Err(error) = permit.validate_scope()
                {
                    return deny(Denial::unavailable(format!(
                        "Task authority changed while permission approval was pending: {error:#}"
                    )));
                }
                if mutating
                    && let Some(permit) = &callback_permit
                    && let Err(error) = permit.admit_mutation()
                {
                    return deny(Denial::policy(error.to_string()));
                }
                RequestDecision::Respond(PermissionResponse::Allow)
            }
            Ok(ApprovalResolution::TimedOut) => deny(Denial::timeout()),
            Ok(ApprovalResolution::DenyPolicy) => deny(Denial::policy(
                "A saved permission rule or Harness access policy rejects this operation.",
            )),
            Ok(ApprovalResolution::DenyMode) => {
                RequestDecision::Respond(Denial::mode().response(current_mode().ok()))
            }
            Ok(ApprovalResolution::DenyOnce) => deny(Denial::user_once()),
            Ok(ApprovalResolution::DenyExact | ApprovalResolution::DenyBroad) => {
                deny(Denial::user_rule())
            }
            Ok(ApprovalResolution::Cancel) => {
                RequestDecision::Respond(PermissionResponse::Cancelled)
            }
            Err(error) => {
                match error.kind() {
                    crate::error::HarnessError::TuiTestDisabledError(disabled) => {
                        refuse(Denial::policy(disabled.to_string()))
                    }
                    // Analysis refused the command before any approval opened, so nothing has recorded
                    // the refusal on the tool row yet.
                    crate::error::HarnessError::CommandAnalysisError(analysis) => {
                        refuse(Denial::command_analysis(analysis))
                    }
                    _ => deny(Denial::unavailable(format!(
                        "Harness permission evaluation failed: {error:#}"
                    ))),
                }
            }
        }
    }
}

/// Distinguish an answer already handled by `Approvals` from a refusal that still needs recording.
enum RequestDecision {
    /// The answer is recorded or has no event stream.
    Respond(PermissionResponse),
    /// Harness refused the request before sending it to `Approvals`.
    Refuse {
        denial: Denial,
        response: PermissionResponse,
        event_sink: Option<HarnessEventSink>,
        approval_source: crate::session::provider::ApprovalSource,
    },
}

/// Name who refused a request, so a model never reads Harness's own decision as the user's.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
enum DenialSource {
    /// Saved rules, access scopes, or another Harness policy refused the request unreviewed.
    HarnessPolicy,
    /// The user rejected the request in the approval popup.
    User,
    /// The approval expired before the user answered.
    ApprovalTimeout,
    /// The Deny approval mode refused a request that needed confirmation.
    ApprovalMode,
    /// Harness could not evaluate the request and refused it rather than guess.
    Unavailable,
}

/// State what the model should do next, which depends on whether a permitted route exists.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
enum DenialNext {
    /// Retrying or rerouting the operation is the risk, so forbid both.
    DoNotRetry,
    /// File edits have a permitted route; direct the model to it instead of forbidding retries.
    UseFileEditingTool,
    /// The user refused this one call, or nobody answered it in time, so it stays refused only
    /// until the user asks for it.
    AwaitUserRequest,
    /// Writes are off for the session; only the user can turn them back on.
    EnableWrites,
    /// Shell analysis could not check the command; commands it can check and file-editing tools
    /// remain permitted routes to the same work.
    UseAnalyzableCommand,
}

/// Explain one refusal to the model: who decided, why, and what to do next.
#[derive(Clone, Debug, Eq, PartialEq)]
struct Denial {
    source: DenialSource,
    reason: Option<String>,
    next: DenialNext,
}

impl Denial {
    fn policy(reason: impl Into<String>) -> Self {
        Self {
            source: DenialSource::HarnessPolicy,
            reason: Some(reason.into()),
            next: DenialNext::DoNotRetry,
        }
    }

    fn unavailable(reason: impl Into<String>) -> Self {
        Self {
            source: DenialSource::Unavailable,
            reason: Some(reason.into()),
            next: DenialNext::DoNotRetry,
        }
    }

    /// The user chose "Deny once": refuse this call without forbidding a later request.
    fn user_once() -> Self {
        Self {
            source: DenialSource::User,
            reason: None,
            next: DenialNext::AwaitUserRequest,
        }
    }

    /// The user saved a deny rule, which keeps refusing every matching request.
    fn user_rule() -> Self {
        Self {
            source: DenialSource::User,
            reason: Some("The user saved a rule that denies this operation.".into()),
            next: DenialNext::DoNotRetry,
        }
    }

    /// Nobody answered in time: refuse this call without forbidding a request the user makes.
    fn timeout() -> Self {
        Self {
            source: DenialSource::ApprovalTimeout,
            reason: None,
            next: DenialNext::AwaitUserRequest,
        }
    }

    fn mode() -> Self {
        Self {
            source: DenialSource::ApprovalMode,
            reason: None,
            next: DenialNext::DoNotRetry,
        }
    }

    /// Refuse a shell command that writes files, because only a file-editing tool reports the
    /// concrete path that write scopes and rules can authorize.
    fn shell_writer(writer: &str) -> Self {
        Self {
            source: DenialSource::HarnessPolicy,
            reason: Some(format!(
                "`{writer}` writes files through the shell, where Harness cannot check the target path."
            )),
            next: DenialNext::UseFileEditingTool,
        }
    }

    /// Refuse a command that shell analysis cannot check, because approving it would authorize
    /// invocations nobody examined; the analysis cause names the construct.
    fn command_analysis(error: &crate::session::approvals::matcher::CommandAnalysisError) -> Self {
        Self {
            source: DenialSource::HarnessPolicy,
            reason: Some(error.to_string()),
            next: DenialNext::UseAnalyzableCommand,
        }
    }

    fn writes_off() -> Self {
        Self {
            source: DenialSource::HarnessPolicy,
            reason: Some(
                "Filesystem writing is off for this session; the user can enable it with /write."
                    .into(),
            ),
            next: DenialNext::EnableWrites,
        }
    }

    /// Summarize the refusal for the tool row: its cause, then what happens next.
    fn row_reason(&self) -> String {
        let reason = self
            .reason
            .as_deref()
            .unwrap_or("Harness policy rejected this tool call.");
        match self.next {
            DenialNext::UseFileEditingTool => {
                format!("{reason} The model was told to make the edit with its file-editing tool.")
            }
            DenialNext::UseAnalyzableCommand => format!(
                "{reason} The model was told to use commands Harness can analyze or its file-editing tool."
            ),
            DenialNext::DoNotRetry | DenialNext::AwaitUserRequest | DenialNext::EnableWrites => {
                reason.to_owned()
            }
        }
    }

    /// Render the model-facing text for the approval mode in force.
    fn message(&self, approval_mode: Option<ApprovalMode>) -> String {
        let actor = match self.source {
            DenialSource::HarnessPolicy => {
                "Harness policy rejected this tool call; the user did not review or reject it. The requested operation did not run."
            }
            DenialSource::User => {
                "The user rejected this tool call. The requested operation did not run."
            }
            DenialSource::ApprovalTimeout => {
                "The approval request expired before the user answered, so Harness rejected it; the user did not reject it. The requested operation did not run and is not approved."
            }
            DenialSource::ApprovalMode => {
                "The current approval mode denies requests that need confirmation; the user did not review this one. The requested operation did not run."
            }
            DenialSource::Unavailable => {
                "Harness could not evaluate this tool call and rejected it. The requested operation did not run."
            }
        };
        let mut parts = vec![actor.to_owned()];
        if let Some(reason) = &self.reason {
            parts.push(format!("Reason: {reason}"));
        }
        match self.next {
            DenialNext::DoNotRetry => {
                parts.push(
                    "Do not retry or bypass the restriction. If it denies a shell command, do not run it indirectly. You may request a native tool for the same task under its own permissions. If the restriction covers the target or action itself, it applies across tools."
                        .into(),
                );
                if approval_mode == Some(ApprovalMode::Deny) {
                    parts.push(forge_provider_api::forge::REJECT_ALL_GUIDANCE.into());
                }
            }
            DenialNext::UseFileEditingTool => parts.push(
                "Do not write files from the shell. Make this edit now with your file-editing tool."
                    .into(),
            ),
            DenialNext::AwaitUserRequest => parts.push(
                "Do not repeat this call in this turn unless the user asks you to; if the user asks, request it again and the user can approve it."
                    .into(),
            ),
            DenialNext::EnableWrites => parts.push(
                "Do not retry it or write through another tool. Tell the user the change needs writes, which they can enable with /write."
                    .into(),
            ),
            DenialNext::UseAnalyzableCommand => parts.push(
                "You may do the same work with commands Harness can analyze, or make file changes with your file-editing tool."
                    .into(),
            ),
        }
        parts.join(" ")
    }

    /// Deny execution with feedback that the provider can return to the model.
    fn response(&self, approval_mode: Option<ApprovalMode>) -> PermissionResponse {
        PermissionResponse::Deny {
            reason: Some(self.message(approval_mode)),
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[tokio::test]
    async fn terminal_seal_blocks_already_allowed_and_pending_native_writes()
    -> crate::error::Result<()> {
        terminal_seal_permission_case(false).await?;
        terminal_seal_permission_case(true).await
    }

    async fn terminal_seal_permission_case(approval_wait: bool) -> crate::error::Result<()> {
        let (root, _store, tasks) = crate::session::tasks::SessionTasks::test_goal();
        let approvals =
            Approvals::load(root.path().join("permissions.toml"), root.path())?;
        {
            let store = approvals.store();
            let mut store = store.write().unwrap();
            let mut document = crate::session::approvals::document::default_permission_document();
            crate::session::approvals::document::set_permission_rule(
                &mut document,
                "edit",
                "*",
                crate::session::approvals::document::PermissionDecision::Ask,
            )?;
            store.save(
                &crate::session::approvals::document::serialize_permission_document(&document)?,
            )?;
        }
        let thread = crate::session::provider::ThreadIdentity::root("session");
        let scope = forge_provider_api::InvocationScope::new(thread.clone(), "terminal-turn");
        let mut tools = crate::session::tools::ControlTurnContext::inactive(
            crate::session::provider::PromptMode::Chat,
        );
        tools.bind_test_tasks(tasks);
        let provider_request = crate::session::provider::ProviderRequest {
            send_tracker: forge_provider_api::submission::SendTracker::default(),
            harness_session_id: "session".into(),
            workspace: root.path().display().to_string(),
            input: crate::session::provider::ProviderInput::from_user_text(
                "Test mutation admission",
            ),
            mode: crate::session::provider::PromptMode::Chat,
            model: "default".into(),
            effort: "default".into(),
            context_window: None,
            service_tier: crate::session::provider::ServiceTier::Standard,
            access: crate::session::AccessPolicy {
                sandbox: false,
                ..Default::default()
            },
            approval_mode: ApprovalMode::Allow,
            provider_session_id: None,
            submission: None,
            pending_inputs: Default::default(),
            pending_message_ids: Vec::new(),
            control_context: None,
        };
        let _directories = approvals.directories(None, &provider_request, &scope)?;
        let context = ProviderPermissionContext::new(approvals.clone());
        let (events, _receiver) = crate::session::provider::events::channel(scope.clone());
        context.configure(
            thread.clone(),
            ApprovalMode::Allow,
            root.path().display().to_string(),
            Some(events.clone()),
        )?;
        context.bind_context(Some(&tools))?;
        let request = |write| PermissionRequest {
            id: "file-request".into(),
            provider: forge_provider_fixtures::catalog()
                .nonselectable_id()
                .unwrap(),
            subject: forge_provider_api::permissions::PermissionSubject::Unattached,
            reason: None,
            target_list: vec![if write {
                crate::session::approvals::matcher::PermissionTarget::Write {
                    path: root.path().join("file.rs").display().to_string(),
                }
            } else {
                crate::session::approvals::matcher::PermissionTarget::Read {
                    path: root.path().join("file.rs").display().to_string(),
                }
            }],
        };
        let before = context.authorize(&scope, request(true)).await;
        assert!(matches!(before, PermissionResponse::Allow), "{before:?}");
        if approval_wait {
            context.configure(
                thread,
                ApprovalMode::Ask,
                root.path().display().to_string(),
                Some(events),
            )?;
            context.bind_context(Some(&tools))?;
            let pending = context.authorize(
                &scope,
                PermissionRequest {
                    target_list: vec![
                        crate::session::approvals::matcher::PermissionTarget::Write {
                            path: root
                                .path()
                                .parent()
                                .unwrap()
                                .join("approval-only.rs")
                                .display()
                                .to_string(),
                        },
                    ],
                    ..request(true)
                },
            );
            tokio::pin!(pending);
            let approval = tokio::select! {
                response = &mut pending => panic!("permission resolved before approval: {response:?}"),
                approval = tokio::time::timeout(std::time::Duration::from_secs(5), async {
                    loop {
                        if let Some(approval) = approvals.pending_list()?.into_iter().next() {
                            break Ok::<_, crate::HarnessError>(approval);
                        }
                        tokio::task::yield_now().await;
                    }
                }) => approval??,
            };
            tools.callback_permit().unwrap().seal_mutations(|| Ok(()))?;
            let answers = approval
                .item_list
                .iter()
                .map(|item| crate::session::provider::approval::ApprovalAnswer {
                    item_id: item.id.clone(),
                    choice_id: item
                        .choice_list
                        .iter()
                        .find(|choice| choice.id == "allow_once")
                        .expect("one-time approval available")
                        .id
                        .clone(),
                })
                .collect::<Vec<_>>();
            approvals.resolve(&approval.id, &answers, None)?;
            assert!(matches!(pending.await, PermissionResponse::Deny { .. }));
        } else {
            tools.callback_permit().unwrap().seal_mutations(|| Ok(()))?;
        }
        assert!(matches!(
            context.authorize(&scope, request(true)).await,
            PermissionResponse::Deny { .. }
        ));
        assert!(matches!(
            context.authorize(&scope, request(false)).await,
            PermissionResponse::Allow
        ));
        Ok(())
    }
}
