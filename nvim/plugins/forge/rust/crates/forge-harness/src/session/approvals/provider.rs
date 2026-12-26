use super::directory::{DirectoryOperation, DirectoryPolicy};
use super::document::PermissionDecision;
use super::matcher::{PermissionEvaluation, PermissionRequest};
use crate::error::{HarnessError, Result};
use crate::session::checkpoints::ToolGate;
use crate::session::provider::approval::{
    ApprovalCancellation, ApprovalRequester, ApprovalResolution, Approvals, POLICY_DENIAL,
    protected_target,
};
use crate::session::provider::tool_admission::ToolAdmission;
use crate::session::provider::{
    ApprovalSource, HarnessEventSink, ProviderError, ThreadIdentity, ThreadScope,
};
use crate::session::tasks::TaskCallbackPermit;
use crate::session::tools::ToolContext;
use crate::session::{ApprovalMode, WriteScope};
use async_trait::async_trait;
use forge_exchange::approval::{ApprovalDecisionSource, PermissionRuleScope};
use forge_provider_api::permissions::{PermissionResponse, PermissionTarget, ProviderPermissions};
use forge_provider_bindings::ownership::OwnershipRegistry;
use std::sync::atomic::{AtomicBool, Ordering};
use std::sync::{Arc, Mutex};

#[derive(Clone, Copy, Eq, PartialEq)]
enum PermissionOrigin {
    Ordinary,
    SessionStorage,
}

/// The provider process whose loss retires every callback of its invocations.
pub(crate) struct ProviderOwner {
    pub(crate) closed: Arc<AtomicBool>,
    pub(crate) registry: Arc<Mutex<OwnershipRegistry>>,
}

/// Authorize the native callbacks of one invocation.
pub(crate) struct ProviderPermissionContext {
    approvals: Arc<Approvals>,
    directory_policy: Arc<DirectoryPolicy>,
    /// Mode used until a change is recorded for the thread.
    approval_mode: ApprovalMode,
    event_sink: HarnessEventSink,
    owner: ProviderOwner,
    host_tools: Box<[&'static str]>,
    tool_admission: Option<Arc<ToolAdmission>>,
    callback_permit: Option<TaskCallbackPermit>,
    checkpoint: Option<ToolGate>,
    cancellation: Arc<ApprovalCancellation>,
}

impl ProviderPermissionContext {
    /// Capture the authority of one invocation before its provider can call back.
    pub(crate) fn new(
        approvals: Arc<Approvals>,
        directory_policy: Arc<DirectoryPolicy>,
        approval_mode: ApprovalMode,
        event_sink: HarnessEventSink,
        owner: ProviderOwner,
        context: &ToolContext,
        host_tools: &[forge_provider_api::host_tools::ToolDefinition],
    ) -> Result<Self> {
        approvals.record_approval_mode(&event_sink.scope().thread(), approval_mode)?;
        Ok(Self {
            approvals,
            directory_policy,
            approval_mode,
            event_sink,
            owner,
            host_tools: host_tools
                .iter()
                .map(|definition| definition.name)
                .collect(),
            tool_admission: context.tool_admission.clone(),
            callback_permit: context.callback_permit(),
            checkpoint: context.checkpoint.clone(),
            cancellation: Arc::new(ApprovalCancellation::default()),
        })
    }

    /// Cancel callbacks before disconnecting the provider.
    pub(crate) fn retire(&self) -> Result<()> {
        self.cancellation.cancel()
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
            .owner
            .registry
            .lock()
            .ok()?
            .live_child(parent, child)
            .ok()?;
        self.event_sink.child_event_sink(&proof).ok()
    }

    pub(crate) fn live_child(
        &self,
        parent: &forge_provider_api::InvocationScope,
        child: &forge_provider_api::TurnAddress,
    ) -> bool {
        self.matches_scope(parent)
            && self
                .owner
                .registry
                .lock()
                .is_ok_and(|registry| registry.live_child(parent, child).is_ok())
    }

    /// Check invocation routing before or after an asynchronous permission decision.
    fn matches_scope(&self, scope: &forge_provider_api::InvocationScope) -> bool {
        !self.cancellation.is_cancelled()
            && !self.owner.closed.load(Ordering::Acquire)
            && self.event_sink.scope().invocation() == Some(scope)
    }

    fn thread(&self) -> ThreadIdentity {
        self.event_sink.scope().thread()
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
        if let Some(gate) = &self.checkpoint {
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
    /// Trace the permission decision without retaining the command or file targets.
    #[tracing::instrument(level = "trace", skip_all, fields(
        session_id = %self.thread().session_id(),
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
        // A stopped turn did not refuse the tool, so answer before any check that could deny it.
        if !self.matches_scope(scope) {
            return PermissionResponse::Cancelled;
        }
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
                let _ = record_refusal(&recorded, &denial, &event_sink, approval_source);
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
        for target in &mut request.target_list {
            if let PermissionTarget::HostTool { name } = target
                && !self.host_tools.contains(&name.as_str())
            {
                *target = PermissionTarget::Tool {
                    target: std::mem::take(name),
                };
            }
        }
        let (event_sink, approval_source) = match child {
            Some(child) => match self.child_sink(scope, child) {
                Some(sink) => (sink, ApprovalSource::Provider),
                None => return RequestDecision::Respond(PermissionResponse::Cancelled),
            },
            None => (self.event_sink.clone(), ApprovalSource::Managed),
        };
        let approval_mode = match self.current_mode() {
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
                        *operation != DirectoryOperation::Read
                    }
                    PermissionTarget::HostTool { name } => !forge_tools::is_read_only(name),
                    PermissionTarget::Unknown
                    | PermissionTarget::Command { .. }
                    | PermissionTarget::Write { .. }
                    | PermissionTarget::Network { .. }
                    | PermissionTarget::Mcp { .. }
                    | PermissionTarget::Tool { .. } => true,
                }));
        if mutating
            && let Some(permit) = &self.callback_permit
            && let Err(error) = permit.admit_mutation()
        {
            return refuse(Denial::policy(error.to_string()));
        }
        if let Some(permit) = &self.callback_permit
            && let Err(error) = permit.validate_scope()
        {
            return refuse(Denial::unavailable(format!(
                "Task authority changed before permission approval: {error:#}"
            )));
        }
        let shell_writer = request.target_list.iter().find_map(|target| match target {
            PermissionTarget::Command { command, shell } => {
                crate::session::approvals::command::shell_file_writer(
                    command,
                    shell.unwrap_or_default(),
                )
            }
            _ => None,
        });
        // Writes-off decides first: a shell writer is still a write, and sending the model to a
        // file-editing tool that writes-off would refuse next only delays the real answer.
        let writes = shell_writer.is_some()
            || request.target_list.iter().any(|target| {
                matches!(
                    target,
                    PermissionTarget::Write { .. }
                        | PermissionTarget::UnknownFile {
                            operation: DirectoryOperation::Write
                        }
                )
            });
        if writes && self.directory_policy.write_access() == WriteScope::Off {
            return refuse(Denial::writes_off());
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
        if origin == PermissionOrigin::SessionStorage {
            if request.target_list.is_empty()
                || request.target_list.iter().any(|target| {
                    !matches!(
                        target,
                        PermissionTarget::Read { .. } | PermissionTarget::Write { .. }
                    )
                })
            {
                return refuse(Denial::policy(
                    "Invalid session storage permission request.",
                ));
            }
            return match self.saved_rules(&request) {
                Ok(evaluation) if evaluation.decision == PermissionDecision::Deny => refuse(
                    Denial::policy("Harness permission policy rejects this session file."),
                ),
                Ok(_) if !self.matches_scope(scope) => {
                    RequestDecision::Respond(PermissionResponse::Cancelled)
                }
                Ok(_) => RequestDecision::Respond(PermissionResponse::Allow),
                Err(error) => refuse(Denial::unavailable(format!(
                    "Harness permission evaluation failed: {error:#}"
                ))),
            };
        }
        let approval = self.approvals.authorize(
            approval_mode,
            request,
            Arc::clone(&self.directory_policy),
            ApprovalRequester {
                address: child.cloned(),
                event_sink: Some(&event_sink),
                cancellation: Some(self.cancellation.clone()),
                source: approval_source,
            },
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
            Ok(ApprovalResolution::AllowOnce) => {
                if !self.matches_scope(scope) {
                    return RequestDecision::Respond(PermissionResponse::Cancelled);
                }
                if let Some(permit) = &self.callback_permit
                    && let Err(error) = permit.validate_scope()
                {
                    return deny(Denial::unavailable(format!(
                        "Task authority changed while permission approval was pending: {error:#}"
                    )));
                }
                if mutating
                    && let Some(permit) = &self.callback_permit
                    && let Err(error) = permit.admit_mutation()
                {
                    return deny(Denial::policy(error.to_string()));
                }
                RequestDecision::Respond(PermissionResponse::Allow)
            }
            Ok(ApprovalResolution::TimedOut) => deny(Denial::timeout()),
            Ok(ApprovalResolution::DenyPolicy) => deny(Denial::policy(POLICY_DENIAL)),
            Ok(ApprovalResolution::DenyMode) => {
                RequestDecision::Respond(Denial::mode().response(self.current_mode().ok()))
            }
            Ok(ApprovalResolution::DenyOnce) => deny(Denial::user_once()),
            Ok(ApprovalResolution::DenyRule) => deny(Denial::user_rule()),
            Ok(ApprovalResolution::Cancel) => {
                RequestDecision::Respond(PermissionResponse::Cancelled)
            }
            Err(error) => {
                match error.kind() {
                    HarnessError::TuiTestDisabledError(disabled) => {
                        refuse(Denial::policy(disabled.to_string()))
                    }
                    // Analysis refused the command before any approval opened, so nothing has recorded
                    // the refusal on the tool row yet.
                    HarnessError::CommandAnalysisError(analysis) => {
                        refuse(Denial::command_analysis(analysis))
                    }
                    _ => deny(Denial::unavailable(format!(
                        "Harness permission evaluation failed: {error:#}"
                    ))),
                }
            }
        }
    }

    /// Get the mode now in force, which a change during this turn may have replaced.
    fn current_mode(&self) -> Result<ApprovalMode> {
        let recorded = self.approvals.approval_mode(&self.thread())?;
        Ok(recorded.unwrap_or(self.approval_mode))
    }

    /// Evaluate a request against the rules on disk, including those another host just saved.
    fn saved_rules(&self, request: &PermissionRequest) -> Result<PermissionEvaluation> {
        let store = self.approvals.store();
        let compiled = store
            .write()
            .map_err(|_| HarnessError::Poisoned("permission store lock poisoned"))?
            .refreshed()?;
        Ok(compiled.evaluate(request)?)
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
        event_sink: HarnessEventSink,
        approval_source: ApprovalSource,
    },
}

/// Record a request that Harness refused before checking permissions.
///
/// Checks such as the shell-writer rule, write-off, and protected targets answer the provider
/// directly. Publishing the decision on the request's own stream lets the tool row show the
/// host's reason instead of whatever generic denial the provider reports.
fn record_refusal(
    request: &PermissionRequest,
    denial: &Denial,
    event_sink: &HarnessEventSink,
    approval_source: ApprovalSource,
) -> Result<()> {
    let requester = ApprovalRequester {
        source: approval_source,
        ..ApprovalRequester::managed(Some(event_sink))
    };
    let decision = forge_exchange::approval::PermissionDecision::Deny {
        scope: PermissionRuleScope::Once,
        reason: forge_provider_api::SanitizedMessage::new(denial.row_reason())?,
    };
    requester.record(request, decision, ApprovalDecisionSource::SavedPolicy)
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
        let approvals = crate::session::provider::test_support::load_approvals(
            root.path().join("permissions.toml"),
            root.path(),
        )?;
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
        let scope = forge_provider_api::InvocationScope::new(thread, "terminal-turn");
        let mut tools = crate::session::tools::ToolContext::inactive(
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
            pending_message_ids: Default::default(),
            check_shell: Default::default(),
        };
        let policy = approvals.directory_policy(None, &provider_request, None);
        let (events, _receiver) = crate::session::provider::events::channel(scope.clone());
        let bind = |mode| {
            ProviderPermissionContext::new(
                approvals.clone(),
                policy.clone(),
                mode,
                events.clone(),
                test_owner(&scope),
                &tools,
                &[],
            )
        };
        let mut context = bind(ApprovalMode::Allow)?;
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
            context = bind(ApprovalMode::Ask)?;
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
                        if let Some(approval) = approvals.pending_presentations()?.into_iter().next() {
                            break Ok::<_, crate::HarnessError>(approval);
                        }
                        tokio::task::yield_now().await;
                    }
                }) => approval??,
            };
            tools.callback_permit().unwrap().seal_mutations(|| Ok(()))?;
            let answers = approval
                .request
                .targets
                .iter()
                .map(|target| crate::protocol::approval::ApprovalAnswer {
                    item_id: target.target_id.as_str().to_owned(),
                    choice_id: "allow_once".into(),
                })
                .collect::<Vec<_>>();
            approvals.resolve_for_session(
                "session",
                approval.request.request_id.as_str(),
                &answers,
            )?;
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

    /// Refresh the rules on disk before the requests that never open an approval.
    #[tokio::test]
    async fn another_hosts_denial_applies_to_renames_and_session_files() -> Result<()> {
        use crate::session::approvals::document::{CATEGORY_READ, CATEGORY_TOOL};
        use crate::session::provider::test_support::{load_approvals, save_rules};

        let directory = tempfile::tempdir()?;
        let root = dunce::canonicalize(directory.path())?;
        let path = root.join("permissions.toml");
        let approvals = load_approvals(&path, &root)?;
        let mut other = crate::session::approvals::store::PermissionStore::load(&path, &root)?;
        let (scope, mut context, _stream) = orchard_permissions(approvals, &root)?;
        let rename = forge_tools::lsp::SYMBOL;
        context.host_tools = Box::new([rename]);
        let file = root.join("session-notes.md").display().to_string();
        let request = |target| PermissionRequest {
            id: "orchard".into(),
            provider: forge_provider_api::ProviderId::new("mock").unwrap(),
            subject: forge_provider_api::permissions::PermissionSubject::Unattached,
            reason: None,
            target_list: vec![target],
        };
        let rename_request = || {
            request(PermissionTarget::HostTool {
                name: rename.into(),
            })
        };
        let storage_request = || request(PermissionTarget::Read { path: file.clone() });
        assert!(matches!(
            context.authorize(&scope, rename_request()).await,
            PermissionResponse::Allow
        ));
        assert!(matches!(
            context
                .authorize_session_storage(&scope, storage_request())
                .await,
            PermissionResponse::Allow
        ));

        save_rules(
            &mut other,
            &[
                (
                    CATEGORY_TOOL.into(),
                    rename.into(),
                    PermissionDecision::Deny,
                ),
                (CATEGORY_READ.into(), file.clone(), PermissionDecision::Deny),
            ],
        )?;

        assert!(matches!(
            context.authorize(&scope, rename_request()).await,
            PermissionResponse::Deny { .. }
        ));
        assert!(matches!(
            context
                .authorize_session_storage(&scope, storage_request())
                .await,
            PermissionResponse::Deny { .. }
        ));
        Ok(())
    }

    /// A saved denial tells the model that repeating the request cannot succeed.
    #[tokio::test]
    async fn saved_denials_forbid_retries_while_single_rejections_invite_them() -> Result<()> {
        for (choice, denial) in [
            ("deny_once", Denial::user_once()),
            ("deny_exact", Denial::user_rule()),
            ("deny_broad", Denial::user_rule()),
        ] {
            let root = tempfile::tempdir()?;
            let approvals = crate::session::provider::test_support::load_approvals(
                root.path().join("permissions.toml"),
                root.path(),
            )?;
            let (scope, context, _stream) = orchard_permissions(approvals.clone(), root.path())?;
            let pending = context.authorize(
                &scope,
                PermissionRequest {
                    id: "forecast".into(),
                    provider: forge_provider_api::ProviderId::new("mock").unwrap(),
                    subject: forge_provider_api::permissions::PermissionSubject::Unattached,
                    reason: None,
                    target_list: vec![PermissionTarget::Mcp {
                        target: "weather/forecast".into(),
                    }],
                },
            );
            tokio::pin!(pending);
            assert!(futures_util::poll!(&mut pending).is_pending());
            let request = approvals.pending_presentations()?.remove(0).request;
            approvals.resolve_for_session(
                "orchard",
                request.request_id.as_str(),
                &[crate::protocol::approval::ApprovalAnswer {
                    item_id: request.targets[0].target_id.as_str().to_owned(),
                    choice_id: choice.into(),
                }],
            )?;
            let PermissionResponse::Deny { reason } = pending.await else {
                panic!("{choice} did not deny the request");
            };
            assert_eq!(reason, Some(denial.message(Some(ApprovalMode::Ask))));
        }
        Ok(())
    }

    /// A stopped turn did not refuse the tool, so the model must not read a denial.
    #[tokio::test]
    async fn a_stopped_turn_cancels_requests_that_policy_would_deny() -> Result<()> {
        let root = tempfile::tempdir()?;
        let approvals = crate::session::provider::test_support::load_approvals(
            root.path().join("permissions.toml"),
            root.path(),
        )?;
        let (scope, context, _stream) = orchard_permissions(approvals, root.path())?;
        let request = |target| PermissionRequest {
            id: "orchard".into(),
            provider: forge_provider_api::ProviderId::new("mock").unwrap(),
            subject: forge_provider_api::permissions::PermissionSubject::Unattached,
            reason: None,
            target_list: vec![target],
        };
        assert!(matches!(
            context
                .authorize(&scope, request(PermissionTarget::Unknown))
                .await,
            PermissionResponse::Deny { .. }
        ));
        let pending = context.authorize(
            &scope,
            request(PermissionTarget::Mcp {
                target: "weather/forecast".into(),
            }),
        );
        tokio::pin!(pending);
        assert!(futures_util::poll!(&mut pending).is_pending());

        context.retire()?;
        assert!(matches!(pending.await, PermissionResponse::Cancelled));
        assert!(matches!(
            context
                .authorize(&scope, request(PermissionTarget::Unknown))
                .await,
            PermissionResponse::Cancelled
        ));
        Ok(())
    }

    /// Create the permission context of an ordinary turn in the `orchard` session.
    fn orchard_permissions(
        approvals: Arc<Approvals>,
        workspace: &std::path::Path,
    ) -> Result<(
        forge_provider_api::InvocationScope,
        ProviderPermissionContext,
        crate::session::provider::events::HarnessEventStream,
    )> {
        let scope = forge_provider_api::InvocationScope::new(
            ThreadIdentity::root("orchard"),
            "orchard-turn",
        );
        let (events, stream) = crate::session::provider::events::channel(scope.clone());
        let policy = DirectoryPolicy {
            access: Default::default(),
            amendment: None,
            root_write_scope: None,
            workspace: workspace.into(),
            session_id: "orchard".into(),
            settings_root: None,
        };
        let context = ProviderPermissionContext::new(
            approvals,
            Arc::new(policy),
            ApprovalMode::Ask,
            events,
            test_owner(&scope),
            &ToolContext::inactive(crate::session::provider::PromptMode::Chat),
            &[],
        )?;
        Ok((scope, context, stream))
    }

    fn test_owner(scope: &forge_provider_api::InvocationScope) -> ProviderOwner {
        let binding = forge_provider_api::BindingId::new("orchard-binding").unwrap();
        ProviderOwner {
            closed: Default::default(),
            registry: Arc::new(Mutex::new(OwnershipRegistry::new(binding, scope.thread()))),
        }
    }
}
