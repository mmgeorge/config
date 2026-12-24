use super::approval_timeout::ApprovalTimeoutFeedback;
use crate::error::{Context, Result};
use crate::session::approvals::command::{
    invokes_tui_test, normalize_command_in,
};
use crate::session::approvals::directory::DirectoryPolicy;
use crate::session::approvals::document::PermissionDecision;
use crate::session::approvals::matcher::{
    PermissionRequest, PermissionTarget,
};
use crate::session::approvals::store::PermissionStore;
use crate::session::provider::ThreadScope;
use crate::session::provider::events::{HarnessEventSink, HostEvent};
use crate::session::provider::host_event::*;
use crate::session::{ApprovalMode, Exchange, InputTimeout, ResolutionSource};
use forge_provider_api::SanitizedMessage;
use forge_provider_api::permissions::PermissionSubject;
use std::collections::{BTreeMap, HashMap};
use std::path::{Path, PathBuf};
use std::sync::{Arc, Mutex, MutexGuard, RwLock};
use tokio::sync::{oneshot, watch};
use uuid::Uuid;

mod skill_permissions;
pub(super) use skill_permissions::SkillPermissions;

/// Keep the request scope, policy and cancellation while approval waits.
struct ApprovalContext<'scope> {
    /// Tool item the approval gates, which narrows its published scope to that item.
    subject: PermissionSubject,
    address: Option<crate::session::provider::TurnAddress>,
    event_sink: Option<&'scope HarnessEventSink>,
    cancellation: Option<Arc<ApprovalCancellation>>,
    kind: ApprovalSource,
    /// The tool request to check against current rules before allowing it or saving rules.
    /// Proposal reviews have no tool request.
    policy_recheck: Option<PolicyRecheck>,
}

/// The request an approval answers, kept so its decision can be re-evaluated against the rules
/// current when the answer commits.
///
/// Only a rule that now denies this request revokes the approval. A change to any other rule,
/// made by this session or another writer of the shared document, leaves it valid.
#[derive(Clone)]
struct PolicyRecheck {
    /// The request as it was evaluated, with canonical file targets.
    request: PermissionRequest,
    /// Directory scope the request was evaluated under, when it had one.
    directory_policy: Option<Arc<DirectoryPolicy>>,
    /// Whether the request runs `tui-test`.
    requires_tui_test: bool,
}

impl PolicyRecheck {
    fn require_tui_test(&self) -> Result<()> {
        require_tui_test(self.requires_tui_test, self.directory_policy.as_deref())
    }

    /// Fail when the store's current rules deny the request or protect one of its targets.
    fn admits(&self, store: &PermissionStore) -> Result<()> {
        let mut request = self.request.clone();
        let compiled = store.compiled();
        let evaluation = match &self.directory_policy {
            Some(policy) => {
                policy.evaluate_with_tui_test(&compiled, &mut request, self.requires_tui_test)?
            }
            None => compiled.evaluate(&request)?,
        };
        if evaluation.decision == PermissionDecision::Deny || protected_target(&request, store) {
            return Err(PolicyDeniedError.into());
        }
        Ok(())
    }
}

/// Explain that a saved rule now denies a request the user was asked about.
#[derive(Debug, thiserror::Error)]
#[error("the saved permission policy now denies this request")]
struct PolicyDeniedError;

impl From<PolicyDeniedError> for crate::error::HarnessError {
    fn from(error: PolicyDeniedError) -> Self {
        Self::External(Box::new(error))
    }
}

struct PendingApproval {
    token: Uuid,
    view: ApprovalRequestView,
    /// The tool request to check before allowing it or saving rules.
    policy_recheck: Option<PolicyRecheck>,
    presentation: PermissionApprovalRequest,
    approval_source: ApprovalSource,
    response: oneshot::Sender<ApprovalResolution>,
    resolution_sink: Option<HarnessEventSink>,
    callback_cancellation: Option<Arc<ApprovalCancellation>>,
    /// Takes the same expiry branch as the deadline timer; see `expire_pending_for_thread`.
    expiry_trigger: Arc<tokio::sync::Notify>,
}

impl PendingApproval {
    fn cancellation(&self, reason: ApprovalCancellationReason) -> Result<PermissionApprovalEvent> {
        Ok(PermissionApprovalEvent::Cancelled(
            PermissionApprovalCancellation {
                request_id: self.presentation.request_id.clone(),
                scope: self.presentation.scope.clone(),
                reason,
                cancelled_at_ms: now_ms()?,
            },
        ))
    }
}

/// Explain a denial inherited from the user's local tui-test toggle.
#[derive(Debug, thiserror::Error)]
#[error(
    "tui-test is off for this Harness session. The user can enable it with /tui or under Permissions in /config."
)]
pub struct TuiTestDisabledError;

/// Enforce the session capability independently of saved command rules and approval mode.
fn require_tui_test(required: bool, policy: Option<&DirectoryPolicy>) -> Result<()> {
    if required
        && !policy
            .map(DirectoryPolicy::tui_test_enabled)
            .transpose()?
            .unwrap_or(false)
    {
        return Err(TuiTestDisabledError.into());
    }
    Ok(())
}

/// Serialize callback cancellation with approval registration and saving decisions.
pub(crate) struct ApprovalCancellation {
    decision: Mutex<()>,
    cancelled: watch::Sender<bool>,
}

impl Default for ApprovalCancellation {
    fn default() -> Self {
        Self {
            decision: Mutex::new(()),
            cancelled: watch::channel(false).0,
        }
    }
}

impl ApprovalCancellation {
    pub(crate) fn is_cancelled(&self) -> bool {
        *self.cancelled.borrow()
    }

    pub(crate) fn subscribe(&self) -> watch::Receiver<bool> {
        self.cancelled.subscribe()
    }

    /// Wake waiting callbacks after any in-progress decision leaves the lock.
    pub(crate) fn cancel(&self) -> Result<()> {
        let decision = Self::lock(Some(self));
        self.cancelled.send_replace(true);
        decision.map(drop)
    }

    fn lock(cancellation: Option<&Self>) -> Result<Option<MutexGuard<'_, ()>>> {
        cancellation
            .map(|cancellation| {
                cancellation.decision.lock().map_err(|_| {
                    crate::error::HarnessError::Poisoned("approval cancellation lock poisoned")
                })
            })
            .transpose()
    }
}

struct PendingApprovalGuard<'registry> {
    registry: &'registry Mutex<BTreeMap<String, PendingApproval>>,
    id: String,
    token: Uuid,
}

impl Drop for PendingApprovalGuard<'_> {
    /// Remove the request with this token and announce a disconnected requester.
    fn drop(&mut self) {
        let pending = self.registry.lock().ok().and_then(|mut pending| {
            if pending
                .get(&self.id)
                .is_some_and(|entry| entry.token == self.token)
            {
                pending.remove(&self.id)
            } else {
                None
            }
        });
        if let Some(pending) = pending
            && let Some(sink) = &pending.resolution_sink
            && let Ok(cancelled_at_ms) = now_ms()
        {
            let _ = sink.send_host(HostEvent::PermissionApproval {
                approval_source: pending.approval_source,
                event: PermissionApprovalEvent::Cancelled(PermissionApprovalCancellation {
                    request_id: pending.presentation.request_id,
                    scope: pending.presentation.scope,
                    reason: ApprovalCancellationReason::RequesterGone,
                    cancelled_at_ms,
                }),
            });
        }
    }
}

pub struct Approvals {
    pending_map: Mutex<BTreeMap<String, PendingApproval>>,
    store: Arc<RwLock<PermissionStore>>,
    timeout_by_session: Mutex<BTreeMap<String, InputTimeout>>,
    feedback_by_thread:
        Mutex<HashMap<crate::session::provider::ThreadIdentity, ApprovalTimeoutFeedback>>,
    feedback_watch:
        Mutex<HashMap<crate::session::provider::ThreadIdentity, tokio::sync::watch::Sender<bool>>>,
    skill_access_by_thread:
        Mutex<HashMap<crate::session::provider::ThreadIdentity, Arc<crate::skill::SkillAccess>>>,
    directory_by_scope:
        Mutex<HashMap<crate::session::provider::InvocationScope, Arc<DirectoryPolicy>>>,
    root_write_scope: Mutex<HashMap<String, Arc<RwLock<crate::session::WriteScope>>>>,
    /// The approval mode each execution thread's callbacks currently apply.
    ///
    /// A turn records its thread's mode when its callbacks bind, and a mode change replaces it, so
    /// requests later in the same turn follow the new mode without restarting the provider.
    approval_mode_by_thread: Mutex<HashMap<crate::session::provider::ThreadIdentity, ApprovalMode>>,
}

impl Approvals {
    /// Report the captured write-off boundary for an active execution thread.
    pub(crate) fn writes_disabled(
        &self,
        scope: Option<&crate::session::provider::InvocationScope>,
    ) -> Result<bool> {
        let policy = self.directory_by_scope.lock().map_err(|_| {
            crate::error::HarnessError::Rejected("directory permission lock poisoned".to_owned())
        })?;
        Ok(scope
            .and_then(|scope| policy.get(scope))
            .is_some_and(|policy| policy.write_access() == crate::session::WriteScope::Off))
    }
    pub fn new(store: Arc<RwLock<PermissionStore>>) -> Self {
        Self {
            pending_map: Mutex::new(BTreeMap::new()),
            store,
            timeout_by_session: Mutex::new(BTreeMap::new()),
            feedback_by_thread: Mutex::new(HashMap::new()),
            feedback_watch: Mutex::new(HashMap::new()),
            skill_access_by_thread: Mutex::new(HashMap::new()),
            directory_by_scope: Mutex::new(HashMap::new()),
            root_write_scope: Mutex::new(HashMap::new()),
            approval_mode_by_thread: Mutex::new(HashMap::new()),
        }
    }

    fn root_write_scope(&self, session: &str) -> Arc<RwLock<crate::session::WriteScope>> {
        self.root_write_scope
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .entry(session.to_owned())
            .or_insert_with(|| Arc::new(RwLock::new(crate::session::WriteScope::Full)))
            .clone()
    }

    /// Limit subsequent requests from the root's retained invocations.
    ///
    /// A child's policy is keyed by its own session, so a root's scope never reaches it.
    pub(crate) fn apply_write_scope(&self, session: &str, scope: crate::session::WriteScope) {
        *self
            .root_write_scope(session)
            .write()
            .unwrap_or_else(std::sync::PoisonError::into_inner) = scope;
    }

    /// Record the approval mode an thread's newly bound callbacks apply.
    pub(crate) fn record_approval_mode(
        &self,
        thread: &crate::session::provider::ThreadIdentity,
        mode: ApprovalMode,
    ) -> Result<()> {
        self.approval_mode_by_thread
            .lock()
            .map_err(|_| {
                crate::error::HarnessError::Rejected("approval mode lock poisoned".to_owned())
            })?
            .insert(thread.clone(), mode);
        Ok(())
    }

    /// Get the approval mode in use by callbacks for this thread.
    pub(crate) fn approval_mode(
        &self,
        thread: &crate::session::provider::ThreadIdentity,
    ) -> Result<Option<ApprovalMode>> {
        Ok(self
            .approval_mode_by_thread
            .lock()
            .map_err(|_| {
                crate::error::HarnessError::Rejected("approval mode lock poisoned".to_owned())
            })?
            .get(thread)
            .copied())
    }

    /// Apply a new approval mode to an thread's running callbacks and its pending requests.
    ///
    /// Allow settles pending tool requests whose saved policy still admits the decision. Deny
    /// rejects them, and Ask leaves them waiting for the user. Proposal reviews keep waiting.
    pub(crate) fn apply_approval_mode(
        &self,
        thread: &crate::session::provider::ThreadIdentity,
        mode: ApprovalMode,
    ) -> Result<()> {
        self.record_approval_mode(thread, mode)?;
        let resolution = match mode {
            ApprovalMode::Allow => ApprovalResolution::AllowOnce,
            ApprovalMode::Deny => ApprovalResolution::DenyMode,
            ApprovalMode::Ask => return Ok(()),
        };
        // Registration, expiry, and manual decisions take the cancellation lock before
        // the pending registry. Take the locks in the same order after listing requests.
        let candidates = {
            let pending_map = self.pending_map.lock().map_err(|_| {
                crate::error::HarnessError::Rejected("approval registry lock poisoned".to_owned())
            })?;
            pending_map
                .iter()
                .filter(|(_, pending)| {
                    pending.policy_recheck.is_some()
                        && pending.view.thread.as_ref() == Some(thread)
                })
                .map(|(id, pending)| {
                    (id.clone(), pending.token, pending.callback_cancellation.clone())
                })
                .collect::<Vec<_>>()
        };
        let mut decided = Vec::new();
        let mut lock_error = None;
        for (id, token, cancellation) in candidates {
            let _decision = match ApprovalCancellation::lock(cancellation.as_deref()) {
                Ok(guard) => guard,
                Err(error) => {
                    lock_error = Some(error);
                    continue;
                }
            };
            if cancellation
                .as_deref()
                .is_some_and(ApprovalCancellation::is_cancelled)
            {
                continue;
            }
            let mode_by_thread = self.approval_mode_by_thread.lock().map_err(|_| {
                crate::error::HarnessError::Rejected("approval mode lock poisoned".to_owned())
            })?;
            if mode_by_thread.get(thread) != Some(&mode) {
                break;
            }
            let mut pending_map = self.pending_map.lock().map_err(|_| {
                crate::error::HarnessError::Rejected("approval registry lock poisoned".to_owned())
            })?;
            if let std::collections::btree_map::Entry::Occupied(entry) = pending_map.entry(id)
                && entry.get().token == token
                && !entry
                    .get()
                    .view
                    .deadline
                    .as_ref()
                    .is_some_and(|deadline| deadline.expired(0))
            {
                decided.push(entry.remove());
            }
        }
        if decided.is_empty() {
            return lock_error.map_or(Ok(()), Err);
        }
        let store = self.store.clone();
        tokio::spawn(async move {
            for pending in decided {
                let resolution = if resolution == ApprovalResolution::AllowOnce
                    && let Some(recheck) = &pending.policy_recheck
                    && store.write().map_or(true, |mut store| {
                        store
                            .validate_and_save_approval(
                                |store| recheck.admits(store),
                                &[],
                                || recheck.require_tui_test(),
                            )
                            .is_err()
                    }) {
                    ApprovalResolution::DenyPolicy
                } else {
                    resolution
                };
                // The waiter answers the provider; the resolution event only records why.
                let _ = Self::emit_automatic_resolution(
                    &pending,
                    resolution,
                    pending.resolution_sink.as_ref(),
                );
                let _ = pending.response.send(resolution);
            }
        });
        lock_error.map_or(Ok(()), Err)
    }

    /// Publish an automatic approval-mode or saved-policy decision for a pending request.
    fn emit_automatic_resolution(
        pending: &PendingApproval,
        resolution: ApprovalResolution,
        sink: Option<&HarnessEventSink>,
    ) -> Result<()> {
        let Some(sink) = sink else {
            return Ok(());
        };
        let decision = permission_decision(resolution, None)?;
        let source = if resolution == ApprovalResolution::DenyPolicy {
            ApprovalDecisionSource::SavedPolicy
        } else {
            ApprovalDecisionSource::ApprovalMode
        };
        let targets = pending
            .presentation
            .targets
            .iter()
            .map(|target| ResolvedPermissionTarget {
                target_id: target.target_id.clone(),
                decision: decision.clone(),
                source,
                rules: Vec::new(),
                directory_grants: Vec::new(),
            })
            .collect();
        sink.send_host(HostEvent::PermissionApproval {
            approval_source: pending.approval_source,
            event: PermissionApprovalEvent::Resolved(PermissionApprovalResolution {
                request_id: pending.presentation.request_id.clone(),
                scope: pending.presentation.scope.clone(),
                targets,
                resolved_at_ms: now_ms()?,
            }),
        })?;
        Ok(())
    }

    pub(crate) fn directories(
        self: &Arc<Self>,
        root: Option<&Path>,
        request: &crate::session::provider::ProviderRequest,
        scope: &crate::session::provider::InvocationScope,
    ) -> Result<DirectoryPolicyGuard> {
        crate::error::ensure!(
            request.thread()? == scope.thread(),
            "directory policy belongs to a different invocation thread"
        );
        let policy = Arc::new(DirectoryPolicy {
            amendment: request.amendment().cloned(),
            access: request.access.clone(),
            root_write_scope: Some(self.root_write_scope(&request.harness_session_id)),
            workspace: request.workspace.clone().into(),
            session_id: request.harness_session_id.clone(),
            settings_root: root.map(Path::to_owned),
        });
        let mut directory = self.directory_by_scope.lock().map_err(|_| {
            crate::error::HarnessError::Rejected("directory permission lock poisoned".to_owned())
        })?;
        crate::error::ensure!(
            !directory.contains_key(scope),
            "directory access already belongs to an active execution"
        );
        directory.insert(scope.clone(), policy.clone());
        Ok(DirectoryPolicyGuard {
            scope: scope.clone(),
            policy,
            approvals: self.clone(),
        })
    }

    /// Configure future requests without extending any pending deadline.
    pub fn configure_timeout(&self, session_id: &str, timeout: InputTimeout) -> Result<()> {
        self.timeout_by_session
            .lock()
            .map_err(|_| {
                crate::error::HarnessError::Rejected("approval timeout lock poisoned".to_owned())
            })?
            .insert(session_id.to_owned(), timeout.validate()?);
        Ok(())
    }

    /// Read the current settings for one session independently of active provider work.
    pub fn approval_timeout(&self, session_id: &str) -> Result<InputTimeout> {
        Ok(self
            .timeout_by_session
            .lock()
            .map_err(|_| {
                crate::error::HarnessError::Rejected("approval timeout lock poisoned".to_owned())
            })?
            .get(session_id)
            .copied()
            .unwrap_or_default())
    }

    /// Consume one thread's automatic-rejection guidance at its next continuation boundary.
    pub(crate) fn take_timeout_feedback(
        &self,
        thread: &crate::session::provider::ThreadIdentity,
    ) -> Result<Option<ApprovalTimeoutFeedback>> {
        let feedback = self
            .feedback_by_thread
            .lock()
            .map_err(|_| {
                crate::error::HarnessError::Rejected("approval feedback lock poisoned".to_owned())
            })?
            .remove(thread);
        self.publish_timeout_feedback(thread)?;
        Ok(feedback)
    }

    /// Drop one thread's feedback for requests whose turns completed normally after expiring.
    ///
    /// The provider already received each expiry as a tool rejection inside that turn and
    /// answered it, so a continuation turn would only repeat the answer. Feedback for a turn that
    /// failed or was interrupted, or for a request that expired after its turn settled, remains.
    pub(crate) fn discard_settled_timeout_feedback(
        &self,
        thread: &crate::session::provider::ThreadIdentity,
        exchange: &Exchange,
    ) -> Result<()> {
        let discarded = {
            let mut feedback_by_thread = self.feedback_by_thread.lock().map_err(|_| {
                crate::error::HarnessError::Rejected("approval feedback lock poisoned".to_owned())
            })?;
            let Some(feedback) = feedback_by_thread.get_mut(thread) else {
                return Ok(());
            };
            let discarded = feedback.discard_settled_turns(exchange);
            if feedback.is_empty() {
                feedback_by_thread.remove(thread);
            }
            discarded
        };
        // Watchers wake only when feedback they could act on actually disappeared.
        if discarded {
            self.publish_timeout_feedback(thread)?;
        }
        Ok(())
    }

    /// Subscribe to one thread's retained feedback without losing changes during registration.
    pub(crate) fn subscribe_timeout_feedback(
        &self,
        thread: &crate::session::provider::ThreadIdentity,
    ) -> Result<tokio::sync::watch::Receiver<bool>> {
        let feedback = self.feedback_by_thread.lock().map_err(|_| {
            crate::error::HarnessError::Rejected("approval feedback lock poisoned".to_owned())
        })?;
        let mut watch = self.feedback_watch.lock().map_err(|_| {
            crate::error::HarnessError::Rejected(
                "approval feedback subscription lock poisoned".to_owned(),
            )
        })?;
        watch.retain(|_, sender| sender.receiver_count() > 0);
        Ok(watch
            .entry(thread.clone())
            .or_insert_with(|| tokio::sync::watch::channel(feedback.contains_key(thread)).0)
            .subscribe())
    }

    fn publish_timeout_feedback(
        &self,
        thread: &crate::session::provider::ThreadIdentity,
    ) -> Result<()> {
        let feedback = self.feedback_by_thread.lock().map_err(|_| {
            crate::error::HarnessError::Rejected("approval feedback lock poisoned".to_owned())
        })?;
        let mut watch = self.feedback_watch.lock().map_err(|_| {
            crate::error::HarnessError::Rejected(
                "approval feedback subscription lock poisoned".to_owned(),
            )
        })?;
        watch.retain(|_, sender| sender.receiver_count() > 0);
        if let Some(sender) = watch.get(thread) {
            sender.send_if_modified(|pending| {
                let next = feedback.contains_key(thread);
                if *pending == next {
                    false
                } else {
                    *pending = next;
                    true
                }
            });
        }
        Ok(())
    }

    /// Expire every timed approval that one thread awaits, exactly as its elapsed deadline would.
    ///
    /// Only the mock provider's deterministic control surface calls this, so integration
    /// fixtures can exercise automatic rejection without waiting on the real clock. Approvals
    /// without a deadline are left pending, and the count of triggered approvals is returned.
    pub(crate) fn expire_pending_for_thread(
        &self,
        thread: &crate::session::provider::ThreadIdentity,
    ) -> Result<usize> {
        let pending_map = self.pending_map.lock().map_err(|_| {
            crate::error::HarnessError::Rejected("approval registry lock poisoned".to_owned())
        })?;
        let mut expired_count = 0;
        for pending in pending_map.values().filter(|pending| {
            pending.view.deadline.is_some() && pending.view.thread.as_ref() == Some(thread)
        }) {
            // A stored permit lets a trigger that precedes the waiter's poll still win.
            pending.expiry_trigger.notify_one();
            expired_count += 1;
        }
        Ok(expired_count)
    }

    /// Check whether one thread needs a serialized continuation after denial.
    pub fn has_timeout_feedback(
        &self,
        thread: &crate::session::provider::ThreadIdentity,
    ) -> Result<bool> {
        Ok(self
            .feedback_by_thread
            .lock()
            .map_err(|_| {
                crate::error::HarnessError::Rejected("approval feedback lock poisoned".to_owned())
            })?
            .contains_key(thread))
    }

    pub fn store(&self) -> Arc<RwLock<PermissionStore>> {
        Arc::clone(&self.store)
    }

    /// Load approvals from the permission document at `document_path`, writing the default
    /// rules when the file is absent. The caller owns the document's directory and its cleanup.
    pub fn load(
        document_path: impl Into<PathBuf>,
        workspace: impl AsRef<Path>,
    ) -> Result<Arc<Self>> {
        let store = PermissionStore::load(document_path, workspace.as_ref())?;
        Ok(Arc::new(Self::new(Arc::new(RwLock::new(store)))))
    }

    /// Evaluate file access and saved rules before resolving ordinary tool approval.
    pub async fn authorize(
        &self,
        approval_mode: ApprovalMode,
        request: PermissionRequest,
        address: Option<crate::session::provider::TurnAddress>,
        event_sink: Option<&HarnessEventSink>,
    ) -> Result<ApprovalResolution> {
        self.authorize_scoped(
            approval_mode,
            request,
            address,
            event_sink,
            None,
            ApprovalSource::Managed,
        )
        .await
    }

    /// Evaluate approval while a provider callback remains active.
    pub(crate) async fn authorize_scoped(
        &self,
        approval_mode: ApprovalMode,
        mut request: PermissionRequest,
        address: Option<crate::session::provider::TurnAddress>,
        event_sink: Option<&HarnessEventSink>,
        cancellation: Option<Arc<ApprovalCancellation>>,
        approval_source: ApprovalSource,
    ) -> Result<ApprovalResolution> {
        if request.target_list.is_empty()
            || request
                .target_list
                .iter()
                .any(|target| matches!(target, PermissionTarget::Unknown))
        {
            return Ok(ApprovalResolution::DenyPolicy);
        }
        // The child's address identifies the prompt. Directory authority stays with
        // the original invocation that owns the callback and opened the workspace.
        let policy_scope = match approval_source {
            ApprovalSource::Provider => event_sink
                .and_then(HarnessEventSink::policy_scope)
                .or_else(|| address.as_ref().map(|address| &address.scope)),
            ApprovalSource::Managed => address
                .as_ref()
                .map(|address| &address.scope)
                .or_else(|| event_sink.and_then(|sink| sink.scope().invocation())),
        };
        let directory_policy = policy_scope
            .map(|scope| {
                self.directory_by_scope
                    .lock()
                    .map(|directory| directory.get(scope).cloned())
                    .map_err(|_| {
                        crate::error::HarnessError::Rejected(
                            "directory permission lock poisoned".to_owned(),
                        )
                    })
            })
            .transpose()?
            .flatten();
        let requires_tui_test = request.target_list.iter().any(|target| {
            let PermissionTarget::Command { command, shell } = target else {
                return false;
            };
            normalize_command_in(command, shell.unwrap_or_default())
                .invocation_list
                .iter()
                .any(invokes_tui_test)
        });
        require_tui_test(requires_tui_test, directory_policy.as_deref())?;
        let (mut evaluation, precheck_notice) = (async {
            let (workspace, evaluation) = {
                let mut store = self.store.write().map_err(|_| {
                    crate::error::HarnessError::Rejected(
                        "permission store lock poisoned".to_owned(),
                    )
                })?;
                store.refresh()?;
                let workspace = store.compiled().workspace().to_path_buf();
                let evaluation = if let Some(policy) = &directory_policy {
                    let mut evaluation = policy.evaluate_with_tui_test(
                        &store.compiled(),
                        &mut request,
                        requires_tui_test,
                    )?;
                    if protected_target(&request, &store) {
                        evaluation.decision = PermissionDecision::Deny;
                    }
                    evaluation
                } else {
                    let mut evaluation = store.compiled().evaluate(&request)?;
                    if protected_target(&request, &store) {
                        evaluation.decision = PermissionDecision::Deny;
                    }
                    evaluation
                };
                (workspace, evaluation)
            };
            // Only an approval the user will answer runs the preflight; Allow and Deny modes
            // decide Ask without it.
            let mut precheck_notice = Vec::new();
            if evaluation.decision == PermissionDecision::Ask && approval_mode == ApprovalMode::Ask
            {
                for target in &request.target_list {
                    if let PermissionTarget::Command { command, shell } = target {
                        let shell = shell.unwrap_or_default();
                        let resolution = forge_shell::resolution::validate_command_resolution(
                            command, shell, &workspace,
                        )
                        .await;
                        precheck_notice.extend(command_precheck(shell, resolution)?);
                    }
                }
            }
            Ok::<_, crate::error::HarnessError>((evaluation, precheck_notice))
        })
        .await?;
        require_tui_test(requires_tui_test, directory_policy.as_deref())?;
        if evaluation.decision != PermissionDecision::Deny
            && let Some(thread) = address.as_ref()
                .map(|address| address.scope.thread())
                .or_else(|| event_sink.map(|sink| sink.scope().thread()))
            && self.apply_skill_permissions(
                &thread, &request, &mut evaluation, directory_policy.as_deref(),
            )? == PermissionDecision::Deny
        {
            return Ok(ApprovalResolution::DenyPolicy);
        }
        let automatic = match (evaluation.decision, approval_mode) {
            (PermissionDecision::Allow, _) => {
                Some((ApprovalResolution::AllowOnce, ApprovalDecisionSource::SavedPolicy))
            }
            (PermissionDecision::Deny, _) => {
                Some((ApprovalResolution::DenyPolicy, ApprovalDecisionSource::SavedPolicy))
            }
            (PermissionDecision::Ask, ApprovalMode::Deny) => {
                Some((ApprovalResolution::DenyMode, ApprovalDecisionSource::ApprovalMode))
            }
            (PermissionDecision::Ask, ApprovalMode::Allow) => {
                Some((ApprovalResolution::AllowOnce, ApprovalDecisionSource::ApprovalMode))
            }
            (PermissionDecision::Ask, ApprovalMode::Ask) => None,
        };
        if let Some((resolution, source)) = automatic {
            Self::emit_automatic(
                event_sink,
                address.as_ref(),
                &request,
                resolution,
                source,
                approval_source,
            )?;
            return Ok(resolution);
        }
        let thread = address
            .as_ref()
            .map(|address| address.scope.thread())
            .or_else(|| event_sink.map(|sink| sink.scope().thread()));
        // Native callbacks can reuse IDs. Give the pending host request its own identity.
        request.id = Uuid::new_v4().to_string();
        let mut view = ApprovalRequestView::from_evaluation(
            &request,
            &evaluation,
            directory_policy.as_deref(),
        )?;
        if !precheck_notice.is_empty() {
            view.reason = Some(
                view.reason
                    .take()
                    .into_iter()
                    .chain(precheck_notice)
                    .collect::<Vec<_>>()
                    .join(" "),
            );
        }
        view.thread = thread;
        let subject = request.subject.clone();
        let policy_recheck = PolicyRecheck {
            request,
            directory_policy,
            requires_tui_test,
        };
        self.wait_for_approval(
            view,
            evaluation.pending_target_list,
            ApprovalContext {
                subject,
                address,
                event_sink,
                cancellation,
                kind: approval_source,
                policy_recheck: Some(policy_recheck),
            },
        )
        .await
    }

    /// Reviews one exact proposal without creating reusable permission grants.
    pub(crate) async fn review(
        &self,
        title: String,
        detail: String,
        scope: crate::session::provider::InvocationScope,
        event_sink: &HarnessEventSink,
    ) -> Result<ApprovalResolution> {
        let view = ApprovalRequestView {
            id: Uuid::new_v4().to_string(),
            thread: Some(scope.thread()),
            exchange_id: Some(scope.exchange_id.to_string()),
            turn_id: None,
            provider: None,
            reason: None,
            deadline: None,
            resolution_source: ResolutionSource::User,
            item_list: vec![ApprovalItem {
                id: "proposal".into(),
                title,
                detail,
                command_list: Vec::new(),
                choice_list: vec![
                    ApprovalChoice {
                        id: "allow_once".into(),
                        label: "Approve update".into(),
                        resolution: ApprovalResolution::AllowOnce,
                        rule_list: Vec::new(),
                        directory: None,
                    },
                    ApprovalChoice {
                        id: "deny_once".into(),
                        label: "Reject update".into(),
                        resolution: ApprovalResolution::DenyOnce,
                        rule_list: Vec::new(),
                        directory: None,
                    },
                    ApprovalChoice {
                        id: "cancel".into(),
                        label: "Cancel update".into(),
                        resolution: ApprovalResolution::Cancel,
                        rule_list: Vec::new(),
                        directory: None,
                    },
                ],
            }],
        };
        self.wait_for_approval(
            view,
            vec![PermissionTarget::HostTool {
                name: "review_proposal".into(),
            }],
            ApprovalContext {
                subject: PermissionSubject::Unattached,
                address: None,
                event_sink: Some(event_sink),
                cancellation: None,
                kind: ApprovalSource::Managed,
                policy_recheck: None,
            },
        )
        .await
    }

    /// Await a decision under the current policy while the request remains active.
    async fn wait_for_approval(
        &self,
        mut view: ApprovalRequestView,
        targets: Vec<PermissionTarget>,
        context: ApprovalContext<'_>,
    ) -> Result<ApprovalResolution> {
        let ApprovalContext {
            subject,
            address,
            event_sink,
            cancellation,
            kind: approval_source,
            policy_recheck,
        } = context;
        if let Some(sink) = event_sink {
            view.exchange_id = sink
                .scope()
                .invocation()
                .map(|scope| scope.exchange_id.to_string());
        }
        if let Some(address) = &address {
            view.turn_id = Some(address.turn_id.clone());
        }
        let id = view.id.clone();
        let session_id = view
            .thread
            .as_ref()
            .map(|thread| thread.session_id().as_str())
            .unwrap_or_default();
        let timeout = self.approval_timeout(session_id)?;
        view.deadline = timeout.deadline(now_ms()?)?;
        let presentation =
            permission_request(&view, &subject, targets, address.as_ref(), event_sink)?;
        let expires = tokio::time::Instant::now() + timeout.duration();
        let (sender, mut receiver) = oneshot::channel();
        let token = Uuid::new_v4();
        let expiry_trigger = Arc::new(tokio::sync::Notify::new());
        {
            let _decision = ApprovalCancellation::lock(cancellation.as_deref())?;
            crate::error::ensure!(
                !cancellation
                    .as_deref()
                    .is_some_and(ApprovalCancellation::is_cancelled),
                "provider approval callback was cancelled"
            );
            let mut pending = self.pending_map.lock().map_err(|_| {
                crate::error::HarnessError::Rejected("approval registry lock poisoned".to_owned())
            })?;
            crate::error::ensure!(
                !pending.contains_key(&id),
                "approval request {id} is already pending"
            );
            pending.insert(
                id.clone(),
                PendingApproval {
                    token,
                    view,
                    policy_recheck,
                    presentation: presentation.clone(),
                    approval_source,
                    response: sender,
                    resolution_sink: event_sink.cloned(),
                    callback_cancellation: cancellation.clone(),
                    expiry_trigger: Arc::clone(&expiry_trigger),
                },
            );
        }
        let _registration = PendingApprovalGuard {
            registry: &self.pending_map,
            id: id.clone(),
            token,
        };
        if let Some(event_sink) = event_sink {
            event_sink.send_host(HostEvent::PermissionApproval {
                approval_source,
                event: PermissionApprovalEvent::Requested(presentation),
            })?;
        }
        let expiry = async {
            if timeout.amount == 0 {
                std::future::pending::<()>().await;
            }
            tokio::select! {
                () = tokio::time::sleep_until(expires) => {}
                () = expiry_trigger.notified() => {}
            }
        };
        tokio::select! {
            result = &mut receiver => result.with_context(|| format!("approval request {id} was cancelled")),
            () = expiry => {
                let pending = {
                    let _decision = ApprovalCancellation::lock(cancellation.as_deref())?;
                    if cancellation
                        .as_deref()
                        .is_some_and(ApprovalCancellation::is_cancelled)
                    {
                        return Ok(ApprovalResolution::Cancel);
                    }
                    let mut pending = self.pending_map.lock().map_err(|_| crate::error::HarnessError::Rejected("approval registry lock poisoned".to_owned()))?.remove(&id);
                    if let Some(pending) = &mut pending {
                        pending.view.resolution_source = ResolutionSource::Timeout;
                        if let Some(thread) = &pending.view.thread {
                            {
                                let mut feedback_by_thread = self.feedback_by_thread.lock().map_err(|_| crate::error::HarnessError::Rejected("approval feedback lock poisoned".to_owned()))?;
                                let feedback = feedback_by_thread.entry(thread.clone()).or_default();
                                feedback.request_push(pending.presentation.clone());
                            }
                            self.publish_timeout_feedback(thread)?;
                        }
                    }
                    pending
                };
                if let Some(pending) = pending {
                    Self::emit_resolution(event_sink, &pending, &[], &[], true)?;
                    Ok(ApprovalResolution::TimedOut)
                } else {
                    // A manual resolver already owns the terminal decision and its persistence.
                    receiver.await.with_context(|| format!("approval request {id} was cancelled"))
                }
            }
        }
    }

    /// Resolve only requests issued by this session or one of its agents.
    pub(crate) fn resolve_for_session(
        &self,
        session: &str,
        approval_id: &str,
        answers: &[ApprovalAnswer],
    ) -> Result<ApprovalRequestView> {
        self.resolve_pending(Some(session), approval_id, answers, None)
    }

    /// Resolve a pending request and publish its terminal event on the requesting execution's stream.
    /// Use `event_sink` only when the request was registered without a stream.
    pub fn resolve(
        &self,
        approval_id: &str,
        answer_list: &[ApprovalAnswer],
        event_sink: Option<&HarnessEventSink>,
    ) -> Result<ApprovalRequestView> {
        self.resolve_pending(None, approval_id, answer_list, event_sink)
    }

    fn resolve_pending(
        &self,
        session: Option<&str>,
        approval_id: &str,
        answer_list: &[ApprovalAnswer],
        event_sink: Option<&HarnessEventSink>,
    ) -> Result<ApprovalRequestView> {
        let (pending, resolution, directory_list, selected, persisted) = {
            let (token, cancellation) = self
                .pending_map
                .lock()
                .map_err(|_| {
                    crate::error::HarnessError::Rejected(
                        "approval registry lock poisoned".to_owned(),
                    )
                })?
                .get(approval_id)
                .filter(|pending| {
                    session.is_none_or(|id| {
                        pending
                            .view
                            .thread
                            .as_ref()
                            .is_some_and(|thread| thread.session_id().as_str() == id)
                    })
                })
                .map(|pending| (pending.token, pending.callback_cancellation.clone()))
                .with_context(|| format!("approval request is no longer pending: {approval_id}"))?;
            let _decision = ApprovalCancellation::lock(cancellation.as_deref())?;
            crate::error::ensure!(
                !cancellation
                    .as_deref()
                    .is_some_and(ApprovalCancellation::is_cancelled),
                "provider approval callback was cancelled"
            );
            let (pending, resolution, rule_list, directory_list, selected) = {
                let mut pending_map = self.pending_map.lock().map_err(|_| {
                    crate::error::HarnessError::Rejected(
                        "approval registry lock poisoned".to_owned(),
                    )
                })?;
                let std::collections::btree_map::Entry::Occupied(entry) =
                    pending_map.entry(approval_id.to_owned())
                else {
                    crate::error::bail!("approval request is no longer pending: {approval_id}");
                };
                let pending = entry.get();
                crate::error::ensure!(
                    pending.token == token,
                    "approval request was replaced: {approval_id}"
                );
                crate::error::ensure!(
                    !pending
                        .view
                        .deadline
                        .as_ref()
                        .is_some_and(|deadline| deadline.expired(0)),
                    "approval request timed out: {approval_id}"
                );
                crate::error::ensure!(
                    answer_list.len() == pending.view.item_list.len(),
                    "every approval item requires one answer"
                );
                let mut answer_map = BTreeMap::new();
                for answer in answer_list {
                    crate::error::ensure!(
                        answer_map
                            .insert(&answer.item_id, &answer.choice_id)
                            .is_none(),
                        "duplicate approval item: {}",
                        answer.item_id
                    );
                }
                let mut selected = Vec::new();
                let mut resolution = ApprovalResolution::AllowOnce;
                let mut rule_map = BTreeMap::new();
                let mut directory_list = Vec::new();
                for item in &pending.view.item_list {
                    let choice_id = answer_map
                        .get(&item.id)
                        .with_context(|| format!("missing approval item: {}", item.id))?;
                    let choice = item
                        .choice_list
                        .iter()
                        .find(|choice| &choice.id == *choice_id)
                        .with_context(|| format!("unknown approval choice: {choice_id}"))?;
                    selected.push((item.id.clone(), choice.clone()));
                    if let Some(directory) = &choice.directory
                        && !directory_list.contains(directory)
                    {
                        directory_list.push(directory.clone());
                    }
                    match choice.resolution {
                        ApprovalResolution::Cancel => resolution = ApprovalResolution::Cancel,
                        ApprovalResolution::TimedOut
                        | ApprovalResolution::DenyOnce
                        | ApprovalResolution::DenyExact
                        | ApprovalResolution::DenyBroad
                            if resolution != ApprovalResolution::Cancel =>
                        {
                            resolution = ApprovalResolution::DenyOnce
                        }
                        _ => {}
                    }
                    let decision = match choice.resolution {
                        ApprovalResolution::AllowExact | ApprovalResolution::AllowBroad => {
                            Some(PermissionDecision::Allow)
                        }
                        ApprovalResolution::DenyExact | ApprovalResolution::DenyBroad => {
                            Some(PermissionDecision::Deny)
                        }
                        _ => None,
                    };
                    if let Some(decision) = decision {
                        for rule in &choice.rule_list {
                            if let Some(previous) = rule_map.insert(rule.clone(), decision) {
                                crate::error::ensure!(
                                    previous == decision,
                                    "conflicting approval decisions for {} {}",
                                    rule.0,
                                    rule.1
                                );
                            }
                        }
                    }
                }
                let rule_list = if resolution == ApprovalResolution::Cancel {
                    Vec::new()
                } else {
                    rule_map
                        .into_iter()
                        .map(|((category, pattern), decision)| (category, pattern, decision))
                        .collect()
                };
                crate::error::ensure!(
                    !pending.response.is_closed(),
                    "provider no longer waits for approval {approval_id}"
                );
                let pending = entry.remove();
                if resolution != ApprovalResolution::AllowOnce {
                    directory_list.clear();
                }
                (pending, resolution, rule_list, directory_list, selected)
            };
            let persisted = (|| -> Result<()> {
                if let Some(recheck) = &pending.policy_recheck
                    && (resolution == ApprovalResolution::AllowOnce || !rule_list.is_empty())
                {
                    self.store
                        .write()
                        .map_err(|_| {
                            crate::error::HarnessError::Rejected(
                                "permission store lock poisoned".to_owned(),
                            )
                        })?
                        .validate_and_save_approval(
                            |store| recheck.admits(store),
                            &rule_list,
                            || {
                                if resolution == ApprovalResolution::AllowOnce {
                                    recheck.require_tui_test()?;
                                }
                                if !directory_list.is_empty() {
                                    recheck
                                        .directory_policy
                                        .as_ref()
                                        .context("directory policy is no longer available")?
                                        .save(&directory_list)?;
                                }
                                Ok(())
                            },
                        )?;
                }
                Ok(())
            })();
            (pending, resolution, directory_list, selected, persisted)
        };
        let event_sink = pending.resolution_sink.as_ref().or(event_sink);
        if let Err(error) = persisted {
            if error.chain().any(|cause| cause.is::<PolicyDeniedError>()) {
                Self::emit_automatic_resolution(
                    &pending,
                    ApprovalResolution::DenyPolicy,
                    event_sink,
                )?;
                let _ = pending.response.send(ApprovalResolution::DenyPolicy);
                return Err(error);
            }
            Self::emit_cancelled(
                event_sink,
                &pending,
                ApprovalCancellationReason::PersistenceFailed(
                    crate::session::provider::lifecycle_error::diagnostic(
                        forge_provider_api::ProviderOperation::TurnStart,
                        &error,
                    ),
                ),
            )?;
            return Err(error);
        }
        // Queue the terminal event before the provider can resume and finish its turn.
        if !directory_list.is_empty()
            && let Some(sink) = event_sink
        {
            for grant in directory_list.iter().cloned() {
                sink.send_host(HostEvent::DirectoryAccessGranted(DirectoryAccessGrant {
                    request_id: pending.presentation.request_id.clone(),
                    scope: pending.presentation.scope.clone(),
                    grant,
                    granted_at_ms: now_ms()?,
                }))?;
            }
        }
        if resolution == ApprovalResolution::Cancel {
            Self::emit_cancelled(
                event_sink,
                &pending,
                ApprovalCancellationReason::UserCancelled,
            )?;
        } else {
            Self::emit_resolution(event_sink, &pending, &selected, &directory_list, false)?;
        }
        // A committed decision stays committed even if the native requester disconnects.
        pending.response.send(resolution).map_err(|_| {
            crate::error::HarnessError::Rejected(format!(
                "provider no longer waits for approval {approval_id}"
            ))
        })?;
        Ok(pending.view)
    }

    /// List pending requests with their original thread and exact offered choices.
    pub fn pending_presentations(&self) -> Result<Vec<ApprovalRequestPresentation>> {
        self.pending_map
            .lock()
            .map_err(|_| {
                crate::error::HarnessError::Rejected("approval registry lock poisoned".to_owned())
            })?
            .values()
            .map(|pending| {
                Ok(ApprovalRequestPresentation {
                    request: pending.presentation.clone(),
                    approval_source: pending.approval_source,
                    thread: pending
                        .view
                        .thread
                        .clone()
                        .context("pending approval has no original thread")?,
                    exchange_id: pending.view.exchange_id.clone(),
                })
            })
            .collect()
    }

    /// Check for a pending request by ID without copying its command.
    pub(crate) fn has_pending_request(
        &self,
        id: &str,
        scope: &crate::session::provider::EventScope,
        approval_source: ApprovalSource,
    ) -> Result<bool> {
        let thread = scope.thread();
        let exchange = scope.invocation().map(|scope| scope.exchange_id.as_str());
        Ok(self
            .pending_map
            .lock()
            .map_err(|_| {
                crate::error::HarnessError::Rejected("approval registry lock poisoned".to_owned())
            })?
            .get(id)
            .is_some_and(|pending| {
                pending.view.thread.as_ref() == Some(&thread)
                    && pending.view.exchange_id.as_deref() == exchange
                    && pending.approval_source == approval_source
            }))
    }

    /// Read the exchange IDs needed by session admission without copying choices.
    pub(in crate::session) fn pending_exchange_ids(&self) -> Result<Vec<String>> {
        Ok(self
            .pending_map
            .lock()
            .map_err(|_| {
                crate::error::HarnessError::Rejected("approval registry lock poisoned".to_owned())
            })?
            .values()
            .filter_map(|pending| pending.view.exchange_id.clone())
            .collect())
    }

    pub fn pending_list(&self) -> Result<Vec<ApprovalRequestView>> {
        Ok(self
            .pending_map
            .lock()
            .map_err(|_| {
                crate::error::HarnessError::Rejected("approval registry lock poisoned".to_owned())
            })?
            .values()
            .map(|pending| pending.view.clone())
            .collect())
    }

    pub fn cancel_all(&self, event_sink: Option<&HarnessEventSink>) -> Result<()> {
        self.feedback_by_thread
            .lock()
            .map_err(|_| {
                crate::error::HarnessError::Rejected("approval feedback lock poisoned".to_owned())
            })?
            .clear();
        for sender in self
            .feedback_watch
            .lock()
            .map_err(|_| {
                crate::error::HarnessError::Rejected(
                    "approval feedback subscription lock poisoned".to_owned(),
                )
            })?
            .values()
        {
            sender.send_if_modified(|pending| {
                if *pending {
                    *pending = false;
                    true
                } else {
                    false
                }
            });
        }
        let pending_list = {
            let mut pending_map = self.pending_map.lock().map_err(|_| {
                crate::error::HarnessError::Rejected("approval registry lock poisoned".to_owned())
            })?;
            std::mem::take(&mut *pending_map)
                .into_values()
                .collect::<Vec<_>>()
        };
        Self::cancel_pending(
            pending_list,
            event_sink,
            ApprovalCancellationReason::ThreadClosed,
        )
    }

    /// Cancel only approvals owned by the interrupted execution.
    pub fn cancel_thread(
        &self,
        thread: &crate::session::provider::ThreadIdentity,
        event_sink: Option<&HarnessEventSink>,
    ) -> Result<()> {
        self.take_timeout_feedback(thread)?;
        let pending_list = self.take_matching_approvals(|pending| {
            pending.view.thread.as_ref() == Some(thread)
        })?;
        Self::cancel_pending(
            pending_list,
            event_sink,
            ApprovalCancellationReason::TurnInterrupted,
        )
    }

    /// Cancel pending requests for the disconnected provider callbacks.
    pub(crate) fn cancel_provider_approvals(
        &self,
        cancellation: &Arc<ApprovalCancellation>,
    ) -> Result<()> {
        let pending_list = self.take_matching_approvals(|pending| {
            pending
                .callback_cancellation
                .as_ref()
                .is_some_and(|callback| Arc::ptr_eq(callback, cancellation))
        })?;
        Self::cancel_pending(
            pending_list,
            None,
            ApprovalCancellationReason::TurnInterrupted,
        )
    }

    /// Publish cancellation on each request's own stream and release every waiter on failure.
    fn cancel_pending(
        pending_list: Vec<PendingApproval>,
        event_sink: Option<&HarnessEventSink>,
        reason: ApprovalCancellationReason,
    ) -> Result<()> {
        let mut first_error = None;
        for pending in pending_list {
            let sink = pending.resolution_sink.as_ref().or(event_sink);
            let result = pending.cancellation(reason.clone()).and_then(|event| {
                if let Some(sink) = sink {
                    sink.send_host(HostEvent::PermissionApproval {
                        approval_source: pending.approval_source,
                        event,
                    })?;
                }
                Ok(())
            });
            let _ = pending.response.send(ApprovalResolution::Cancel);
            if let Err(error) = result {
                first_error.get_or_insert(error);
            }
        }
        first_error.map_or(Ok(()), Err)
    }

    fn take_matching_approvals(
        &self,
        matches: impl Fn(&PendingApproval) -> bool,
    ) -> Result<Vec<PendingApproval>> {
        let pending_list = {
            let mut pending_map = self.pending_map.lock().map_err(|_| {
                crate::error::HarnessError::Rejected("approval registry lock poisoned".to_owned())
            })?;
            let id_list: Vec<_> = pending_map
                .iter()
                .filter(|(_, pending)| matches(pending))
                .map(|(id, _)| id.clone())
                .collect();
            id_list
                .into_iter()
                .filter_map(|id| pending_map.remove(&id))
                .collect::<Vec<_>>()
        };
        Ok(pending_list)
    }

    /// Preserve automatic permission authority without inventing a pending user choice.
    fn emit_automatic(
        sink: Option<&HarnessEventSink>,
        address: Option<&crate::session::provider::TurnAddress>,
        request: &PermissionRequest,
        resolution: ApprovalResolution,
        source: ApprovalDecisionSource,
        approval_source: ApprovalSource,
    ) -> Result<()> {
        let Some(sink) = sink else {
            return Ok(());
        };
        let scope = approval_scope(&request.subject, address, Some(sink), || {
            Ok(sink.scope().thread_id().clone())
        })?;
        let decision = permission_decision(resolution, None)?;
        let targets = request
            .target_list
            .iter()
            .enumerate()
            .map(|(index, _)| {
                Ok(ResolvedPermissionTarget {
                    target_id: ApprovalTargetId::new(index.to_string())?,
                    decision: decision.clone(),
                    source,
                    rules: Vec::new(),
                    directory_grants: Vec::new(),
                })
            })
            .collect::<Result<Vec<_>>>()?;
        sink.send_host(HostEvent::PermissionApproval {
            approval_source,
            event: PermissionApprovalEvent::Resolved(PermissionApprovalResolution {
                // Native callbacks can reuse IDs. Publish a distinct host decision.
                request_id: ApprovalRequestId::new(Uuid::new_v4().to_string())?,
                scope,
                targets,
                resolved_at_ms: now_ms()?,
            }),
        })?;
        Ok(())
    }

    /// Record a request that Harness refused before checking permissions.
    ///
    /// Checks such as the shell-writer rule, write-off, and protected targets answer the provider
    /// directly. Publishing the decision on the request's own stream lets the tool row show the
    /// host's reason instead of whatever generic denial the provider reports.
    pub(crate) fn record_policy_denial(
        sink: Option<&HarnessEventSink>,
        request: &PermissionRequest,
        reason: &str,
        approval_source: ApprovalSource,
    ) -> Result<()> {
        let Some(sink) = sink else {
            return Ok(());
        };
        let scope = approval_scope(&request.subject, None, Some(sink), || {
            Ok(sink.scope().thread_id().clone())
        })?;
        let targets = request
            .target_list
            .iter()
            .enumerate()
            .map(|(index, _)| {
                Ok(ResolvedPermissionTarget {
                    target_id: ApprovalTargetId::new(index.to_string())?,
                    decision: super::host_event::PermissionDecision::Deny {
                        scope: PermissionRuleScope::Once,
                        reason: SanitizedMessage::new(reason)?,
                    },
                    source: ApprovalDecisionSource::SavedPolicy,
                    rules: Vec::new(),
                    directory_grants: Vec::new(),
                })
            })
            .collect::<Result<Vec<_>>>()?;
        sink.send_host(HostEvent::PermissionApproval {
            approval_source,
            event: PermissionApprovalEvent::Resolved(PermissionApprovalResolution {
                // Adapter request IDs repeat across callbacks; this record needs its own identity.
                request_id: ApprovalRequestId::new(Uuid::new_v4().to_string())?,
                scope,
                targets,
                resolved_at_ms: now_ms()?,
            }),
        })?;
        Ok(())
    }

    /// Publish committed per-target choices with their actual decision source.
    fn emit_resolution(
        event_sink: Option<&HarnessEventSink>,
        pending: &PendingApproval,
        selected: &[(String, ApprovalChoice)],
        committed_directory_grants: &[crate::session::approvals::directory::DirectoryGrant],
        timed_out: bool,
    ) -> Result<()> {
        if let Some(sink) = event_sink {
            let targets = if timed_out {
                pending
                    .presentation
                    .targets
                    .iter()
                    .map(|target| ResolvedPermissionTarget {
                        target_id: target.target_id.clone(),
                        decision: super::host_event::PermissionDecision::TimedOut,
                        source: ApprovalDecisionSource::Timeout,
                        rules: Vec::new(),
                        directory_grants: Vec::new(),
                    })
                    .collect()
            } else {
                selected
                    .iter()
                    .map(|(id, choice)| {
                        Ok(ResolvedPermissionTarget {
                            target_id: ApprovalTargetId::new(id.clone())?,
                            decision: permission_decision(choice.resolution, choice.directory.as_ref())?,
                            source: ApprovalDecisionSource::User,
                            rules: choice_rules(choice)?,
                            directory_grants: choice
                                .directory
                                .iter()
                                .filter(|grant| committed_directory_grants.contains(grant))
                                .cloned()
                                .collect(),
                        })
                    })
                    .collect::<Result<Vec<_>>>()?
            };
            sink.send_host(HostEvent::PermissionApproval {
                approval_source: pending.approval_source,
                event: PermissionApprovalEvent::Resolved(PermissionApprovalResolution {
                    request_id: pending.presentation.request_id.clone(),
                    scope: pending.presentation.scope.clone(),
                    targets,
                    resolved_at_ms: now_ms()?,
                }),
            })?;
        }
        Ok(())
    }

    /// End a request without fabricating a user denial.
    fn emit_cancelled(
        event_sink: Option<&HarnessEventSink>,
        pending: &PendingApproval,
        reason: ApprovalCancellationReason,
    ) -> Result<()> {
        if let Some(sink) = event_sink {
            sink.send_host(HostEvent::PermissionApproval {
                approval_source: pending.approval_source,
                event: pending.cancellation(reason)?,
            })?;
        }
        Ok(())
    }
}

/// Revokes only the matching execution's reported file authorization when its provider settles.
pub(crate) struct DirectoryPolicyGuard {
    scope: crate::session::provider::InvocationScope,
    policy: Arc<DirectoryPolicy>,
    approvals: Arc<Approvals>,
}

impl DirectoryPolicyGuard {
    /// Get the directory evaluator owned by this admitted provider invocation.
    pub(crate) fn policy(&self) -> Arc<DirectoryPolicy> {
        self.policy.clone()
    }
}

impl Drop for DirectoryPolicyGuard {
    fn drop(&mut self) {
        if let Ok(mut directory) = self.approvals.directory_by_scope.lock()
            && directory
                .get(&self.scope)
                .is_some_and(|policy| Arc::ptr_eq(policy, &self.policy))
        {
            directory.remove(&self.scope);
        }
    }
}

/// Decide whether a command's resolution preflight blocks its approval.
///
/// A command that analysis rejects is denied. A discovery interpreter that could not answer
/// says nothing about the command, so the approval proceeds with a notice telling the user the
/// command was not pre-checked; the user's decision remains the authority.
fn command_precheck(
    shell: forge_shell::shell::CommandShell,
    resolution: std::result::Result<(), forge_shell::resolution::ResolutionError>,
) -> std::result::Result<Option<String>, crate::session::approvals::matcher::CommandAnalysisError> {
    use forge_shell::resolution::ResolutionError;
    match resolution {
        Ok(()) => Ok(None),
        Err(ResolutionError::Analysis(failure)) => {
            Err(crate::session::approvals::matcher::CommandAnalysisError { shell, failure })
        }
        Err(ResolutionError::DiscoveryUnavailable { message, .. }) => Ok(Some(format!(
            "Harness could not pre-check this command's names ({message})."
        ))),
    }
}

pub fn protected_target(request: &PermissionRequest, store: &PermissionStore) -> bool {
    request.target_list.iter().any(|target| match target {
        PermissionTarget::Write { path } => store.protects(Path::new(path)),
        PermissionTarget::Command { command, shell } => {
            store.protects_command_in(command, shell.unwrap_or_default())
        }
        _ => false,
    })
}

pub use super::approval_view::{
    ApprovalAnswer, ApprovalChoice, ApprovalCommand, ApprovalItem, ApprovalRequestView,
    ApprovalResolution,
};

/// Address an approval to the narrowest thread it can name.
///
/// A request that names its tool item addresses that item within its turn, taken from the
/// explicit turn address or, for a provider callback, from the requesting invocation.
/// Every other request keeps its turn scope, or its thread scope when no turn is known.
fn approval_scope(
    subject: &PermissionSubject,
    address: Option<&crate::session::provider::TurnAddress>,
    sink: Option<&HarnessEventSink>,
    thread_id: impl FnOnce() -> Result<forge_provider_api::ThreadId>,
) -> Result<ApprovalScope> {
    let turn = match (
        address,
        subject,
        sink.and_then(|sink| sink.scope().invocation()),
    ) {
        (Some(address), _, _) => Some((address.thread_id.clone(), address.turn_id.clone())),
        (None, PermissionSubject::Tool(_), Some(invocation)) => Some((
            invocation.thread_id.clone(),
            invocation.turn_id.clone(),
        )),
        (None, _, _) => None,
    };
    Ok(match (subject, turn) {
        (PermissionSubject::Tool(item_id), Some((thread_id, turn_id))) => ApprovalScope::Item {
            thread_id,
            turn_id,
            item_id: item_id.clone(),
        },
        (_, Some((thread_id, turn_id))) => ApprovalScope::Turn { thread_id, turn_id },
        (_, None) => ApprovalScope::Thread {
            thread_id: thread_id()?,
        },
    })
}

/// Capture the immutable permission thread and independently identified target choices.
fn permission_request(
    view: &ApprovalRequestView,
    subject: &PermissionSubject,
    targets: Vec<PermissionTarget>,
    address: Option<&crate::session::provider::TurnAddress>,
    sink: Option<&HarnessEventSink>,
) -> Result<PermissionApprovalRequest> {
    let scope = approval_scope(subject, address, sink, || {
        Ok(view
            .thread
            .clone()
            .or_else(|| sink.map(|sink| sink.scope().thread()))
            .context("approval has no original thread")?
            .thread_id())
    })?;
    crate::error::ensure!(
        targets.len() == view.item_list.len(),
        "approval targets do not match presentation items"
    );
    let targets = view
        .item_list
        .iter()
        .zip(targets)
        .map(|(item, target)| {
            let choices = item
                .choice_list
                .iter()
                .filter(|choice| choice.resolution != ApprovalResolution::Cancel)
                .map(|choice| {
                    Ok(PermissionApprovalChoice::new(
                        choice.id.clone(),
                        choice.label.clone(),
                        permission_decision(choice.resolution, choice.directory.as_ref())?,
                        choice_rules(choice)?,
                        choice.directory.iter().cloned().collect(),
                    )?)
                })
                .collect::<Result<Vec<_>>>()?;
            Ok(PermissionApprovalTarget {
                target_id: ApprovalTargetId::new(item.id.clone())?,
                target,
                title: item.title.clone(),
                detail: item.detail.clone(),
                commands: item.command_list.clone(),
                choices,
            })
        })
        .collect::<Result<Vec<_>>>()?;
    Ok(PermissionApprovalRequest {
        request_id: ApprovalRequestId::new(view.id.clone())?,
        scope,
        reason: view
            .reason
            .as_ref()
            .map(|reason| SanitizedMessage::new(reason.clone()))
            .transpose()?,
        targets,
        deadline: view.deadline.clone(),
    })
}

/// Translate callback dispositions without conflating timeout or cancellation.
fn permission_decision(
    resolution: ApprovalResolution,
    directory: Option<&crate::session::approvals::directory::DirectoryGrant>,
) -> Result<super::host_event::PermissionDecision> {
    use super::host_event::PermissionDecision as Decision;
    use PermissionRuleScope::{BroadRule, ExactRule, Once};

    let deny = |scope, reason| {
        Ok(Decision::Deny {
            scope,
            reason: SanitizedMessage::new(reason)?,
        })
    };
    match resolution {
        ApprovalResolution::AllowOnce => Ok(Decision::Allow {
            scope: if directory.is_some() { BroadRule } else { Once },
        }),
        ApprovalResolution::AllowExact => Ok(Decision::Allow { scope: ExactRule }),
        ApprovalResolution::AllowBroad => Ok(Decision::Allow { scope: BroadRule }),
        ApprovalResolution::DenyOnce => deny(Once, "Permission denied"),
        ApprovalResolution::DenyExact => deny(ExactRule, "Permission denied"),
        ApprovalResolution::DenyBroad => deny(BroadRule, "Permission denied"),
        ApprovalResolution::DenyPolicy => deny(
            Once,
            "A saved permission rule or Harness access policy rejects this operation.",
        ),
        ApprovalResolution::DenyMode => {
            deny(Once, "The approval mode denies requests that need confirmation.")
        }
        ApprovalResolution::TimedOut => Ok(Decision::TimedOut),
        ApprovalResolution::Cancel => {
            crate::error::bail!("cancellation is not a permission decision")
        }
    }
}

/// Preserve the established category and exact displayed saved pattern.
fn choice_rules(choice: &ApprovalChoice) -> Result<Vec<ApprovalRulePattern>> {
    choice
        .rule_list
        .iter()
        .map(|(category, pattern)| {
            Ok(ApprovalRulePattern {
                category: ApprovalRuleCategory::from_saved_category(category)
                    .context("unsupported permission rule category")?,
                pattern: pattern.clone(),
            })
        })
        .collect()
}

/// Read a checked wall-clock timestamp for approval deadlines and notifications.
fn now_ms() -> Result<i64> {
    Ok(i64::try_from(
        std::time::SystemTime::now()
            .duration_since(std::time::UNIX_EPOCH)?
            .as_millis(),
    )?)
}

#[cfg(test)]
mod tests;
