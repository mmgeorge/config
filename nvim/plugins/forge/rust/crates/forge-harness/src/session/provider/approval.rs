use super::approval_choices::{allow, approval_targets, deny, once_choice};
use super::approval_timeout::ApprovalTimeoutFeedback;
pub(crate) use crate::error::TuiTestDisabledError;
use crate::error::{Context, Result};
use crate::protocol::approval::ApprovalAnswer;
use crate::session::approvals::command::{invokes_tui_test, normalize_command_in};
use crate::session::approvals::directory::{DirectoryGrant, DirectoryPolicy};
use crate::session::approvals::document;
use crate::session::approvals::matcher::{
    PermissionEvaluation, PermissionRequest, PermissionTarget,
};
use crate::session::approvals::store::PermissionStore;
use crate::session::provider::events::{HarnessEventSink, HostEvent};
use crate::session::provider::host_event::*;
use crate::session::provider::{ProviderRequest, ThreadIdentity, ThreadScope, TurnAddress};
use crate::session::{ApprovalMode, Exchange, InputTimeout, WriteScope};
use forge_provider_api::SanitizedMessage;
use forge_provider_api::permissions::PermissionSubject;
use std::collections::{BTreeMap, HashMap};
use std::path::Path;
use std::sync::{Arc, Mutex, MutexGuard, RwLock};
use tokio::sync::{oneshot, watch};
use uuid::Uuid;

/// Choice that rejects the whole request. The editor offers it beside the listed choices.
const CANCEL_CHOICE: &str = "cancel";

/// Explain a refusal made by a saved rule or access policy.
pub(crate) const POLICY_DENIAL: &str =
    "A saved permission rule or Harness access policy rejects this operation.";

/// Record how Harness answered one permission request.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum ApprovalResolution {
    /// Run this request. Any rule the user chose with it is already saved.
    AllowOnce,
    /// The user rejected this request alone.
    DenyOnce,
    /// The user saved a rule that denies this request.
    DenyRule,
    /// Automatic denial by saved permissions or filesystem access policy.
    DenyPolicy,
    /// Automatic denial because approval prompts are disabled.
    DenyMode,
    /// Rejects an expired request without recording a persistent rule.
    TimedOut,
    Cancel,
}

/// The provider or host work that asked for permission.
pub(crate) struct ApprovalRequester<'scope> {
    /// The child turn that asked, when it is not the invocation itself.
    pub(crate) address: Option<TurnAddress>,
    pub(crate) event_sink: Option<&'scope HarnessEventSink>,
    pub(crate) cancellation: Option<Arc<ApprovalCancellation>>,
    pub(crate) source: ApprovalSource,
}

impl<'scope> ApprovalRequester<'scope> {
    /// Ask on behalf of a host tool that publishes to `event_sink`.
    pub(crate) fn managed(event_sink: Option<&'scope HarnessEventSink>) -> Self {
        Self {
            address: None,
            event_sink,
            cancellation: None,
            source: ApprovalSource::Managed,
        }
    }

    fn thread(&self) -> Option<ThreadIdentity> {
        self.address
            .as_ref()
            .map(|address| address.scope.thread())
            .or_else(|| self.event_sink.map(|sink| sink.scope().thread()))
    }

    /// Address an approval to the narrowest thread it can name.
    ///
    /// A request that names its tool item addresses that item within its turn, taken from the
    /// explicit turn address or, for a provider callback, from the requesting invocation.
    /// Every other request keeps its turn scope, or its thread scope when no turn is known.
    fn scope(&self, subject: &PermissionSubject) -> Result<ApprovalScope> {
        let invocation = self.event_sink.and_then(|sink| sink.scope().invocation());
        let turn = match (&self.address, subject, invocation) {
            (Some(address), _, _) => Some((address.thread_id.clone(), address.turn_id.clone())),
            (None, PermissionSubject::Tool(_), Some(invocation)) => {
                Some((invocation.thread_id.clone(), invocation.turn_id.clone()))
            }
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
                thread_id: self
                    .thread()
                    .context("approval has no original thread")?
                    .thread_id(),
            },
        })
    }

    /// Publish a decision made without asking the user.
    pub(crate) fn record(
        &self,
        request: &PermissionRequest,
        decision: PermissionDecision,
        source: ApprovalDecisionSource,
    ) -> Result<()> {
        if self.event_sink.is_none() {
            return Ok(());
        }
        let ids = (0..request.target_list.len())
            .map(|index| ApprovalTargetId::new(index.to_string()))
            .collect::<Result<Vec<_>, _>>()?;
        send_resolved(
            self.event_sink,
            self.source,
            // Native callbacks can reuse IDs. Publish a distinct host decision.
            ApprovalRequestId::new(Uuid::new_v4().to_string())?,
            self.scope(&request.subject)?,
            decide_all(ids, &decision, source),
        )
    }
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
    /// Directory scope the request was evaluated under.
    directory_policy: Arc<DirectoryPolicy>,
    /// Whether the request runs `tui-test`.
    requires_tui_test: bool,
}

impl PolicyRecheck {
    /// Enforce the session capability independently of saved command rules and approval mode.
    fn require_tui_test(&self) -> Result<()> {
        if self.requires_tui_test && !self.directory_policy.tui_test_enabled()? {
            return Err(TuiTestDisabledError.into());
        }
        Ok(())
    }

    /// Evaluate the request against the store's rules, making its file targets canonical.
    fn evaluate(&mut self, store: &PermissionStore) -> Result<PermissionEvaluation> {
        let mut evaluation = self.directory_policy.evaluate_with_tui_test(
            &store.compiled(),
            &mut self.request,
            self.requires_tui_test,
        )?;
        if protected_target(&self.request, store) {
            evaluation.decision = document::PermissionDecision::Deny;
        }
        Ok(evaluation)
    }

    /// Fail when the store's current rules deny the request or protect one of its targets.
    fn admits(&self, store: &PermissionStore) -> Result<()> {
        if self.clone().evaluate(store)?.decision == document::PermissionDecision::Deny {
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
    request: PermissionApprovalRequest,
    thread: ThreadIdentity,
    exchange_id: Option<String>,
    /// The tool request to check before allowing it or saving rules.
    /// Proposal reviews have no tool request.
    policy_recheck: Option<PolicyRecheck>,
    approval_source: ApprovalSource,
    response: oneshot::Sender<ApprovalResolution>,
    event_sink: Option<HarnessEventSink>,
    callback_cancellation: Option<Arc<ApprovalCancellation>>,
}

impl PendingApproval {
    fn expired(&self) -> bool {
        self.request
            .deadline
            .as_ref()
            .is_some_and(|deadline| deadline.expired(0))
    }

    /// Publish the decision committed for each target.
    fn send_resolved(&self, targets: Vec<ResolvedPermissionTarget>) -> Result<()> {
        send_resolved(
            self.event_sink.as_ref(),
            self.approval_source,
            self.request.request_id.clone(),
            self.request.scope.clone(),
            targets,
        )
    }

    /// Publish one automatic decision for every target.
    fn send_automatic(
        &self,
        decision: PermissionDecision,
        source: ApprovalDecisionSource,
    ) -> Result<()> {
        let ids = self
            .request
            .targets
            .iter()
            .map(|target| target.target_id.clone());
        self.send_resolved(decide_all(ids, &decision, source))
    }

    /// End the request without fabricating a user denial.
    fn send_cancelled(
        &self,
        fallback: Option<&HarnessEventSink>,
        reason: ApprovalCancellationReason,
    ) -> Result<()> {
        let Some(sink) = self.event_sink.as_ref().or(fallback) else {
            return Ok(());
        };
        sink.send_host(HostEvent::PermissionApproval {
            approval_source: self.approval_source,
            event: PermissionApprovalEvent::Cancelled(PermissionApprovalCancellation {
                request_id: self.request.request_id.clone(),
                scope: self.request.scope.clone(),
                reason,
                cancelled_at_ms: crate::clock::checked_now_ms()?,
            }),
        })?;
        Ok(())
    }
}

/// The user's choice for every target of a request, and what committing it saves.
struct SelectedChoices {
    resolution: ApprovalResolution,
    rules: Vec<(String, String, document::PermissionDecision)>,
    grants: Vec<DirectoryGrant>,
    targets: Vec<ResolvedPermissionTarget>,
}

impl SelectedChoices {
    /// Match the answers to the choices offered for this request.
    fn read(request: &PermissionApprovalRequest, answers: &[ApprovalAnswer]) -> Result<Self> {
        crate::error::ensure!(
            answers.len() == request.targets.len(),
            "every approval item requires one answer"
        );
        let mut answer_map = BTreeMap::new();
        for answer in answers {
            crate::error::ensure!(
                answer_map
                    .insert(answer.item_id.as_str(), answer.choice_id.as_str())
                    .is_none(),
                "duplicate approval item: {}",
                answer.item_id
            );
        }
        let mut cancelled = false;
        let mut choices = Vec::new();
        for target in &request.targets {
            let id = target.target_id.as_str();
            let choice_id = *answer_map
                .get(id)
                .with_context(|| format!("missing approval item: {id}"))?;
            if choice_id == CANCEL_CHOICE {
                cancelled = true;
                continue;
            }
            let choice = target
                .choices
                .iter()
                .find(|choice| choice.choice_id() == choice_id)
                .with_context(|| format!("unknown approval choice: {choice_id}"))?;
            choices.push((&target.target_id, choice));
        }
        if cancelled {
            return Ok(Self {
                resolution: ApprovalResolution::Cancel,
                rules: Vec::new(),
                grants: Vec::new(),
                targets: Vec::new(),
            });
        }
        Self::commit(&choices)
    }

    /// Combine one choice per target. A denied target denies the whole request, and a saved
    /// deny rule outranks a single rejection because retrying can never succeed.
    fn commit(choices: &[(&ApprovalTargetId, &PermissionApprovalChoice)]) -> Result<Self> {
        let mut resolution = ApprovalResolution::AllowOnce;
        let mut rule_map = BTreeMap::new();
        for (_, choice) in choices {
            let decision = match choice.decision() {
                PermissionDecision::Allow { .. } => document::PermissionDecision::Allow,
                PermissionDecision::Deny { .. } | PermissionDecision::TimedOut => {
                    document::PermissionDecision::Deny
                }
            };
            if decision == document::PermissionDecision::Deny {
                if !choice.rules().is_empty() {
                    resolution = ApprovalResolution::DenyRule;
                } else if resolution == ApprovalResolution::AllowOnce {
                    resolution = ApprovalResolution::DenyOnce;
                }
            }
            for rule in choice.rules() {
                let category = rule.category.saved_category();
                if let Some(previous) = rule_map.insert((category, &rule.pattern), decision) {
                    crate::error::ensure!(
                        previous == decision,
                        "conflicting approval decisions for {category} {}",
                        rule.pattern
                    );
                }
            }
        }
        let allowed = resolution == ApprovalResolution::AllowOnce;
        let mut grants = Vec::new();
        let mut targets = Vec::new();
        for (target_id, choice) in choices {
            let granted = if allowed {
                choice.directory_grants()
            } else {
                &[]
            };
            for grant in granted {
                if !grants.contains(grant) {
                    grants.push(grant.clone());
                }
            }
            targets.push(ResolvedPermissionTarget {
                target_id: (*target_id).clone(),
                decision: choice.decision().clone(),
                source: ApprovalDecisionSource::User,
                rules: choice.rules().to_vec(),
                directory_grants: granted.to_vec(),
            });
        }
        Ok(Self {
            resolution,
            rules: rule_map
                .into_iter()
                .map(|((category, pattern), decision)| {
                    (category.to_owned(), pattern.clone(), decision)
                })
                .collect(),
            grants,
            targets,
        })
    }

    /// Save the selected rules and directory grants while the current policy admits the request.
    fn save(&self, recheck: &PolicyRecheck, store: &RwLock<PermissionStore>) -> Result<()> {
        let allowed = self.resolution == ApprovalResolution::AllowOnce;
        if !allowed && self.rules.is_empty() {
            return Ok(());
        }
        store
            .write()
            .map_err(|_| store_poisoned())?
            .validate_and_save_approval(
                |store| recheck.admits(store),
                &self.rules,
                || {
                    if allowed {
                        recheck.require_tui_test()?;
                    }
                    if !self.grants.is_empty() {
                        recheck.directory_policy.save(&self.grants)?;
                    }
                    Ok(())
                },
            )
    }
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

    /// Hold off cancellation while a request is registered or answered.
    fn lock_live(cancellation: Option<&Self>) -> Result<Option<MutexGuard<'_, ()>>> {
        let decision = Self::lock(cancellation)?;
        crate::error::ensure!(
            !cancellation.is_some_and(Self::is_cancelled),
            "provider approval callback was cancelled"
        );
        Ok(decision)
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
}

impl Drop for PendingApprovalGuard<'_> {
    /// Remove an unanswered request and announce a disconnected requester.
    fn drop(&mut self) {
        let pending = self
            .registry
            .lock()
            .ok()
            .and_then(|mut pending| pending.remove(&self.id));
        if let Some(pending) = pending {
            let _ = pending.send_cancelled(None, ApprovalCancellationReason::RequesterGone);
        }
    }
}

pub(crate) struct Approvals {
    /// Unanswered requests by their unique request ID.
    pending_map: Mutex<BTreeMap<String, PendingApproval>>,
    store: Arc<RwLock<PermissionStore>>,
    timeout_by_session: Mutex<BTreeMap<String, InputTimeout>>,
    /// Keep pending feedback and its published presence in sync.
    timeout_feedback: Mutex<HashMap<ThreadIdentity, ApprovalTimeoutFeedback>>,
    /// Wake the session when an approval expires.
    pub(crate) timeout_feedback_added: tokio::sync::Notify,
    root_write_scope: Mutex<HashMap<String, Arc<RwLock<WriteScope>>>>,
    /// The approval mode each execution thread's callbacks currently apply.
    ///
    /// A turn records its thread's mode when its callbacks bind, and a mode change replaces it, so
    /// requests later in the same turn follow the new mode without restarting the provider.
    approval_mode_by_thread: Mutex<HashMap<ThreadIdentity, ApprovalMode>>,
}

impl Approvals {
    pub(crate) fn new(store: Arc<RwLock<PermissionStore>>) -> Self {
        Self {
            pending_map: Mutex::new(BTreeMap::new()),
            store,
            timeout_by_session: Mutex::new(BTreeMap::new()),
            timeout_feedback: Mutex::new(HashMap::new()),
            timeout_feedback_added: Default::default(),
            root_write_scope: Mutex::new(HashMap::new()),
            approval_mode_by_thread: Mutex::new(HashMap::new()),
        }
    }

    pub(crate) fn store(&self) -> Arc<RwLock<PermissionStore>> {
        Arc::clone(&self.store)
    }

    /// Capture one invocation's file access under its session's live write scope.
    pub(crate) fn directory_policy(
        &self,
        root: Option<&Path>,
        request: &ProviderRequest,
        amendment: Option<&crate::plan::PlanAuthoringScope>,
    ) -> Arc<DirectoryPolicy> {
        Arc::new(DirectoryPolicy {
            amendment: amendment.cloned(),
            access: request.access.clone(),
            root_write_scope: Some(self.root_write_scope(&request.harness_session_id)),
            workspace: request.workspace.clone().into(),
            session_id: request.harness_session_id.clone(),
            settings_root: root.map(Path::to_owned),
        })
    }

    /// Limit subsequent requests from the root's retained invocations.
    ///
    /// A child's policy is keyed by its own session, so a root's scope never reaches it.
    pub(crate) fn apply_write_scope(&self, session: &str, scope: WriteScope) {
        *self
            .root_write_scope(session)
            .write()
            .unwrap_or_else(std::sync::PoisonError::into_inner) = scope;
    }

    fn root_write_scope(&self, session: &str) -> Arc<RwLock<WriteScope>> {
        self.root_write_scope
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .entry(session.to_owned())
            .or_insert_with(|| Arc::new(RwLock::new(WriteScope::Full)))
            .clone()
    }

    /// Record the approval mode a thread's newly bound callbacks apply.
    pub(crate) fn record_approval_mode(
        &self,
        thread: &ThreadIdentity,
        mode: ApprovalMode,
    ) -> Result<()> {
        self.approval_modes()?.insert(thread.clone(), mode);
        Ok(())
    }

    /// Get the approval mode in use by callbacks for this thread.
    pub(crate) fn approval_mode(&self, thread: &ThreadIdentity) -> Result<Option<ApprovalMode>> {
        Ok(self.approval_modes()?.get(thread).copied())
    }

    fn approval_modes(&self) -> Result<MutexGuard<'_, HashMap<ThreadIdentity, ApprovalMode>>> {
        lock(&self.approval_mode_by_thread, "approval mode lock poisoned")
    }

    /// Apply a new approval mode to a thread's running callbacks and its pending requests.
    ///
    /// Allow settles pending tool requests whose saved policy still admits the decision. Deny
    /// rejects them, and Ask leaves them waiting for the user. Proposal reviews keep waiting.
    pub(crate) fn apply_approval_mode(
        &self,
        thread: &ThreadIdentity,
        mode: ApprovalMode,
    ) -> Result<()> {
        self.record_approval_mode(thread, mode)?;
        if mode == ApprovalMode::Ask {
            return Ok(());
        }
        // Registration, expiry, and manual decisions take the cancellation lock before
        // the pending registry. Take the locks in the same order after listing requests.
        let candidates: Vec<_> = self
            .pending()?
            .iter()
            .filter(|(_, pending)| pending.policy_recheck.is_some() && &pending.thread == thread)
            .map(|(id, pending)| (id.clone(), pending.callback_cancellation.clone()))
            .collect();
        let mut decided = Vec::new();
        let mut lock_error = None;
        for (id, cancellation) in candidates {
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
            let modes = self.approval_modes()?;
            if modes.get(thread) != Some(&mode) {
                break;
            }
            if let std::collections::btree_map::Entry::Occupied(entry) = self.pending()?.entry(id)
                && !entry.get().expired()
            {
                decided.push(entry.remove());
            }
        }
        if !decided.is_empty() {
            let store = self.store.clone();
            tokio::spawn(async move {
                for pending in decided {
                    settle_by_mode(pending, mode, &store);
                }
            });
        }
        lock_error.map_or(Ok(()), Err)
    }

    /// Configure future requests without extending any pending deadline.
    pub(crate) fn configure_timeout(&self, session_id: &str, timeout: InputTimeout) -> Result<()> {
        self.timeouts()?
            .insert(session_id.to_owned(), timeout.validate()?);
        Ok(())
    }

    /// Read the current settings for one session independently of active provider work.
    pub(crate) fn approval_timeout(&self, session_id: &str) -> Result<InputTimeout> {
        Ok(self
            .timeouts()?
            .get(session_id)
            .copied()
            .unwrap_or_default())
    }

    fn timeouts(&self) -> Result<MutexGuard<'_, BTreeMap<String, InputTimeout>>> {
        lock(&self.timeout_by_session, "approval timeout lock poisoned")
    }

    /// Consume one thread's automatic-rejection guidance when it sends the next prompt.
    pub(crate) fn take_timeout_feedback(
        &self,
        thread: &ThreadIdentity,
    ) -> Result<Option<ApprovalTimeoutFeedback>> {
        Ok(self.timeout_feedback()?.remove(thread))
    }

    /// Drop one thread's feedback for requests whose turns completed normally after expiring.
    ///
    /// The provider already received each expiry as a tool rejection inside that turn and
    /// answered it, so a follow-up prompt would only repeat the answer. Feedback for a turn that
    /// failed or was interrupted, or for a request that expired after its turn settled, remains.
    pub(crate) fn discard_settled_timeout_feedback(
        &self,
        thread: &ThreadIdentity,
        exchange: &Exchange,
    ) -> Result<()> {
        let mut feedback = self.timeout_feedback()?;
        if let Some(pending) = feedback.get_mut(thread) {
            pending.discard_settled_turns(exchange);
            if pending.is_empty() {
                feedback.remove(thread);
            }
        }
        Ok(())
    }

    fn timeout_feedback(
        &self,
    ) -> Result<MutexGuard<'_, HashMap<ThreadIdentity, ApprovalTimeoutFeedback>>> {
        self.timeout_feedback.lock().map_err(|_| {
            crate::error::HarnessError::Rejected("approval feedback lock poisoned".to_owned())
        })
    }

    /// Check whether one thread needs a follow-up prompt after denial.
    pub(crate) fn has_timeout_feedback(&self, thread: &ThreadIdentity) -> Result<bool> {
        Ok(self.timeout_feedback()?.contains_key(thread))
    }

    /// Evaluate file access and saved rules before resolving ordinary tool approval.
    pub(crate) async fn authorize(
        &self,
        approval_mode: ApprovalMode,
        request: PermissionRequest,
        directory_policy: Arc<DirectoryPolicy>,
        requester: ApprovalRequester<'_>,
    ) -> Result<ApprovalResolution> {
        if request.target_list.is_empty()
            || request.target_list.contains(&PermissionTarget::Unknown)
        {
            return Ok(ApprovalResolution::DenyPolicy);
        }
        let mut recheck = PolicyRecheck {
            requires_tui_test: runs_tui_test(&request),
            directory_policy,
            request,
        };
        recheck.require_tui_test()?;
        let evaluation = {
            let mut store = self.store.write().map_err(|_| store_poisoned())?;
            store.refresh()?;
            recheck.evaluate(&store)?
        };
        let automatic = decide_automatically(
            evaluation.decision,
            approval_mode,
            &recheck.request,
            &requester,
        )?;
        if let Some(resolution) = automatic {
            return Ok(resolution);
        }
        let targets = approval_targets(&evaluation, &recheck.directory_policy)?;
        let reason = recheck.request.reason.clone().unwrap_or_default();
        self.wait_for_approval(reason, targets, requester, Some(recheck))
            .await
    }

    /// Review one exact proposal without creating reusable permission grants.
    pub(crate) async fn review(
        &self,
        title: String,
        detail: String,
        event_sink: &HarnessEventSink,
    ) -> Result<ApprovalResolution> {
        let once = PermissionRuleScope::Once;
        let target = PermissionApprovalTarget {
            target_id: ApprovalTargetId::new("proposal")?,
            target: PermissionTarget::HostTool {
                name: "review_proposal".into(),
            },
            title,
            detail,
            commands: Vec::new(),
            choices: vec![
                once_choice("allow_once", "Approve update", allow(once))?,
                once_choice(
                    "deny_once",
                    "Reject update",
                    deny(once, "Permission denied")?,
                )?,
            ],
        };
        let requester = ApprovalRequester::managed(Some(event_sink));
        self.wait_for_approval(String::new(), vec![target], requester, None)
            .await
    }

    /// Await a decision under the current policy while the request remains active.
    async fn wait_for_approval(
        &self,
        reason: String,
        targets: Vec<PermissionApprovalTarget>,
        requester: ApprovalRequester<'_>,
        policy_recheck: Option<PolicyRecheck>,
    ) -> Result<ApprovalResolution> {
        let thread = requester
            .thread()
            .context("approval has no original thread")?;
        let timeout = self.approval_timeout(thread.session_id().as_str())?;
        let subject = policy_recheck
            .as_ref()
            .map_or(&PermissionSubject::Unattached, |recheck| {
                &recheck.request.subject
            });
        let request = PermissionApprovalRequest {
            // Native callbacks can reuse IDs. Give the pending host request its own identity.
            request_id: ApprovalRequestId::new(Uuid::new_v4().to_string())?,
            scope: requester.scope(subject)?,
            reason: (!reason.is_empty())
                .then(|| SanitizedMessage::new(reason))
                .transpose()?,
            targets,
            deadline: timeout.deadline(crate::clock::checked_now_ms()?)?,
        };
        let expires = tokio::time::Instant::now() + timeout.duration();
        let id = request.request_id.as_str().to_owned();
        let (response, mut receiver) = oneshot::channel();
        self.register(PendingApproval {
            request: request.clone(),
            thread,
            exchange_id: requester
                .event_sink
                .and_then(|sink| sink.scope().invocation())
                .map(|scope| scope.exchange_id.to_string()),
            policy_recheck,
            approval_source: requester.source,
            response,
            event_sink: requester.event_sink.cloned(),
            callback_cancellation: requester.cancellation.clone(),
        })?;
        let _registration = PendingApprovalGuard {
            registry: &self.pending_map,
            id: id.clone(),
        };
        if let Some(event_sink) = requester.event_sink {
            event_sink.send_host(HostEvent::PermissionApproval {
                approval_source: requester.source,
                event: PermissionApprovalEvent::Requested(request),
            })?;
        }
        let expiry = async {
            if timeout.amount == 0 {
                std::future::pending::<()>().await;
            }
            tokio::time::sleep_until(expires).await;
        };
        tokio::select! {
            result = &mut receiver => {
                return result.with_context(|| format!("approval request {id} was cancelled"));
            }
            () = expiry => {}
        }
        let expired = {
            let cancellation = requester.cancellation.as_deref();
            let _decision = ApprovalCancellation::lock(cancellation)?;
            if cancellation.is_some_and(ApprovalCancellation::is_cancelled) {
                return Ok(ApprovalResolution::Cancel);
            }
            self.take_expired(&id)?
        };
        let Some(pending) = expired else {
            // A manual resolver already owns the terminal decision and its persistence.
            return receiver
                .await
                .with_context(|| format!("approval request {id} was cancelled"));
        };
        pending.send_automatic(
            PermissionDecision::TimedOut,
            ApprovalDecisionSource::Timeout,
        )?;
        Ok(ApprovalResolution::TimedOut)
    }

    /// Accept a request unless its provider callback was cancelled first.
    fn register(&self, pending: PendingApproval) -> Result<()> {
        let cancellation = pending.callback_cancellation.clone();
        let _decision = ApprovalCancellation::lock_live(cancellation.as_deref())?;
        self.pending()?
            .insert(pending.request.request_id.as_str().to_owned(), pending);
        Ok(())
    }

    /// Remove an unanswered request and retain its rejection for the model's next prompt.
    fn take_expired(&self, id: &str) -> Result<Option<PendingApproval>> {
        let Some(pending) = self.pending()?.remove(id) else {
            return Ok(None);
        };
        let mut feedback = self.timeout_feedback()?;
        feedback
            .entry(pending.thread.clone())
            .or_default()
            .request_push(pending.request.clone());
        self.timeout_feedback_added.notify_one();
        Ok(Some(pending))
    }

    /// Resolve only requests issued by this session or one of its agents.
    pub(crate) fn resolve_for_session(
        &self,
        session: &str,
        approval_id: &str,
        answers: &[ApprovalAnswer],
    ) -> Result<()> {
        let (pending, selected, saved) = {
            let cancellation = self
                .pending()?
                .get(approval_id)
                .filter(|pending| pending.thread.session_id().as_str() == session)
                .map(|pending| pending.callback_cancellation.clone())
                .with_context(|| format!("approval request is no longer pending: {approval_id}"))?;
            let _decision = ApprovalCancellation::lock_live(cancellation.as_deref())?;
            let (pending, selected) = self.take_answered(approval_id, answers)?;
            let saved = pending
                .policy_recheck
                .as_ref()
                .map_or(Ok(()), |recheck| selected.save(recheck, &self.store));
            (pending, selected, saved)
        };
        if let Err(error) = saved {
            return Err(refuse_unsaved(pending, error));
        }
        // Queue the terminal event before the provider can resume and finish its turn.
        if let Some(sink) = &pending.event_sink {
            for grant in selected.grants {
                sink.send_host(HostEvent::DirectoryAccessGranted(DirectoryAccessGrant {
                    request_id: pending.request.request_id.clone(),
                    scope: pending.request.scope.clone(),
                    grant,
                }))?;
            }
        }
        if selected.resolution == ApprovalResolution::Cancel {
            pending.send_cancelled(None, ApprovalCancellationReason::UserCancelled)?;
        } else {
            pending.send_resolved(selected.targets)?;
        }
        // A committed decision stays committed even if the native requester disconnects.
        pending
            .response
            .send(selected.resolution)
            .map_err(|_| requester_gone(approval_id))
    }

    /// Take a live request once its answers match the choices it offered.
    fn take_answered(
        &self,
        approval_id: &str,
        answers: &[ApprovalAnswer],
    ) -> Result<(PendingApproval, SelectedChoices)> {
        let mut pending_map = self.pending()?;
        let std::collections::btree_map::Entry::Occupied(entry) =
            pending_map.entry(approval_id.to_owned())
        else {
            crate::error::bail!("approval request is no longer pending: {approval_id}");
        };
        crate::error::ensure!(
            !entry.get().expired(),
            "approval request timed out: {approval_id}"
        );
        let selected = SelectedChoices::read(&entry.get().request, answers)?;
        if entry.get().response.is_closed() {
            return Err(requester_gone(approval_id));
        }
        Ok((entry.remove(), selected))
    }

    /// List pending requests with their original thread and exact offered choices.
    pub(crate) fn pending_presentations(&self) -> Result<Vec<ApprovalRequestPresentation>> {
        Ok(self
            .pending()?
            .values()
            .map(|pending| ApprovalRequestPresentation {
                request: pending.request.clone(),
                approval_source: pending.approval_source,
                thread: pending.thread.clone(),
                exchange_id: pending.exchange_id.clone(),
            })
            .collect())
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
        Ok(self.pending()?.get(id).is_some_and(|pending| {
            pending.thread == thread
                && pending.exchange_id.as_deref() == exchange
                && pending.approval_source == approval_source
        }))
    }

    /// Read the exchange IDs needed by session admission without copying choices.
    pub(in crate::session) fn pending_exchange_ids(&self) -> Result<Vec<String>> {
        Ok(self
            .pending()?
            .values()
            .filter_map(|pending| pending.exchange_id.clone())
            .collect())
    }

    /// Cancel only approvals owned by the interrupted execution.
    pub(crate) fn cancel_thread(
        &self,
        thread: &ThreadIdentity,
        event_sink: Option<&HarnessEventSink>,
    ) -> Result<()> {
        self.take_timeout_feedback(thread)?;
        self.cancel_matching(event_sink, |pending| &pending.thread == thread)
    }

    /// Cancel pending requests for the disconnected provider callbacks.
    pub(crate) fn cancel_provider_approvals(
        &self,
        cancellation: &Arc<ApprovalCancellation>,
    ) -> Result<()> {
        self.cancel_matching(None, |pending| {
            pending
                .callback_cancellation
                .as_ref()
                .is_some_and(|callback| Arc::ptr_eq(callback, cancellation))
        })
    }

    /// Publish cancellation on each request's own stream and release every waiter on failure.
    fn cancel_matching(
        &self,
        event_sink: Option<&HarnessEventSink>,
        mut matches: impl FnMut(&PendingApproval) -> bool,
    ) -> Result<()> {
        let cancelled: Vec<_> = self
            .pending()?
            .extract_if(.., |_, pending| matches(pending))
            .collect();
        let mut first_error = None;
        for (_, pending) in cancelled {
            let sent =
                pending.send_cancelled(event_sink, ApprovalCancellationReason::TurnInterrupted);
            let _ = pending.response.send(ApprovalResolution::Cancel);
            if let Err(error) = sent {
                first_error.get_or_insert(error);
            }
        }
        first_error.map_or(Ok(()), Err)
    }

    fn pending(&self) -> Result<MutexGuard<'_, BTreeMap<String, PendingApproval>>> {
        lock(&self.pending_map, "approval registry lock poisoned")
    }
}

/// Decide a request that saved rules or the approval mode settle without the user.
fn decide_automatically(
    decision: document::PermissionDecision,
    mode: ApprovalMode,
    request: &PermissionRequest,
    requester: &ApprovalRequester<'_>,
) -> Result<Option<ApprovalResolution>> {
    let source = if decision == document::PermissionDecision::Ask {
        ApprovalDecisionSource::ApprovalMode
    } else {
        ApprovalDecisionSource::SavedPolicy
    };
    let resolution = match (decision, mode) {
        (document::PermissionDecision::Allow, _)
        | (document::PermissionDecision::Ask, ApprovalMode::Allow) => ApprovalResolution::AllowOnce,
        (document::PermissionDecision::Deny, _) => ApprovalResolution::DenyPolicy,
        (document::PermissionDecision::Ask, ApprovalMode::Deny) => ApprovalResolution::DenyMode,
        (document::PermissionDecision::Ask, ApprovalMode::Ask) => return Ok(None),
    };
    requester.record(request, automatic_decision(resolution)?, source)?;
    Ok(Some(resolution))
}

/// Settle a pending tool request by its thread's new approval mode.
fn settle_by_mode(pending: PendingApproval, mode: ApprovalMode, store: &RwLock<PermissionStore>) {
    let admitted = || {
        pending.policy_recheck.as_ref().is_some_and(|recheck| {
            store.write().is_ok_and(|mut store| {
                store
                    .validate_and_save_approval(
                        |store| recheck.admits(store),
                        &[],
                        || recheck.require_tui_test(),
                    )
                    .is_ok()
            })
        })
    };
    let (resolution, source) = match mode {
        ApprovalMode::Deny => (
            ApprovalResolution::DenyMode,
            ApprovalDecisionSource::ApprovalMode,
        ),
        _ if admitted() => (
            ApprovalResolution::AllowOnce,
            ApprovalDecisionSource::ApprovalMode,
        ),
        _ => (
            ApprovalResolution::DenyPolicy,
            ApprovalDecisionSource::SavedPolicy,
        ),
    };
    // The waiter answers the provider; the resolution event only records why.
    let _ = automatic_decision(resolution)
        .and_then(|decision| pending.send_automatic(decision, source));
    let _ = pending.response.send(resolution);
}

/// Report an approval that could not be saved, and answer a request that policy now denies.
fn refuse_unsaved(
    pending: PendingApproval,
    error: crate::error::HarnessError,
) -> crate::error::HarnessError {
    let published = if error.chain().any(|cause| cause.is::<PolicyDeniedError>()) {
        let published = automatic_decision(ApprovalResolution::DenyPolicy).and_then(|decision| {
            pending.send_automatic(decision, ApprovalDecisionSource::SavedPolicy)
        });
        let _ = pending.response.send(ApprovalResolution::DenyPolicy);
        published
    } else {
        let diagnostic = crate::session::provider::lifecycle_error::diagnostic(
            forge_provider_api::ProviderOperation::TurnStart,
            &error,
        );
        pending.send_cancelled(
            None,
            ApprovalCancellationReason::PersistenceFailed(diagnostic),
        )
    };
    published.err().unwrap_or(error)
}

/// Explain a decision made without the user.
fn automatic_decision(resolution: ApprovalResolution) -> Result<PermissionDecision> {
    let once = PermissionRuleScope::Once;
    match resolution {
        ApprovalResolution::AllowOnce => Ok(allow(once)),
        ApprovalResolution::DenyMode => deny(
            once,
            "The approval mode denies requests that need confirmation.",
        ),
        _ => deny(once, POLICY_DENIAL),
    }
}

/// Give every target of a request the same decision.
fn decide_all(
    targets: impl IntoIterator<Item = ApprovalTargetId>,
    decision: &PermissionDecision,
    source: ApprovalDecisionSource,
) -> Vec<ResolvedPermissionTarget> {
    targets
        .into_iter()
        .map(|target_id| ResolvedPermissionTarget {
            target_id,
            decision: decision.clone(),
            source,
            rules: Vec::new(),
            directory_grants: Vec::new(),
        })
        .collect()
}

/// Publish the decision for each target on the requester's stream, when it has one.
fn send_resolved(
    sink: Option<&HarnessEventSink>,
    approval_source: ApprovalSource,
    request_id: ApprovalRequestId,
    scope: ApprovalScope,
    targets: Vec<ResolvedPermissionTarget>,
) -> Result<()> {
    let Some(sink) = sink else {
        return Ok(());
    };
    sink.send_host(HostEvent::PermissionApproval {
        approval_source,
        event: PermissionApprovalEvent::Resolved(PermissionApprovalResolution {
            request_id,
            scope,
            targets,
            resolved_at_ms: crate::clock::checked_now_ms()?,
        }),
    })?;
    Ok(())
}

fn lock<'a, T>(mutex: &'a Mutex<T>, poisoned: &'static str) -> Result<MutexGuard<'a, T>> {
    mutex
        .lock()
        .map_err(|_| crate::error::HarnessError::Poisoned(poisoned))
}

fn store_poisoned() -> crate::error::HarnessError {
    crate::error::HarnessError::Poisoned("permission store lock poisoned")
}

fn requester_gone(approval_id: &str) -> crate::error::HarnessError {
    crate::error::HarnessError::Rejected(format!(
        "provider no longer waits for approval {approval_id}"
    ))
}

/// Check whether any command in the request launches tui-test.
fn runs_tui_test(request: &PermissionRequest) -> bool {
    request.target_list.iter().any(|target| {
        let PermissionTarget::Command { command, shell } = target else {
            return false;
        };
        normalize_command_in(command, shell.unwrap_or_default())
            .invocation_list
            .iter()
            .any(invokes_tui_test)
    })
}

pub(crate) fn protected_target(request: &PermissionRequest, store: &PermissionStore) -> bool {
    request.target_list.iter().any(|target| match target {
        PermissionTarget::Write { path } => store.protects(Path::new(path)),
        PermissionTarget::Command { command, shell } => {
            store.protects_command_in(command, shell.unwrap_or_default())
        }
        _ => false,
    })
}

#[cfg(test)]
mod tests;
