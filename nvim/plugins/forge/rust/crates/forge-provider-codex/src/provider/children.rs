//! Correlate Codex V2 child streams with explicit native delegation links.

use super::session::{CodexBinding, resolve_native_model};
use super::turn::{NativeTurnAddress, NoticeParameters};
use crate::events::decode::{NativeAddress, NativeAgentLifecycle};
use crate::events::normalization::CodexNormalization;
use crate::events::normalization::{invalid_event_warning, protocol_error};
use crate::transport::protocol::NativeMessage;
use forge_provider_api::agent::AgentProfile;
use forge_provider_api::{
    AdapterActivity, AgentDescription, AgentEvent, AgentId, AgentInteraction, InvocationScope,
    ProviderError, ProviderOperation, SanitizedMessage, TurnAddress, TurnResult,
};
use forge_provider_runtime::agent::AgentPublisher;
use forge_provider_runtime::error::now_ms;
use serde::Deserialize;
use std::collections::{HashMap, HashSet, VecDeque};
use tokio::sync::{Mutex, mpsc, oneshot};

/// Keep the child's normalization and approvals separate from the root's item namespace.
pub(super) struct Child {
    pub(super) agent: AgentPublisher,
    pub(super) normalization: Mutex<CodexNormalization>,
    id: AgentId,
    turn: String,
}

/// Own only the descendants admitted for one native root invocation.
#[derive(Default)]
pub(super) struct Children {
    pub(super) threads: ChildThreads,
    role_reads: RoleReads,
    links: HashMap<String, Link>,
    running: HashMap<String, Child>,
    early: HashMap<String, Vec<NativeMessage>>,
    completed: HashSet<(String, String)>,
    interactions: HashSet<(String, String, String)>,
}

/// Retain verified native child identities and completed lookup attempts on this connection.
#[derive(Default)]
pub(super) struct ChildThreads {
    parents: HashMap<String, String>,
    roles: HashMap<String, StartedThread>,
    requested: HashSet<String>,
}

impl Children {
    /// Keep only metadata whose parent edge belonged to this binding.
    pub(super) fn into_threads(mut self) -> ChildThreads {
        self.threads
            .roles
            .retain(|id, role| self.threads.parents.get(id) == Some(&role.parent_thread_id));
        self.threads
    }

    /// Keep the native role name separate from nicknames and display paths.
    pub(super) async fn thread_started(
        &mut self,
        message: &NativeMessage,
        root: &str,
    ) -> Result<(), ProviderError> {
        let Ok(Started { thread }) = Started::deserialize(&message.params) else {
            return Ok(());
        };
        if (thread.parent_thread_id != root
            && !self.threads.parents.contains_key(&thread.parent_thread_id))
            || self
                .threads
                .parents
                .get(&thread.id)
                .is_some_and(|parent| *parent != thread.parent_thread_id)
        {
            return Ok(());
        }
        if let Some(child) = self.running.get_mut(&thread.id)
            && thread.agent_role.is_some()
        {
            self.role_reads.pending.remove(&thread.id);
            child
                .agent
                .resolve_profile(thread.agent_role.clone())
                .await?;
        }
        self.threads.remember(thread);
        Ok(())
    }

    /// Collect metadata without waiting for it before other native notifications.
    pub(super) async fn role_reply(&mut self) -> RoleReply {
        self.role_reads
            .replies
            .recv()
            .await
            .expect("the turn owns a sender")
    }

    /// Apply a reply only while its original child execution is active.
    pub(super) async fn apply_role_reply(&mut self, reply: RoleReply) -> Result<(), ProviderError> {
        if self.role_reads.pending.remove(&reply.thread).is_none() {
            return Ok(());
        }
        let Some(child) = self.running.get_mut(&reply.thread) else {
            return Ok(());
        };
        let role = reply.metadata.and_then(|metadata| {
            let role = metadata.agent_role.clone();
            self.threads.remember(metadata);
            role
        });
        child.agent.resolve_profile(role).await
    }

    /// Retire enrichment requests when the invocation stops.
    pub(super) fn stop_role_reads(&mut self) {
        self.role_reads.stopped = true;
        self.role_reads.pending.clear();
    }

    /// Reject callbacks from unknown, stale or completed turns even on a known thread.
    pub(super) fn caller(&self, thread: &str, turn: &str) -> Option<&Child> {
        self.running.get(thread).filter(|child| child.turn == turn)
    }

    /// An event from another turn cannot update this child's transcript or Stop target.
    pub(super) fn mismatched_turn(&self, thread: &str, turn: &str) -> bool {
        self.running
            .get(thread)
            .is_some_and(|child| child.turn != turn)
    }

    /// Wait for an actual terminal on each admitted native execution.
    pub(super) fn settled(&self) -> bool {
        self.running.is_empty() && self.links.values().all(|link| !link.awaiting_start)
    }

    /// Report buffered activity that never received a matching launch.
    pub(super) fn unlinked(&self) -> bool {
        !self.early.is_empty()
    }

    /// Publish interactions of the addressed sender on the root turn's commentary.
    pub(super) fn interactions(
        &mut self,
        root: &NativeTurnAddress,
        parent: &TurnAddress,
        params: &NoticeParameters<'_>,
        address: &NativeAddress<'_>,
        message: &NativeMessage,
    ) -> Vec<AdapterActivity> {
        let (Some(sender), Some(turn), Some(item)) =
            (params.thread_id, params.turn_id(), address.item_identity())
        else {
            return Vec::new();
        };
        if sender == root.thread_id {
            if turn != root.turn_id.as_str() {
                return Vec::new();
            }
        } else if self.caller(sender, turn).is_none() {
            return Vec::new();
        }
        let mut events = Vec::new();
        for interaction in crate::events::decode::agent_interactions(message, sender, address) {
            let target = interaction.target;
            if target.trim().is_empty()
                || target == sender
                || !self
                    .interactions
                    .insert((sender.to_owned(), item.clone(), target.clone()))
            {
                continue;
            }
            let target_label = interaction
                .label
                .or_else(|| self.agent_label(root, &target));
            let name = target_label
                .as_deref()
                .map(|label| label.strip_prefix("/root/").unwrap_or(label))
                .unwrap_or("a subagent");
            let role = self
                .threads
                .roles
                .get(&target)
                .filter(|role| self.threads.parents.get(&target) == Some(&role.parent_thread_id))
                .and_then(|role| role.agent_role.as_deref())
                .filter(|role| *role != name);
            let summary = match role {
                Some(role) => format!("Interacted with {name} · {role}"),
                None => format!("Interacted with {name}"),
            };
            let agent_id = self
                .running
                .get(&target)
                .map(|child| child.id.clone())
                .or_else(|| AgentId::new(target).ok());
            let Some(agent_id) = agent_id else {
                continue;
            };
            events.push(AdapterActivity::Agent {
                agent_id,
                event: AgentEvent::Interaction(AgentInteraction {
                    thread_id: parent.thread_id.clone(),
                    turn_id: parent.turn_id.clone(),
                    summary: SanitizedMessage::new(summary).expect("heading has a static prefix"),
                    detail: interaction.detail,
                }),
            });
        }
        events
    }

    fn agent_label(&self, root: &NativeTurnAddress, thread: &str) -> Option<String> {
        if thread == root.thread_id {
            return Some("Main".to_owned());
        }
        self.links
            .get(thread)
            .and_then(|link| link.path.clone())
            .or_else(|| {
                self.threads
                    .roles
                    .get(thread)
                    .filter(|role| self.threads.parents.get(thread) == Some(&role.parent_thread_id))
                    .and_then(|role| role.agent_role.clone())
            })
    }

    /// Establish an edge only from the addressed parent turn. Replay early notifications
    /// in their original order, never pending tool requests.
    pub(super) fn link(
        &mut self,
        rpc: &crate::transport::rpc::NativeRpc,
        root: &NativeTurnAddress,
        scope: &InvocationScope,
        params: &NoticeParameters<'_>,
        events: &mut Vec<NativeAgentLifecycle>,
        queued: &mut VecDeque<NativeMessage>,
        warnings: &mut Vec<&'static str>,
    ) {
        let (Some(sender), Some(turn)) = (params.thread_id, params.turn_id()) else {
            events.clear();
            return;
        };
        let (parent, parent_agent) = if sender == root.thread_id && turn == root.turn_id.as_str() {
            (scope.clone(), None)
        } else if let Some(child) = self.caller(sender, turn) {
            (child.agent.address().scope.clone(), Some(child.id.clone()))
        } else {
            events.clear();
            return;
        };
        // Stop must see the same accepted links as callback routing.
        events.retain_mut(|event| {
            let Some(thread) = event.provider_thread_id.as_deref() else {
                return true;
            };
            let interaction = matches!(
                event.status,
                crate::events::decode::NativeAgentStatus::Interacted
            );
            if !interaction
                && !event.starts_child
                && !event.tool.is_some_and(|tool| tool.resumes_child())
            {
                return true;
            }
            // Codex reports the recipient of a message, including Main or a sibling.
            // Only a known child can resume work through an interaction.
            if interaction && self.threads.parents.get(thread).map(String::as_str) != Some(sender) {
                return false;
            }
            let reason = if event.parent_thread_id.as_deref() != Some(sender) {
                Some(
                    "Codex child link skipped because the reported parent differs from the sender.",
                )
            } else if thread.trim().is_empty() {
                Some("Codex child link skipped because the target thread ID is empty.")
            } else if thread == root.thread_id {
                Some("Codex child link skipped because the target is Main.")
            } else if thread == sender {
                Some("Codex child link skipped because the target is the sender.")
            } else if self
                .links
                .get(thread)
                .is_some_and(|link| link.parent != parent)
                || self
                    .threads
                    .parents
                    .get(thread)
                    .is_some_and(|owner| owner != sender)
            {
                Some("Codex child link skipped because the thread already has a different parent.")
            } else {
                None
            };
            if let Some(reason) = reason {
                warnings.push(reason);
                return false;
            }
            if !rpc.bind_child(sender, thread) {
                warnings.push("Codex child link skipped because another binding owns the thread.");
                return false;
            }
            if interaction {
                if self.running.contains_key(thread) || self.early.contains_key(thread) {
                    event.starts_child = true;
                    event.status = crate::events::decode::NativeAgentStatus::Active;
                }
            } else if event.starts_child {
                self.threads
                    .parents
                    .insert(thread.to_owned(), sender.to_owned());
            }
            let link = self.links.entry(thread.to_owned()).or_insert_with(|| Link {
                sender: sender.to_owned(),
                effort: None,
                parent: parent.clone(),
                parent_agent: parent_agent.clone(),
                task: None,
                path: None,
                model: None,
                awaiting_start: !interaction,
            });
            if event.tool.is_some_and(|tool| tool.resumes_child())
                && event.status.is_active()
                && !self.running.contains_key(thread)
            {
                link.awaiting_start = true;
            }
            if let Some(task) = &event.task {
                link.task = Some(task.clone());
            }
            if let Some(path) = &event.path {
                link.path = Some(path.clone());
            }
            // Use one resolved V2 creation observation. A requested model on a collaboration
            // call or fields from a previous execution cannot confirm the selected role.
            if event.tool.is_none() && (event.model.is_some() || event.effort.is_some()) {
                link.model.clone_from(&event.model);
                link.effort.clone_from(&event.effort);
            }
            if let Some(early) = self.early.remove(thread) {
                for message in early.into_iter().rev() {
                    queued.push_front(message);
                }
            }
            true
        });
    }

    /// Fill a missing reply before collection. Live traffic and Stop take precedence
    /// over inspection, so a slow read cannot hold back a callback or parent completion.
    pub(super) async fn recover_reply(
        &self,
        session: &CodexBinding,
        thread: &str,
        message: &NativeMessage,
        queued: &mut VecDeque<NativeMessage>,
        cancel: &mut tokio::sync::mpsc::UnboundedReceiver<()>,
    ) -> Result<bool, ProviderError> {
        let Ok(params) = NativeAddress::deserialize(&message.params) else {
            return Ok(false);
        };
        let Some(turn) = params.nested else {
            return Ok(false);
        };
        let Some(child) = turn.id.text().and_then(|id| self.caller(thread, id)) else {
            return Ok(false);
        };
        let Some(started) = self.threads.roles.get(thread) else {
            return Ok(false);
        };
        let address = child.agent.address();
        if turn.status.text() != Some("completed")
            || started.ephemeral != Some(false)
            || self
                .links
                .get(thread)
                .is_none_or(|link| link.sender != started.parent_thread_id)
            || !crate::events::normalization::needs_child_reply(&*child.normalization.lock().await, address)
        {
            return Ok(false);
        }
        let rpc = session.rpc.lock().await;
        let Ok(request) = rpc
            .send_request(
                "thread/read",
                crate::transport::requests::ReadThread {
                    thread_id: thread,
                    include_turns: true,
                },
            )
            .await
        else {
            drop(rpc);
            child
                .agent
                .writer()
                .send_wait(invalid_event_warning(
                    address,
                    "Codex could not request the child's saved reply via thread/read.",
                ))
                .await?;
            return Ok(false);
        };
        let history = tokio::select! {
            biased;
            signal = cancel.recv() => return Ok(signal.is_some()),
            result = request.wait::<History>(ProviderOperation::Inspect) => result,
            live = rpc.receive() => {
                queued.push_back(live?);
                return Ok(false);
            }
        };
        drop(rpc);
        let missing = match history {
            Ok(Ok(history)) => match history.reply(started, &child.turn) {
                Some((id, text)) => {
                    let events = crate::events::normalization::recover_child_reply(
                        &mut *child.normalization.lock().await, address, id, &text,
                    );
                    if !events.is_empty() {
                        for event in events {
                            child.agent.writer().send_wait(event).await?;
                        }
                        return Ok(false);
                    }
                    "Codex child history had an empty or conflicting final reply. Kept the live transcript."
                }
                None => {
                    "Codex child history had no unique final answer matching the linked thread and turn."
                }
            },
            Ok(Err(_)) => "Codex thread/read returned malformed child history.",
            Err(_) => "Codex thread/read failed while recovering the child's saved reply.",
        };
        child
            .agent
            .writer()
            .send_wait(invalid_event_warning(address, missing))
            .await?;
        Ok(false)
    }

    /// Route a child notification through a fresh normalizer for each execution.
    pub(super) async fn route_event(
        &mut self,
        session: &CodexBinding,
        thread: &str,
        message: &NativeMessage,
    ) -> Result<(), ProviderError> {
        let params = NoticeParameters::deserialize(&message.params).map_err(|source| {
            protocol_error("Codex child event has an invalid thread or turn address")
                .with_source(source)
        })?;
        let turn = params.turn_id();
        let started = message.method == "turn/started";
        if !self.links.contains_key(thread) {
            if started || self.early.contains_key(thread) {
                self.early
                    .entry(thread.to_owned())
                    .or_default()
                    .push(message.clone());
            }
            return Ok(());
        }
        if let Some(turn) = turn
            && self
                .completed
                .contains(&(thread.to_owned(), turn.to_owned()))
        {
            return Ok(());
        }
        if started {
            let turn = turn
                .filter(|id| !id.is_empty())
                .ok_or_else(|| protocol_error("Codex child turn/started omitted its turn ID"))?;
            if !self.running.contains_key(thread) {
                let link = self.links.get_mut(thread).ok_or_else(|| {
                    protocol_error("Codex child turn/started has no delegation link")
                })?;
                let role = self
                    .threads
                    .roles
                    .get(thread)
                    .filter(|started| started.parent_thread_id == link.sender)
                    .and_then(|started| started.agent_role.clone());
                let role = if role.is_none()
                    && !self.role_reads.stopped
                    && self.threads.requested.insert(thread.to_owned())
                {
                    self.role_reads.start(session, thread, &link.sender);
                    AgentProfile::Pending
                } else {
                    AgentProfile::from(role)
                };
                let child = Child::start(session, link, thread, turn, role).await?;
                link.awaiting_start = false;
                self.running.insert(thread.to_owned(), child);
            }
        }
        let Some(child) = self.running.get(thread) else {
            return Ok(());
        };
        let result = child.decode_event(session, message).await?;
        if let Some(result) = result {
            let child = self.running.remove(thread).ok_or_else(|| {
                protocol_error("Codex completed child has no active turn to collect")
            })?;
            self.role_reads.pending.remove(thread);
            self.completed.insert((thread.to_owned(), child.turn));
            child.agent.collected(result, now_ms()).await?;
            if let Some(link) = self.links.get_mut(thread)
                && (link.model.is_some() || link.effort.is_some())
            {
                let model = link.model.take();
                let effort = link.effort.take();
                if let Some(started) = self.threads.roles.get(thread)
                    && started.parent_thread_id == link.sender
                    && let Some(role) = &started.agent_role
                {
                    session.resources.lock().await.record_role(
                        role,
                        model.as_deref(),
                        effort.as_deref(),
                    );
                }
            }
        }
        Ok(())
    }
}

impl ChildThreads {
    /// Merge observations for a thread only when they report the same parent.
    fn remember(&mut self, mut thread: StartedThread) {
        if let Some(previous) = self.roles.get_mut(&thread.id)
            && previous.parent_thread_id == thread.parent_thread_id
        {
            thread.ephemeral = thread.ephemeral.or(previous.ephemeral);
            thread.agent_role = thread.agent_role.or_else(|| previous.agent_role.take());
        }
        self.roles.insert(thread.id.clone(), thread);
    }
}

struct RoleReads {
    pending: HashMap<String, oneshot::Sender<()>>,
    reply_sender: mpsc::UnboundedSender<RoleReply>,
    replies: mpsc::UnboundedReceiver<RoleReply>,
    stopped: bool,
}

impl Default for RoleReads {
    fn default() -> Self {
        let (reply_sender, replies) = mpsc::unbounded_channel();
        Self {
            pending: HashMap::new(),
            reply_sender,
            replies,
            stopped: false,
        }
    }
}

impl RoleReads {
    /// Dispatch a metadata-only request without occupying the notification reader.
    fn start(&mut self, session: &CodexBinding, thread: &str, parent: &str) {
        let (retire, retired) = oneshot::channel();
        self.pending.insert(thread.to_owned(), retire);
        let rpc = session.rpc.clone();
        let thread = thread.to_owned();
        let parent = parent.to_owned();
        let replies = self.reply_sender.clone();
        tokio::spawn(async move {
            let metadata = read_role(rpc, &thread, &parent, retired).await;
            let _ = replies.send(RoleReply { thread, metadata });
        });
    }
}

pub(super) struct RoleReply {
    thread: String,
    metadata: Option<StartedThread>,
}

async fn read_role(
    rpc: crate::transport::rpc::RpcHandle,
    thread: &str,
    parent: &str,
    mut retired: oneshot::Receiver<()>,
) -> Option<StartedThread> {
    let rpc = rpc.lock().await;
    if matches!(
        retired.try_recv(),
        Err(oneshot::error::TryRecvError::Closed)
    ) {
        return None;
    }
    let request = rpc
        .send_request(
            "thread/read",
            crate::transport::requests::ReadThread {
                thread_id: thread,
                include_turns: false,
            },
        )
        .await
        .ok()?;
    let reply = tokio::select! {
        biased;
        _ = &mut retired => return None,
        result = request.wait::<Started>(ProviderOperation::Inspect) => result,
    };
    let Started { thread: metadata } = reply.ok()?.ok()?;
    (metadata.id == thread && metadata.parent_thread_id == parent).then_some(metadata)
}

#[derive(Deserialize)]
struct Started {
    thread: StartedThread,
}

#[derive(Deserialize)]
#[serde(rename_all = "camelCase")]
struct StartedThread {
    id: String,
    parent_thread_id: String,
    agent_role: Option<String>,
    ephemeral: Option<bool>,
}

#[derive(Deserialize)]
struct History {
    thread: SavedThread,
}

impl History {
    /// Require exactly one completed turn and one explicit final answer in that turn.
    fn reply(self, started: &StartedThread, turn: &str) -> Option<(String, String)> {
        let thread = self.thread;
        if thread.id != started.id
            || thread.parent_thread_id != started.parent_thread_id
            || thread.ephemeral
        {
            return None;
        }
        let mut turns = thread
            .turns
            .into_iter()
            .filter(|candidate| candidate.id == turn);
        let saved = turns.next()?;
        if turns.next().is_some() || saved.status != "completed" {
            return None;
        }
        let mut replies = saved.items.iter().filter_map(|item| match item {
            SavedItem::AgentMessage {
                id,
                phase: Some(phase),
                text,
            } if phase == "final_answer" => Some((id, text)),
            _ => None,
        });
        let (id, text) = replies.next()?;
        if replies.next().is_some()
            || saved.items.iter().any(|item| {
                matches!(item, SavedItem::AgentMessage { id: other, phase, .. }
                if other == id && phase.as_deref() != Some("final_answer"))
            })
        {
            return None;
        }
        Some((id.clone(), text.clone()))
    }
}

#[derive(Deserialize)]
#[serde(rename_all = "camelCase")]
struct SavedThread {
    id: String,
    parent_thread_id: String,
    ephemeral: bool,
    turns: Vec<SavedTurn>,
}

#[derive(Deserialize)]
struct SavedTurn {
    id: String,
    status: String,
    items: Vec<SavedItem>,
}

#[derive(Deserialize)]
#[serde(tag = "type", rename_all = "camelCase")]
enum SavedItem {
    AgentMessage {
        id: String,
        phase: Option<String>,
        text: String,
    },
    #[serde(other)]
    Other,
}

struct Link {
    sender: String,
    effort: Option<String>,
    parent: InvocationScope,
    parent_agent: Option<AgentId>,
    task: Option<String>,
    path: Option<String>,
    model: Option<String>,
    awaiting_start: bool,
}

impl Child {
    /// Register one execution before admitting any child item or callback.
    async fn start(
        session: &CodexBinding,
        link: &Link,
        thread: &str,
        turn: &str,
        role: AgentProfile,
    ) -> Result<Self, ProviderError> {
        let id = AgentId::new(uuid::Uuid::new_v4().to_string()).map_err(|source| {
            protocol_error("Codex could not assign a local identity to the child")
                .with_source(source)
        })?;
        let agent = AgentPublisher::start(
            &session.sink,
            &link.parent,
            id.clone(),
            AgentDescription {
                model: link.model.clone(),
                reasoning_effort: link.effort.clone(),
                parent_agent_id: link.parent_agent.clone(),
                delegation: None,
                thread_id: None,
                definition: role,
                nickname: link.path.clone(),
                task: link.task.clone(),
            },
            now_ms(),
        )
        .await?;
        let mut normalization = CodexNormalization::default();
        normalization.admit_turn(thread, turn, &agent.address().scope)?;
        if let Some(model) =
            resolve_native_model(link.model.as_deref(), ProviderOperation::TurnStart)?
            && let Some(activity) = normalization.resolve_model(agent.address(), model)
        {
            agent.writer().send_wait(activity).await?;
        }
        Ok(Self {
            agent,
            id,
            turn: turn.to_owned(),
            normalization: Mutex::new(normalization),
        })
    }

    /// Forward only this run's items, usage and terminal evidence to its own writer.
    async fn decode_event(
        &self,
        session: &CodexBinding,
        message: &NativeMessage,
    ) -> Result<Option<TurnResult>, ProviderError> {
        let address = self.agent.address();
        let mut normalization = self.normalization.lock().await;
        let params = NativeAddress::deserialize(&message.params).map_err(|source| {
            protocol_error("Codex child event has an invalid native address").with_source(source)
        })?;
        if normalization.terminal_evidence(address).is_none() && message.method.starts_with("item/")
        {
            normalization.validate_callback(&params, &address.scope)?;
        }
        let events = normalization
            .normalize_retained(message, &session.workspace)
            .map_err(crate::events::normalization::decode_failure)?;
        for event in events.into_iter().flatten() {
            self.agent.writer().send_wait(event).await?;
        }
        let Some((outcome, completed)) = normalization.terminal_evidence(address) else {
            return Ok(None);
        };
        if normalization.has_unresolved_commands(address) {
            return Err(protocol_error(
                "Codex child completed with unresolved command sessions",
            ));
        }
        if normalization.pending_commands(address) {
            return Ok(None);
        }
        TurnResult::new(
            outcome,
            completed,
            None,
            Vec::new(),
            normalization.final_usage(address),
            None,
        )
        .map(Some)
        .map_err(|error| {
            protocol_error("Codex child completion has invalid terminal or usage evidence")
                .with_source(error)
        })
    }
}
