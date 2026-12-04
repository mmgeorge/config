use super::decode::*;
use anyhow::Result;
use forge_provider_api::agent::{
    AgentActiveState, AgentDelegation, AgentDescription, AgentEvent, AgentLifecycleEvent,
};
use forge_provider_api::compaction::CompactionResult;

use forge_provider_api::*;
use serde_json::Value;
use std::collections::{HashMap, hash_map::Entry};

/// Classify terminal status once for transcript and retained native execution.
pub(super) fn terminal_outcome(
    turn: &Value,
) -> std::result::Result<forge_provider_api::turn::TurnOutcome, ProviderError> {
    use forge_provider_api::turn::{TurnCompletionReason, TurnOutcome};
    match turn.get("status").and_then(Value::as_str) {
        Some("completed") => Ok(TurnOutcome::Completed {
            stop_reason: TurnCompletionReason::Normal,
        }),
        Some("interrupted" | "cancelled") => Ok(TurnOutcome::Interrupted),
        Some("failed") => Ok(TurnOutcome::Failed {
            error: ProviderFailure::new(
                ProviderOperation::TurnStart,
                turn.get("error")
                    .map_or(ProviderFailureKind::Unknown, super::retry::failure_kind),
            )
            .at_phase(ProviderPhase::Observation, FailureDisposition::Uncertain),
            retry: forge_provider_api::turn::RetryDecision::NotAllowed,
        }),
        Some(_) | None => Err(protocol_error()),
    }
}

/// Validate every supplied spelling of one native error identity before resolving ownership.
fn error_identity(
    params: &Value,
    paths: &[&str],
) -> std::result::Result<Option<String>, ProviderError> {
    let mut identity = None;
    for path in paths {
        match params.pointer(path) {
            None | Some(Value::Null) => {}
            Some(Value::String(value)) if !value.trim().is_empty() => {
                if identity.as_ref().is_some_and(|retained| retained != value) {
                    return Err(protocol_error());
                }
                identity = Some(value.clone());
            }
            Some(
                Value::String(_)
                | Value::Bool(_)
                | Value::Number(_)
                | Value::Array(_)
                | Value::Object(_),
            ) => return Err(protocol_error()),
        }
    }
    Ok(identity)
}

fn protocol_error() -> ProviderError {
    ProviderError::Failure(ProviderFailure::new(
        ProviderOperation::TurnStart,
        ProviderFailureKind::Protocol,
    ))
}

/// Collect decoded activity before ordered delivery to the retained host owner.
#[derive(Default)]
pub(super) struct CodexOutput {
    pub(super) event: Vec<AdapterActivity>,
}

/// Map native protocol identities to normalized host objects under exact retained owners.
#[derive(Default)]
pub struct CodexNormalization {
    pub(super) instructions: crate::instructions::InstructionTracker,
    scope: Option<EventScope>,
    threads: HashMap<String, ThreadId>,
    turns: HashMap<(String, String), TurnAddress>,
    items: HashMap<(TurnId, String, ItemPart), NativeItem>,
    pending_child: HashMap<String, Vec<Value>>,
    observed_starts: Vec<(TurnAddress, String, String, i64)>,
    /// Native `(thread, turn)` cycles that carried a host session operation, such as
    /// manual compaction. They own no host invocation, so late notifications for them
    /// contribute only thread-level facts.
    operation_turns: std::collections::HashSet<(String, String)>,
    terminal: HashMap<TurnId, (forge_provider_api::turn::TurnOutcome, i64)>,
    usage: HashMap<TurnId, Vec<TurnUsageReport>>,
    /// Native thread → the turn that owns its latest cumulative usage key. Codex
    /// repeats the previous call's `last` breakdown with an unchanged cumulative
    /// total when a later turn ends before any model call completes.
    thread_usage: HashMap<String, (TurnId, String)>,
    models: HashMap<TurnId, ModelId>,
    unresolved_sessions: std::collections::HashSet<TurnId>,
    agents: HashMap<String, forge_provider_api::AgentId>,
    pending_agents: HashMap<(TurnId, String), forge_provider_api::AgentId>,
    delegations: HashMap<String, AgentDelegation>,
    /// Host answers that refused approvals, by host turn and native item. Codex reports an
    /// item as declined whether the host denied or cancelled its approval, and its decline
    /// reply has no reason field, so the declined item reports the answer retained here.
    approval_refusals: HashMap<(TurnId, String), ApprovalRefusal>,
    /// Agent messages a delivered steer ended. Codex drops such a draft from its conversation
    /// and may still send a fragment it had queued, which is ignored.
    abandoned_drafts: std::collections::HashSet<(TurnId, String, ItemPart)>,
    pub replay_sensitive: bool,
}

/// Name how the host answered an approval that it did not allow.
#[derive(Clone, Debug)]
pub(super) enum ApprovalRefusal {
    /// The user, a saved rule, or a Harness policy denied the request for this reason.
    Denied { reason: SanitizedMessage },
    /// The stop of the turn ended the approval before anyone decided it, so the abandoned
    /// item was interrupted, not denied.
    Cancelled,
}

#[derive(Clone, Copy, Debug, Eq, Hash, PartialEq)]
enum ItemPart {
    Message,
    Summary(u64),
    Reasoning(u64),
    Tool,
}

/// Retain a positively established background item's immutable host owner for native collection.
pub(super) struct BackgroundItemAddress {
    turn: TurnAddress,
    item_id: ItemId,
}

/// Preserve positive native unified-exec ownership separately from independent lifetime proof.
#[derive(Clone, Debug, Eq, PartialEq)]
enum NativeItemLifetime {
    Foreground,
    UnifiedExec { process_id: String },
    Background,
    NativeExited,
    UnobservableProcess,
}

/// Retain exact callback routing without substituting the active root for a native child.
pub(super) enum NativeCallbackOwner {
    Root,
    ObservedChild(TurnAddress),
}

struct NativeItem {
    id: ItemId,
    kind: NativeItemKind,
    text: String,
    completed: Option<String>,
    lifetime: NativeItemLifetime,
    descriptor: Option<forge_provider_api::tool::ToolDescriptor>,
    changes: ProviderChangeSet,
}

/// Retain the start identity needed to validate later observations.
#[derive(Clone, Copy)]
enum NativeItemKind {
    UserMessage,
    AgentMessage(MessageClassification),
    Reasoning,
    Tool(NativeToolKind),
}

impl NativeItem {
    /// Report whether Forge closed this tool itself, at turn end or background
    /// teardown, rather than from a native terminal snapshot. Native completions
    /// record their non-empty JSON signature; `finish_tool` records an empty one.
    fn completion_synthesized(&self) -> bool {
        self.completed.as_deref() == Some("") && matches!(self.kind, NativeItemKind::Tool(_))
    }
}

impl CodexNormalization {
    /// Bind the next admitted operation without reassigning retained native objects.
    pub fn bind(&mut self, scope: Option<impl Into<EventScope>>) {
        self.scope = scope.map(Into::into);
        self.replay_sensitive = false;
    }

    /// Register a positively established native conversation with its independent host owner.
    pub(super) fn admit_thread(
        &mut self,
        native: &str,
        owner: &ThreadId,
    ) -> std::result::Result<(), ProviderError> {
        if native.trim().is_empty() || self.threads.get(native).is_some_and(|old| old != owner) {
            return Err(protocol_error());
        }
        self.threads.insert(native.to_owned(), owner.clone());
        Ok(())
    }

    /// Allocate one host turn identity for the acknowledged native response cycle.
    pub(super) fn admit_turn(
        &mut self,
        thread: &str,
        native_turn: &str,
        scope: &InvocationScope,
    ) -> std::result::Result<TurnAddress, ProviderError> {
        self.admit_thread(thread, &scope.thread_id)?;
        if native_turn.trim().is_empty() {
            return Err(protocol_error());
        }
        let key = (thread.to_owned(), native_turn.to_owned());
        if let Some(old) = self.turns.get(&key) {
            if &old.scope != scope {
                return Err(protocol_error());
            }
            return Ok(old.clone());
        }
        let address = TurnAddress {
            scope: scope.clone(),
            thread_id: scope.thread_id.clone(),
            turn_id: scope.turn_id().map_err(|_| protocol_error())?,
        };
        self.turns.insert(key, address.clone());
        Ok(address)
    }

    /// Resolve the host item admitted for one native tool call in a host turn.
    ///
    /// Native callbacks such as approvals name the native item ID only. Codex announces each
    /// item before requesting its approval, so the item is admitted by then; a callback that
    /// names an unadmitted item resolves to `None`.
    pub(super) fn tool_item_id(&self, turn_id: &TurnId, native_item_id: &str) -> Option<ItemId> {
        self.items
            .get(&(turn_id.clone(), native_item_id.to_owned(), ItemPart::Tool))
            .map(|item| item.id.clone())
    }

    /// Retain how the host refused a native item's approval until Codex reports the item declined.
    pub(super) fn approval_refusal_record(
        &mut self,
        turn_id: &TurnId,
        native_item_id: &str,
        refusal: ApprovalRefusal,
    ) {
        self.approval_refusals
            .insert((turn_id.clone(), native_item_id.to_owned()), refusal);
    }

    /// Identify a native turn that a host session operation, not an invocation, owns.
    fn operation_turn(&self, params: &Value) -> bool {
        let Some(thread) = pointer_string(params, &["/threadId", "/thread_id"]) else {
            return false;
        };
        pointer_string(params, &["/turnId", "/turn_id", "/turn/id"])
            .is_some_and(|turn| self.operation_turns.contains(&(thread, turn)))
    }

    /// Identify a compaction item by the bound host operation when it compacts that
    /// operation's thread, so host attempt and native progress settle one record.
    fn compaction_id(
        &self,
        thread: &ThreadId,
        params: &Value,
    ) -> std::result::Result<String, ProviderError> {
        if let Some(EventScope::SessionOperation {
            thread_id: owner,
            operation_id,
        }) = &self.scope
            && owner == thread
        {
            return Ok(operation_id.as_str().to_owned());
        }
        pointer_string(params, &["/item/id"]).ok_or_else(protocol_error)
    }

    /// Transfer positively observed child starts to their common retained lifecycle owner.
    pub(super) fn take_observed_starts(&mut self) -> Vec<(TurnAddress, String, String, i64)> {
        std::mem::take(&mut self.observed_starts)
    }

    /// Check a native child thread against its retained trusted registration.
    pub(super) fn owns_child_thread(&self, native: &str) -> bool {
        self.agents.contains_key(native) && self.threads.contains_key(native)
    }

    /// Resolve explicit native callback identities through their original admitted ancestry.
    pub(super) fn callback_owner(
        &self,
        params: &Value,
        parent: &InvocationScope,
    ) -> std::result::Result<NativeCallbackOwner, ProviderError> {
        let thread = error_identity(
            params,
            &[
                "/threadId",
                "/thread_id",
                "/turn/threadId",
                "/turn/thread_id",
            ],
        )?
        .ok_or_else(protocol_error)?;
        let turn = error_identity(params, &["/turnId", "/turn_id", "/turn/id"])?
            .ok_or_else(protocol_error)?;
        let address = self
            .turns
            .get(&(thread.clone(), turn))
            .ok_or_else(protocol_error)?;
        if self.terminal.contains_key(&address.turn_id) {
            return Err(protocol_error());
        }
        if &address.scope == parent {
            return Ok(NativeCallbackOwner::Root);
        }
        let mut ancestor_thread = thread;
        let mut visited = std::collections::HashSet::new();
        loop {
            let delegation = self
                .delegations
                .get(&ancestor_thread)
                .ok_or_else(protocol_error)?;
            let ((native_thread, _), ancestor) = self
                .turns
                .iter()
                .find(|(_, candidate)| {
                    candidate.thread_id == delegation.parent_thread_id
                        && candidate.turn_id == delegation.parent_turn_id
                })
                .ok_or_else(protocol_error)?;
            if &ancestor.scope == parent {
                return Ok(NativeCallbackOwner::ObservedChild(address.clone()));
            }
            if ancestor.scope.thread_id == parent.thread_id
                || !visited.insert(ancestor.turn_id.clone())
            {
                return Err(protocol_error());
            }
            ancestor_thread = native_thread.clone();
        }
    }

    /// Get the native terminal outcome retained before any provider collection waits.
    pub(super) fn terminal_evidence(
        &self,
        address: &TurnAddress,
    ) -> Option<(forge_provider_api::turn::TurnOutcome, i64)> {
        self.terminal.get(&address.turn_id).copied()
    }

    /// Publish a newly confirmed model under the original turn while deduplicating identical replay.
    pub(super) fn resolve_model(
        &mut self,
        address: &TurnAddress,
        model: ResolvedModel,
    ) -> Option<AdapterActivity> {
        if self.models.get(&address.turn_id) == Some(&model.model_id) {
            return None;
        }
        self.models
            .insert(address.turn_id.clone(), model.model_id.clone());
        Some(AdapterActivity::Turn {
            thread_id: address.thread_id.clone(),
            turn_id: address.turn_id.clone(),
            event: TurnMetadataEvent::ModelResolved(model),
        })
    }

    /// Identify native terminal evidence whose command lifetime remains unobservable.
    pub(super) fn has_unresolved_sessions(&self, address: &TurnAddress) -> bool {
        self.unresolved_sessions.contains(&address.turn_id)
    }

    /// Get identified accounting retained for the original response cycle.
    pub(super) fn final_usage(&self, address: &TurnAddress) -> Vec<TurnUsageReport> {
        self.usage
            .get(&address.turn_id)
            .cloned()
            .unwrap_or_default()
    }

    /// Resolve a normalized activity to its retained native owner's writer scope.
    pub(super) fn activity_address(&self, activity: &AdapterActivity) -> Option<TurnAddress> {
        let (thread, turn) = match activity {
            AdapterActivity::Turn {
                thread_id, turn_id, ..
            }
            | AdapterActivity::Item {
                thread_id, turn_id, ..
            } => (thread_id, Some(turn_id)),
            AdapterActivity::Thread {
                thread_id,
                event: ThreadEvent::CompactionUpdated { turn_id, .. },
            } => (thread_id, Some(turn_id.as_ref()?)),
            AdapterActivity::Thread { thread_id, .. } => (thread_id, None),
            AdapterActivity::Agent { .. } | AdapterActivity::Warning(_) => return None,
        };
        self.turns
            .values()
            .find(|address| {
                &address.thread_id == thread && turn.is_none_or(|turn| &address.turn_id == turn)
            })
            .cloned()
    }

    /// Resolve only previously admitted native turns; current admission never supplies missing ownership.
    fn address(&self, params: &Value) -> Option<TurnAddress> {
        let thread = pointer_string(
            params,
            &[
                "/threadId",
                "/thread_id",
                "/turn/threadId",
                "/turn/thread_id",
            ],
        )?;
        if let Some(turn) = pointer_string(params, &["/turnId", "/turn_id", "/turn/id"]) {
            return self.turns.get(&(thread, turn)).cloned();
        }
        if ["/turnId", "/turn_id", "/turn/id"]
            .iter()
            .any(|path| params.pointer(path).is_some())
        {
            return None;
        }
        let item = pointer_string(params, &["/itemId", "/item_id", "/item/id"])?;
        let mut owners = self
            .items
            .iter()
            .filter(|((_, native, part), value)| {
                native == &item
                    && *part == ItemPart::Tool
                    && value.lifetime == NativeItemLifetime::Background
            })
            .filter_map(|((turn, _, _), _)| {
                self.turns.iter().find_map(|((native_thread, _), address)| {
                    (native_thread == &thread && &address.turn_id == turn)
                        .then_some(address.clone())
                })
            });
        let owner = owners.next()?;
        if owners.any(|other| other != owner) {
            return None;
        }
        Some(owner)
    }

    /// Route explicitly correlated native errors without inventing a turn from current work.
    ///
    /// An error Codex is about to retry by itself does not interrupt the turn, so it yields no
    /// activity: attributing it would leave a failure on a turn that went on to recover.
    fn native_error(
        &self,
        params: &Value,
    ) -> std::result::Result<Vec<AdapterActivity>, ProviderError> {
        let thread = error_identity(params, &["/threadId", "/thread_id", "/thread/id"])?
            .ok_or_else(protocol_error)?;
        let kind = super::retry::failure_kind(params.get("error").unwrap_or(params));
        if super::retry::provider_retries(params) {
            tracing::info!(target: "forge::provider", event_name = "provider.native_retry",
                provider = "codex", kind = ?kind, "Codex is retrying a failed model request");
            return Ok(Vec::new());
        }
        let error = ProviderFailure::new(ProviderOperation::TurnStart, kind)
            .at_phase(ProviderPhase::Observation, FailureDisposition::Uncertain);
        let activity = match error_identity(params, &["/turnId", "/turn_id", "/turn/id"])? {
            Some(turn)
                if !self
                    .operation_turns
                    .contains(&(thread.clone(), turn.clone())) =>
            {
                let address = self.turns.get(&(thread, turn)).ok_or_else(protocol_error)?;
                AdapterActivity::Turn {
                    thread_id: address.thread_id.clone(),
                    turn_id: address.turn_id.clone(),
                    event: TurnMetadataEvent::Error { error },
                }
            }
            Some(_) | None => AdapterActivity::Thread {
                thread_id: self
                    .threads
                    .get(&thread)
                    .ok_or_else(protocol_error)?
                    .clone(),
                event: ThreadEvent::Error { error },
            },
        };
        Ok(vec![activity])
    }

    /// Normalize late observations only for exact retained native ownership.
    pub async fn normalize_retained(
        &mut self,
        message: &Value,
        workspace: &str,
    ) -> Result<Option<Vec<AdapterActivity>>> {
        let params = message.get("params").unwrap_or(&Value::Null);
        if message["method"]
            .as_str()
            .is_some_and(|method| method.eq_ignore_ascii_case("error"))
        {
            return Ok(Some(self.native_error(params)?));
        }
        if self.operation_turn(params) {
            return self.activities(message, workspace).map(Some);
        }
        if self.address(params).is_none() && message["method"] != "turn/started" {
            if message["method"]
                .as_str()
                .is_some_and(|method| method.to_ascii_lowercase().contains("tokenusage"))
            {
                return self.activities(message, workspace).map(Some);
            }
            self.defer_child(message);
            return Ok(None);
        }
        if message["method"] == "turn/started"
            && let Some(thread) = pointer_string(params, &["/threadId", "/thread_id"])
        {
            if self.address(params).is_none()
                && self.threads.contains_key(&thread)
                && !self.agents.contains_key(&thread)
            {
                return Err(protocol_error().into());
            }
            if !self.threads.contains_key(&thread) {
                self.pending_child
                    .entry(thread)
                    .or_default()
                    .push(message.clone());
                return Ok(None);
            }
        }
        self.activities(message, workspace).map(Some)
    }

    /// Retain early child observations privately until native delegation establishes a trusted relationship.
    pub(super) fn defer_child(&mut self, message: &Value) {
        if let Some(thread) = pointer_string(
            message.get("params").unwrap_or(&Value::Null),
            &["/threadId", "/thread_id"],
        ) {
            self.pending_child
                .entry(thread)
                .or_default()
                .push(message.clone());
        }
    }

    /// Observe output for positively established independent background work.
    pub async fn normalize_background(
        &mut self,
        message: &Value,
        workspace: &str,
    ) -> Result<Option<Vec<AdapterActivity>>> {
        let params = message.get("params").unwrap_or(&Value::Null);
        let Some(address) = self.address(params) else {
            return Ok(None);
        };
        let Some(item) = pointer_string(params, &["/itemId", "/item_id", "/item/id"]) else {
            return Ok(None);
        };
        if !self
            .items
            .get(&(address.turn_id, item, ItemPart::Tool))
            .is_some_and(|item| item.lifetime == NativeItemLifetime::Background)
        {
            return Ok(None);
        }
        self.activities(message, workspace).map(Some)
    }

    /// Identify retained background work without reopening completed foreground items.
    pub fn has_pending_background_tools(&self) -> bool {
        self.items
            .values()
            .any(|item| item.lifetime == NativeItemLifetime::Background && item.completed.is_none())
    }

    /// Resolve a retained host command to private protocol identities for exact native collection.
    pub(super) fn native_tool(&self, address: &BackgroundItemAddress) -> Option<(String, String)> {
        let native = self.items.iter().find_map(|((turn, native, part), item)| {
            (turn == &address.turn.turn_id
                && *part == ItemPart::Tool
                && item.id.as_str() == address.item_id.as_str())
            .then_some(native.clone())
        })?;
        let thread = self
            .turns
            .iter()
            .find_map(|((thread, _), turn)| (turn == &address.turn).then_some(thread.clone()))?;
        Some((thread, native))
    }

    /// Get exact background item owners for native collection.
    pub(super) fn pending_background_addresses(&self) -> Vec<BackgroundItemAddress> {
        self.items
            .iter()
            .filter(|(_, item)| {
                item.lifetime == NativeItemLifetime::Background && item.completed.is_none()
            })
            .filter_map(|((turn, _, _), item)| {
                self.turns
                    .values()
                    .find(|address| &address.turn_id == turn)
                    .map(|address| BackgroundItemAddress {
                        turn: address.clone(),
                        item_id: item.id.clone(),
                    })
            })
            .collect()
    }

    /// Name the native command items a user interrupt must stop: foreground commands of
    /// the interrupted native turn that have no native terminal status. Backgrounded and
    /// unified-exec sessions keep their independent lifetime.
    pub(super) fn foreground_command_items(
        &self,
        thread_id: &str,
        native_turn: &str,
    ) -> std::collections::HashSet<String> {
        let Some(address) = self
            .turns
            .get(&(thread_id.to_owned(), native_turn.to_owned()))
        else {
            return Default::default();
        };
        self.items
            .iter()
            .filter(|((turn, _, part), item)| {
                turn == &address.turn_id
                    && *part == ItemPart::Tool
                    && matches!(item.kind, NativeItemKind::Tool(NativeToolKind::Command))
                    && item.lifetime == NativeItemLifetime::Foreground
                    && (item.completed.is_none() || item.completion_synthesized())
            })
            .map(|((_, native, _), _)| native.clone())
            .collect()
    }

    /// Name the native command items of `thread_id` that are foreground work rather than
    /// background terminals: commands a turn still waits on, and commands an interrupted turn
    /// leaves for `stop_foreground_commands` to terminate.
    ///
    /// Codex lists the interrupted turn's command among its background terminals from
    /// `turn/interrupt` until the adapter terminates it. A command still running after its turn
    /// completed normally has outlasted its wait and remains a background terminal.
    pub(super) fn thread_foreground_command_items(
        &self,
        thread_id: &str,
    ) -> std::collections::HashSet<String> {
        let turns = self
            .turns
            .iter()
            .filter(|((thread, _), _)| thread == thread_id)
            .map(|(_, address)| &address.turn_id)
            .collect::<Vec<_>>();
        self.items
            .iter()
            .filter(|((turn, _, part), item)| {
                turns.contains(&turn)
                    && *part == ItemPart::Tool
                    && matches!(item.kind, NativeItemKind::Tool(NativeToolKind::Command))
                    && item.lifetime == NativeItemLifetime::Foreground
                    && (item.completed.is_none()
                        || item.completion_synthesized()
                            && matches!(
                                self.terminal.get(turn),
                                Some((forge_provider_api::turn::TurnOutcome::Interrupted, _))
                            ))
            })
            .map(|((_, native, _), _)| native.clone())
            .collect()
    }

    /// Close retained background work only after the native inventory establishes absence.
    pub(super) fn interrupt_background(
        &mut self,
        address: &BackgroundItemAddress,
    ) -> Option<AdapterActivity> {
        let item = self.items.iter_mut().find_map(|((turn, _, _), item)| {
            (turn == &address.turn.turn_id
                && item.id.as_str() == address.item_id.as_str()
                && item.lifetime == NativeItemLifetime::Background
                && item.completed.is_none())
            .then_some(item)
        })?;
        Some(finish_tool(
            &address.turn,
            item,
            ToolOutcome::Interrupted,
            None,
            None,
        ))
    }

    /// Decode one native notification into restricted activity records.
    pub(super) async fn normalize(
        &mut self,
        message: &Value,
        output: &mut CodexOutput,
        sink: Option<&AdapterActivityWriter>,
        workspace: &str,
    ) -> Result<()> {
        let activities = self.activities(message, workspace)?;
        for activity in activities {
            let reads = self.instructions.observe(&activity, workspace);
            if let Some(sink) = sink {
                sink.send_wait(activity).await?;
                for read in reads {
                    sink.send_wait(read).await?;
                }
            } else {
                output.event.push(activity);
                output.event.extend(reads);
            }
        }
        Ok(())
    }

    /// Preserve typed item identity, content, outcome, and exact native error scope.
    fn activities(&mut self, message: &Value, workspace: &str) -> Result<Vec<AdapterActivity>> {
        let method = message["method"].as_str().unwrap_or_default();
        let params = message.get("params").unwrap_or(&Value::Null);
        if method.eq_ignore_ascii_case("error")
            || params.pointer("/item/type").and_then(Value::as_str) == Some("error")
        {
            return Ok(self.native_error(params)?);
        }
        let mut events = Vec::new();
        let native_thread = pointer_string(params, &["/threadId", "/thread_id"]);
        if let Some(usage) = context_usage(params) {
            let thread = native_thread
                .as_ref()
                .and_then(|thread| self.threads.get(thread))
                .ok_or_else(protocol_error)?;
            events.push(AdapterActivity::Thread {
                thread_id: thread.clone(),
                event: ThreadEvent::ContextUsage(usage),
            });
        }
        let item_type = params
            .pointer("/item/type")
            .and_then(Value::as_str)
            .unwrap_or_default();
        if matches!(method, "item/started" | "item/completed") && item_type == "contextCompaction" {
            let thread = native_thread
                .as_ref()
                .and_then(|native_id| self.threads.get(native_id))
                .ok_or_else(protocol_error)?;
            let manual = self
                .scope
                .as_ref()
                .is_some_and(|scope| scope.invocation().is_none());
            let turn_id = if manual {
                None
            } else {
                self.address(params).map(|address| address.turn_id)
            };
            events.push(AdapterActivity::Thread {
                thread_id: thread.clone(),
                event: ThreadEvent::CompactionUpdated {
                    turn_id,
                    compaction: Box::new(Compaction {
                        id: self.compaction_id(thread, params)?,
                        thread_id: thread.as_str().to_owned(),
                        state: if method == "item/started" {
                            CompactionState::Running
                        } else {
                            CompactionState::Completed
                        },
                        manual,
                        started_at_ms: None,
                        completed_at_ms: None,
                        result: CompactionResult::default(),
                    }),
                },
            });
            return Ok(events);
        }
        if method == "turn/started"
            && let (Some(thread), Some(turn)) = (
                native_thread.as_ref(),
                pointer_string(params, &["/turnId", "/turn/id"]),
            )
            && !self.turns.contains_key(&(thread.clone(), turn.clone()))
        {
            let owner = self
                .threads
                .get(thread)
                .cloned()
                .ok_or_else(protocol_error)?;
            // Codex runs `thread/compact/start` as a turn on the compacted thread. That
            // turn executes the bound host operation; admitting it as an invocation would
            // publish activity under a scope the host never created.
            if let Some(EventScope::SessionOperation {
                thread_id: operation_owner,
                ..
            }) = &self.scope
                && operation_owner == &owner
            {
                self.operation_turns.insert((thread.clone(), turn));
                return Ok(events);
            }
            let scope = InvocationScope::new(owner, uuid::Uuid::new_v4().to_string());
            let address = self.admit_turn(thread, &turn, &scope)?;
            self.observed_starts
                .push((address, thread.clone(), turn, timestamp()));
        }
        if self.operation_turn(params) {
            return Ok(events);
        }
        let Some(address) = self.address(params) else {
            if method == "turn/started" || method == "turn/completed" || method.starts_with("item/")
            {
                return Err(protocol_error().into());
            }
            return Ok(events);
        };
        if let Some(model) = params
            .pointer("/turn/model")
            .or_else(|| params.get("model"))
            .and_then(Value::as_str)
        {
            let model = ResolvedModel {
                model_id: ModelId::new(model).map_err(|_| protocol_error())?,
                observed_at_ms: timestamp(),
            };
            if let Some(event) = self.resolve_model(&address, model) {
                events.push(event);
            }
        }
        if method == "rawResponseItem/completed" {
            let raw = &params["item"];
            if matches!(
                raw["type"].as_str(),
                Some("function_call_output" | "custom_tool_call_output")
            ) {
                let call = raw
                    .get("call_id")
                    .and_then(Value::as_str)
                    .filter(|call| !call.is_empty())
                    .ok_or_else(protocol_error)?;
                if let Some(item) =
                    self.items
                        .get_mut(&(address.turn_id.clone(), call.to_owned(), ItemPart::Tool))
                    && let NativeItemLifetime::UnifiedExec { process_id } = &item.lifetime
                {
                    let output = raw
                        .get("output")
                        .and_then(Value::as_str)
                        .ok_or_else(protocol_error)?;
                    match native_exec_reply(output)? {
                        NativeExecReply::Yielded {
                            process_id: observed,
                        } => {
                            if process_id != observed {
                                return Err(protocol_error().into());
                            }
                            item.lifetime = NativeItemLifetime::Background;
                            events.push(item_event(
                                &address,
                                &item.id,
                                ItemEvent::Tool {
                                    event: forge_provider_api::tool::ToolItemEvent::Backgrounded,
                                },
                            ));
                        }
                        NativeExecReply::Exited => item.lifetime = NativeItemLifetime::NativeExited,
                        NativeExecReply::Unknown => {}
                    }
                }
            }
        } else if method == "turn/completed" {
            let outcome = terminal_outcome(&params["turn"])?;
            match self.terminal.entry(address.turn_id.clone()) {
                Entry::Vacant(entry) => {
                    if let forge_provider_api::turn::TurnOutcome::Failed { error, .. } = outcome {
                        let native = &params["turn"]["error"];
                        let info = &native["codexErrorInfo"];
                        let code = info.as_str().or_else(|| {
                            let variant = info.as_object().filter(|value| value.len() == 1)?;
                            variant.keys().next().map(String::as_str)
                        });
                        tracing::error!(target: "forge::provider", event_name = "provider.turn.failed",
                            provider = "codex", method = "turn/completed", phase = "observation",
                            exchange_id = address.scope.exchange_id.as_str(),
                            turn_id = address.scope.turn_id.as_str(),
                            thread_id = params["threadId"].as_str(), native_turn_id = params["turn"]["id"].as_str(),
                            kind = ?error.kind(), code, error = native["message"].as_str());
                    }
                    entry.insert((outcome, timestamp()));
                }
                Entry::Occupied(entry) if entry.get().0 != outcome => {
                    return Err(protocol_error().into());
                }
                Entry::Occupied(_) => {}
            }
            // Codex 0.164 keeps unified_exec_manager in Session after normal TurnComplete;
            // only its exit watcher emits command completion. A known started process with
            // no command-end at this ordered boundary therefore retains an independent lifetime.
            if matches!(
                outcome,
                forge_provider_api::turn::TurnOutcome::Completed { .. }
            ) {
                for ((turn, _, _), item) in &mut self.items {
                    if turn == &address.turn_id
                        && item.completed.is_none()
                        && matches!(item.lifetime, NativeItemLifetime::UnifiedExec { .. })
                    {
                        item.lifetime = NativeItemLifetime::Background;
                        events.push(item_event(
                            &address,
                            &item.id,
                            ItemEvent::Tool {
                                event: forge_provider_api::tool::ToolItemEvent::Backgrounded,
                            },
                        ));
                    }
                }
            }
            for ((turn, _, _), item) in &mut self.items {
                if turn != &address.turn_id
                    || item.completed.is_some()
                    || item.lifetime == NativeItemLifetime::Background
                {
                    continue;
                }
                if matches!(
                    item.lifetime,
                    NativeItemLifetime::UnifiedExec { .. }
                        | NativeItemLifetime::UnobservableProcess
                ) {
                    self.unresolved_sessions.insert(address.turn_id.clone());
                    continue;
                }
                match item.kind {
                    NativeItemKind::UserMessage
                    | NativeItemKind::AgentMessage(_)
                    | NativeItemKind::Reasoning => {
                        events.push(finish_message(&address, item, MessageOutcome::Interrupted));
                    }
                    NativeItemKind::Tool(_) => {
                        events.push(finish_tool(
                            &address,
                            item,
                            ToolOutcome::Interrupted,
                            None,
                            None,
                        ));
                    }
                }
            }
        } else if method.to_ascii_lowercase().contains("tokenusage") {
            // Context adjustments describe occupancy and do not certify token expenditure.
            if let Some(NativeUsageObservation::Expenditure {
                report_key,
                usage,
                cumulative,
                cumulative_total,
            }) = usage_update(params)
            {
                // An unchanged cumulative total spends nothing, so a repeat that reaches a
                // later turn belongs to the turn that first reported it.
                let thread = address.thread_id.as_str().to_owned();
                if self
                    .thread_usage
                    .get(&thread)
                    .is_some_and(|(turn, key)| *key == report_key && *turn != address.turn_id)
                {
                    return Ok(events);
                }
                self.thread_usage
                    .insert(thread, (address.turn_id.clone(), report_key.clone()));
                let report = TurnUsageReport::tokens(
                    UsageReportId::new(report_key).map_err(|_| protocol_error())?,
                    None,
                    timestamp(),
                    Some(usage),
                    Some(cumulative),
                    cumulative_total,
                )
                .map_err(|_| protocol_error())?;
                let reports = self.usage.entry(address.turn_id.clone()).or_default();
                if let Some(old) = reports
                    .iter_mut()
                    .find(|old| old.report_id() == report.report_id())
                {
                    old.merge(&report).map_err(|_| protocol_error())?;
                } else {
                    reports.push(report.clone());
                }
                events.push(AdapterActivity::Turn {
                    thread_id: address.thread_id.clone(),
                    turn_id: address.turn_id.clone(),
                    event: TurnMetadataEvent::Usage(report),
                });
            }
        } else if matches!(method, "item/started" | "item/completed") && item_type == "userMessage"
        {
            let native = pointer_string(params, &["/item/id"]).ok_or_else(protocol_error)?;
            if !self.items.contains_key(&(
                address.turn_id.clone(),
                native.clone(),
                ItemPart::Message,
            )) {
                self.abandon_streaming_drafts(&address, &mut events);
            }
            let text = params
                .pointer("/item/content")
                .and_then(Value::as_array)
                .map(|content| {
                    content
                        .iter()
                        .filter_map(|item| item.get("text").and_then(Value::as_str))
                        .collect::<Vec<_>>()
                        .join("\n")
                })
                .or_else(|| {
                    params
                        .pointer("/item/text")
                        .and_then(Value::as_str)
                        .map(str::to_owned)
                });
            self.message(
                &address,
                native,
                ItemPart::Message,
                ItemStart::UserMessage(UserMessageStart {
                    text: String::new(),
                    submission_id: params
                        .pointer("/item/clientId")
                        .and_then(Value::as_str)
                        .and_then(super::provider::submission_from_client_id),
                }),
                if method == "item/completed" {
                    NativeTextObservation::Completed(text.as_deref())
                } else {
                    NativeTextObservation::Progress(text.as_deref())
                },
                &mut events,
            )?;
        } else if method.eq_ignore_ascii_case("item/agentMessage/delta")
            || (matches!(method, "item/started" | "item/completed") && item_type == "agentMessage")
        {
            let native = pointer_string(params, &["/itemId", "/item_id", "/item/id"])
                .ok_or_else(protocol_error)?;
            let classification = match params
                .pointer("/item/phase")
                .or_else(|| params.get("phase"))
            {
                None | Some(Value::Null) => MessageClassification::Unclassified,
                Some(Value::String(phase)) if phase == "commentary" => {
                    MessageClassification::Known(AgentMessageRole::Commentary)
                }
                Some(Value::String(phase)) if phase == "final_answer" => {
                    MessageClassification::Known(AgentMessageRole::Response)
                }
                Some(Value::String(_)) => {
                    events.push(AdapterActivity::Warning(ProviderWarning {
                        scope: WarningScope::Turn {
                            thread_id: address.thread_id.clone(),
                            turn_id: address.turn_id.clone(),
                        },
                        kind: ProviderWarningKind::UnsupportedMessageClassification,
                        message: SanitizedMessage::new(
                            "Provider reported an unsupported message phase.",
                        )
                        .expect("static text"),
                    }));
                    MessageClassification::Unclassified
                }
                Some(_) => return Err(protocol_error().into()),
            };
            let completed = method == "item/completed";
            let text = if method.ends_with("/delta") {
                params["delta"].as_str()
            } else {
                params.pointer("/item/text").and_then(Value::as_str)
            };
            self.message(
                &address,
                native,
                ItemPart::Message,
                ItemStart::AgentMessage(AgentMessageStart {
                    text: Default::default(),
                    classification,
                }),
                if completed {
                    NativeTextObservation::Completed(text)
                } else {
                    NativeTextObservation::Progress(text)
                },
                &mut events,
            )?;
        } else if method.starts_with("item/reasoning/")
            || (matches!(method, "item/started" | "item/completed") && item_type == "reasoning")
        {
            let native = pointer_string(params, &["/itemId", "/item_id", "/item/id"])
                .ok_or_else(protocol_error)?;
            if method.ends_with("summaryTextDelta")
                || method.ends_with("textDelta")
                || method.ends_with("summaryPartAdded")
            {
                let summary =
                    method.ends_with("summaryTextDelta") || method.ends_with("summaryPartAdded");
                let index = params[if summary {
                    "summaryIndex"
                } else {
                    "contentIndex"
                }]
                .as_u64()
                .ok_or_else(protocol_error)?;
                self.message(
                    &address,
                    native,
                    if summary {
                        ItemPart::Summary(index)
                    } else {
                        ItemPart::Reasoning(index)
                    },
                    ItemStart::Reasoning(ReasoningStart {
                        text: String::new(),
                        kind: if summary {
                            ReasoningKind::Summary
                        } else {
                            ReasoningKind::Full
                        },
                    }),
                    NativeTextObservation::Progress(params["delta"].as_str()),
                    &mut events,
                )?;
            } else if matches!(method, "item/started" | "item/completed") {
                for (field, summary) in [("summary", true), ("content", false)] {
                    for (index, text) in params["item"][field]
                        .as_array()
                        .into_iter()
                        .flatten()
                        .enumerate()
                    {
                        let index = u64::try_from(index).map_err(|_| protocol_error())?;
                        self.message(
                            &address,
                            native.clone(),
                            if summary {
                                ItemPart::Summary(index)
                            } else {
                                ItemPart::Reasoning(index)
                            },
                            ItemStart::Reasoning(ReasoningStart {
                                text: String::new(),
                                kind: if summary {
                                    ReasoningKind::Summary
                                } else {
                                    ReasoningKind::Full
                                },
                            }),
                            if method == "item/completed" {
                                NativeTextObservation::Completed(
                                    text.as_str().or_else(|| text["text"].as_str()),
                                )
                            } else {
                                NativeTextObservation::Progress(
                                    text.as_str().or_else(|| text["text"].as_str()),
                                )
                            },
                            &mut events,
                        )?;
                    }
                }
            }
        } else if method == "item/commandExecution/terminalInteraction" {
            let native =
                pointer_string(params, &["/itemId", "/item_id"]).ok_or_else(protocol_error)?;
            let process = pointer_string(params, &["/processId", "/process_id"])
                .filter(|id| !id.is_empty())
                .ok_or_else(protocol_error)?;
            let stdin = params
                .get("stdin")
                .and_then(Value::as_str)
                .ok_or_else(protocol_error)?;
            let item = self
                .items
                .get_mut(&(address.turn_id.clone(), native, ItemPart::Tool))
                .ok_or_else(protocol_error)?;
            if item.completion_synthesized() && matches!(item.kind, NativeItemKind::Tool(NativeToolKind::Command))
            {
                return Ok(events);
            }
            if !matches!(item.kind, NativeItemKind::Tool(NativeToolKind::Command)) || item.completed.is_some() {
                return Err(protocol_error().into());
            }
            if let NativeItemLifetime::UnifiedExec { process_id } = &item.lifetime
                && process_id != &process
            {
                return Err(protocol_error().into());
            }
            // In pinned process_manager::write_stdin, empty stdin emits TerminalInteraction
            // only while its response retains process_id; nonempty stdin also emits on exit.
            if stdin.is_empty() && item.lifetime != NativeItemLifetime::Background {
                item.lifetime = NativeItemLifetime::Background;
                events.push(item_event(
                    &address,
                    &item.id,
                    ItemEvent::Tool {
                        event: forge_provider_api::tool::ToolItemEvent::Backgrounded,
                    },
                ));
            }
        } else if is_tool_lifecycle_event(&method.to_ascii_lowercase(), params) {
            let snapshot =
                normalize_tool_activity(method, params, workspace)?.ok_or_else(protocol_error)?;
            // Replayed snapshots must derive the same outcome signature, so the answer stays.
            let declined_outcome = match self
                .approval_refusals
                .get(&(address.turn_id.clone(), snapshot.id.clone()))
            {
                Some(ApprovalRefusal::Denied { reason }) => ToolOutcome::Denied {
                    reason: reason.clone(),
                },
                Some(ApprovalRefusal::Cancelled) => ToolOutcome::Cancelled,
                None => ToolOutcome::Denied {
                    reason: SanitizedMessage::new("Provider denied this tool call")
                        .expect("static text"),
                },
            };
            let key = (address.turn_id.clone(), snapshot.id, ItemPart::Tool);
            let first = !self.items.contains_key(&key);
            if first && self.terminal.contains_key(&address.turn_id) {
                return Err(protocol_error().into());
            }
            let item = self.items.entry(key).or_insert_with(|| NativeItem {
                id: new_item_id(),
                kind: NativeItemKind::Tool(snapshot.kind),
                text: String::new(),
                completed: None,
                lifetime: NativeItemLifetime::Foreground,
                descriptor: None,
                changes: Default::default(),
            });
            if method == "item/started"
                && snapshot.kind == NativeToolKind::Command
                && snapshot.status == Some(ToolStatus::Running)
                && params.pointer("/item/source").and_then(Value::as_str)
                    == Some("unifiedExecStartup")
            {
                let process_id = params
                    .pointer("/item/processId")
                    .and_then(Value::as_str)
                    .filter(|id| !id.is_empty())
                    .ok_or_else(protocol_error)?;
                match &item.lifetime {
                    NativeItemLifetime::UnifiedExec {
                        process_id: retained,
                    } if retained != process_id => return Err(protocol_error().into()),
                    NativeItemLifetime::Foreground => {
                        item.lifetime = NativeItemLifetime::UnifiedExec {
                            process_id: process_id.to_owned(),
                        }
                    }
                    NativeItemLifetime::UnifiedExec { .. }
                    | NativeItemLifetime::Background
                    | NativeItemLifetime::NativeExited
                    | NativeItemLifetime::UnobservableProcess => {}
                }
            }
            if method == "item/started"
                && snapshot.kind == NativeToolKind::Command
                && params
                    .pointer("/item/processId")
                    .and_then(Value::as_str)
                    .is_some_and(|id| !id.is_empty())
                && params
                    .pointer("/item/source")
                    .and_then(Value::as_str)
                    .is_none_or(|source| {
                        !matches!(
                            source,
                            "agent" | "userShell" | "unifiedExecStartup" | "unifiedExecInteraction"
                        )
                    })
            {
                item.lifetime = NativeItemLifetime::UnobservableProcess;
            }
            if !matches!(item.kind, NativeItemKind::Tool(kind) if snapshot.kind == kind) {
                return Err(protocol_error().into());
            }
            if item.completion_synthesized() {
                // Codex keeps a process alive after `turn/interrupt`, so its output and
                // final status can arrive after Forge closed the item as interrupted.
                // The turn is settled; this late activity belongs to no observer.
                return Ok(events);
            }
            // Resolve terminal replay evidence before moving the incoming payloads.
            let descriptor = super::tool_semantics::normalize_descriptor(
                snapshot.descriptor,
                snapshot.kind,
                workspace,
                item.descriptor.as_ref(),
            );
            let effective = descriptor.as_ref().or(item.descriptor.as_ref())
                .expect("an admitted tool has a descriptor");
            let outcome = match snapshot.status {
                Some(ToolStatus::Succeeded) => Some(ToolOutcome::Succeeded),
                Some(ToolStatus::Cancelled) => Some(ToolOutcome::Cancelled),
                Some(ToolStatus::Interrupted) => Some(ToolOutcome::Interrupted),
                Some(ToolStatus::Failed) => Some(ToolOutcome::Failed {
                    diagnostic: ToolDiagnostic {
                        kind: ProviderFailureKind::Unknown,
                        message: SanitizedMessage::new("Provider tool failed").expect("static text"),
                    },
                }),
                Some(ToolStatus::Denied) => Some(declined_outcome),
                Some(ToolStatus::Running) | None => None,
            };
            let completion = outcome.map(|outcome| {
                let signature = serde_json::to_string(&(
                    &outcome,
                    effective,
                    &snapshot.output,
                    &snapshot.change,
                ))?;
                Ok::<_, serde_json::Error>((outcome, signature))
            }).transpose()?;
            if let Some(previous) = &item.completed {
                if method == "item/completed"
                    && completion.as_ref().is_some_and(|(_, signature)| signature == previous)
                {
                    return Ok(events);
                }
                return Err(protocol_error().into());
            }
            if let Some(descriptor) = descriptor {
                item.descriptor = Some(descriptor.clone());
                let event = if first {
                    ItemEvent::Started(match snapshot.kind {
                        NativeToolKind::Command => ItemStart::CommandExecution(descriptor),
                        NativeToolKind::FileChange => ItemStart::FileChange(descriptor),
                        NativeToolKind::ToolCall => ItemStart::ToolCall(descriptor),
                    })
                } else {
                    ItemEvent::Tool {
                        event: forge_provider_api::tool::ToolItemEvent::DescriptorUpdated(
                            descriptor,
                        ),
                    }
                };
                events.push(item_event(&address, &item.id, event));
            }
            self.replay_sensitive = true;
            if let Some(status) = snapshot.status
                && status == ToolStatus::Running
                && method == "item/started"
            {
                events.push(item_event(
                    &address,
                    &item.id,
                    ItemEvent::Tool {
                        event: forge_provider_api::tool::ToolItemEvent::ExecutionStarted,
                    },
                ));
            }
            let final_output = completion.as_ref().and(snapshot.output.as_ref()).cloned();
            if let Some(text) = snapshot.output {
                events.push(item_event(
                    &address,
                    &item.id,
                    ItemEvent::Tool {
                        event: forge_provider_api::tool::ToolItemEvent::Output(
                            if snapshot.output_delta {
                                TextUpdate::Append(text)
                            } else {
                                TextUpdate::Replace(text)
                            },
                        ),
                    },
                ));
            }
            if !snapshot.change.is_empty() {
                item.changes = snapshot.change.clone();
                events.push(item_event(
                    &address,
                    &item.id,
                    ItemEvent::Tool {
                        event: forge_provider_api::tool::ToolItemEvent::Changes(
                            snapshot.change,
                        ),
                    },
                ));
            }
            if let Some((outcome, signature)) = completion {
                let descriptor = item.descriptor.clone();
                let event = finish_tool(&address, item, outcome, descriptor, final_output);
                item.completed = Some(signature);
                events.push(event);
            }
        } else if let Some(update) = normalize_checklist_update(method, params) {
            self.replay_sensitive = true;
            events.push(AdapterActivity::Turn {
                thread_id: address.thread_id.clone(),
                turn_id: address.turn_id.clone(),
                event: TurnMetadataEvent::ChecklistUpdated(update),
            });
        }
        for native in normalize_agent_lifecycle(method, params).map_err(|_| protocol_error())? {
            let Some(parent) = native
                .parent_thread_id
                .as_ref()
                .and_then(|parent| self.threads.get(parent))
                .cloned()
            else {
                return Err(protocol_error().into());
            };
            let pending_key = (
                address.turn_id.clone(),
                pointer_string(params, &["/itemId", "/item_id", "/item/id"])
                    .ok_or_else(protocol_error)?,
            );
            let parent_agent_id = native
                .parent_thread_id
                .as_ref()
                .and_then(|thread| self.agents.get(thread))
                .cloned();
            let delegation = AgentDelegation {
                parent_thread_id: address.thread_id.clone(),
                parent_turn_id: address.turn_id.clone(),
                parent_item_id: self
                    .items
                    .get(&(
                        address.turn_id.clone(),
                        pending_key.1.clone(),
                        ItemPart::Tool,
                    ))
                    .map(|item| item.id.clone()),
            };
            let Some(thread) = native.provider_thread_id else {
                if !native.starts_child {
                    return Err(protocol_error().into());
                }
                if let Entry::Vacant(e) = self.pending_agents.entry(pending_key) {
                    let agent_id =
                        forge_provider_api::AgentId::new(uuid::Uuid::new_v4().to_string())
                            .expect("UUID is nonempty");
                    e.insert(agent_id.clone());
                    events.push(AdapterActivity::Agent {
                        agent_id,
                        event: AgentEvent::Lifecycle {
                            event: AgentLifecycleEvent::Started {
                                agent: AgentDescription {
                                    parent_agent_id,
                                    delegation: Some(delegation),
                                    thread_id: None,
                                    definition: None,
                                    nickname: None,
                                    task: native.task,
                                }.into(),
                                state: AgentActiveState::Starting,
                            },
                        },
                    });
                }
                continue;
            };
            let pending = self.pending_agents.remove(&pending_key);
            let first = !self.agents.contains_key(&thread);
            let first_lifecycle = first && pending.is_none();
            if first && !native.starts_child {
                return Err(protocol_error().into());
            }
            let agent_id = self
                .agents
                .entry(thread.clone())
                .or_insert_with(|| {
                    pending.unwrap_or_else(|| {
                        forge_provider_api::AgentId::new(uuid::Uuid::new_v4().to_string())
                            .expect("UUID is nonempty")
                    })
                })
                .clone();
            let child_owner = parent.child(&agent_id).map_err(|_| protocol_error())?;
            self.admit_thread(&thread, &child_owner)?;
            let pending_child = self.pending_child.remove(&thread).unwrap_or_default();
            let delegation = self
                .delegations
                .entry(thread.clone())
                .or_insert(delegation)
                .clone();
            let description = AgentDescription {
                parent_agent_id,
                delegation: Some(delegation),
                thread_id: Some(child_owner.clone()),
                definition: None,
                nickname: None,
                task: native.task,
            };
            let lifecycle = match native.status {
                NativeAgentStatus::Active(state) if first_lifecycle => {
                    AgentLifecycleEvent::Started {
                        agent: description.into(),
                        state,
                    }
                }
                NativeAgentStatus::Active(state) => AgentLifecycleEvent::Updated {
                    agent: description.into(),
                    state,
                },
                NativeAgentStatus::Finished(outcome) => AgentLifecycleEvent::Finished {
                    agent: description.into(),
                    outcome,
                },
            };
            events.push(AdapterActivity::Agent {
                agent_id: agent_id.clone(),
                event: AgentEvent::Lifecycle { event: lifecycle },
            });
            if first {
                events.push(AdapterActivity::Agent {
                    agent_id,
                    event: AgentEvent::ConversationResolved {
                        thread_id: child_owner.clone(),
                    },
                });
            }
            for pending in pending_child {
                events.extend(self.activities(&pending, workspace)?);
            }
        }
        Ok(events)
    }

    /// Admit immutable text types and reject conflicting final snapshots or post-completion deltas.
    fn message(
        &mut self,
        address: &TurnAddress,
        native: String,
        part: ItemPart,
        start: ItemStart,
        observation: NativeTextObservation<'_>,
        events: &mut Vec<AdapterActivity>,
    ) -> Result<()> {
        let (text, completed) = match observation {
            NativeTextObservation::Progress(text) => (text, false),
            NativeTextObservation::Completed(text) => (text, true),
        };
        let key = (address.turn_id.clone(), native, part);
        if self.abandoned_drafts.contains(&key) {
            return Ok(());
        }
        let incoming = match &start {
            ItemStart::UserMessage(_) => NativeItemKind::UserMessage,
            ItemStart::AgentMessage(message) => NativeItemKind::AgentMessage(message.classification),
            ItemStart::Reasoning(_) => NativeItemKind::Reasoning,
            ItemStart::CommandExecution(_) | ItemStart::FileChange(_) | ItemStart::ToolCall(_) => {
                unreachable!("message observation requires a message start")
            }
        };
        let item = match self.items.entry(key) {
            Entry::Vacant(entry) => {
                if self.terminal.contains_key(&address.turn_id) {
                    return Err(protocol_error().into());
                }
                let item = entry.insert(NativeItem {
                    id: new_item_id(),
                    kind: incoming,
                    text: String::new(),
                    completed: None,
                    lifetime: NativeItemLifetime::Foreground,
                    descriptor: None,
                    changes: Default::default(),
                });
                events.push(item_event(address, &item.id, ItemEvent::Started(start)));
                item
            }
            Entry::Occupied(entry) => {
                let item = entry.into_mut();
                let same_kind = matches!(
                    (item.kind, incoming),
                    (NativeItemKind::UserMessage, NativeItemKind::UserMessage)
                        | (NativeItemKind::AgentMessage(_), NativeItemKind::AgentMessage(_))
                        | (NativeItemKind::Reasoning, NativeItemKind::Reasoning)
                );
                if !same_kind {
                    return Err(protocol_error().into());
                }
                if let (
                    NativeItemKind::AgentMessage(old),
                    NativeItemKind::AgentMessage(incoming),
                ) = (&mut item.kind, incoming)
                    && incoming != MessageClassification::Unclassified
                    && incoming != *old
                {
                    if *old != MessageClassification::Unclassified || item.completed.is_some() {
                        return Err(protocol_error().into());
                    }
                    *old = incoming;
                    events.push(item_event(
                        address,
                        &item.id,
                        ItemEvent::Message {
                            event: MessageItemEvent::Classified(incoming),
                        },
                    ));
                }
                if item.completed.is_some() {
                    if completed && text.is_some_and(|text| text == item.text) {
                        return Ok(());
                    }
                    return Err(protocol_error().into());
                }
                item
            }
        };
        if completed {
            if let Some(text) = text {
                item.text = text.to_owned();
            }
            events.push(finish_message(address, item, MessageOutcome::Completed));
        } else if let Some(text) = text {
            item.text.push_str(text);
            events.push(item_event(
                address,
                &item.id,
                ItemEvent::Message {
                    event: MessageItemEvent::Delta(text.to_owned()),
                },
            ));
        }
        Ok(())
    }
}

/// Distinguish a native text delta from an authoritative final snapshot.
enum NativeTextObservation<'a> {
    Progress(Option<&'a str>),
    Completed(Option<&'a str>),
}

/// Distinguish native unified-exec yield evidence from exit and unsupported output shapes.
enum NativeExecReply<'a> {
    Yielded { process_id: &'a str },
    Exited,
    Unknown,
}

/// Parse only the pinned native generated header, never command output after its Output delimiter.
fn native_exec_reply(output: &str) -> Result<NativeExecReply<'_>> {
    let Some((header, _)) = output.split_once("\nOutput:\n") else {
        return Ok(NativeExecReply::Unknown);
    };
    let mut lines = header.lines().peekable();
    if lines
        .peek()
        .is_some_and(|line| line.starts_with("Chunk ID: "))
    {
        lines.next();
    }
    let Some(wall_time) = lines
        .next()
        .and_then(|line| line.strip_prefix("Wall time: "))
        .and_then(|value| value.strip_suffix(" seconds"))
    else {
        return Ok(NativeExecReply::Unknown);
    };
    if !wall_time
        .parse::<f64>()
        .is_ok_and(|value| value.is_finite() && value >= 0.0)
    {
        return Ok(NativeExecReply::Unknown);
    }
    let mut process = None;
    let mut exited = false;
    for line in lines {
        if let Some(id) = line.strip_prefix("Process running with session ID ") {
            if id.is_empty()
                || !id.bytes().all(|byte| byte.is_ascii_digit())
                || process.replace(id).is_some()
            {
                return Err(protocol_error().into());
            }
        } else if let Some(code) = line.strip_prefix("Process exited with code ") {
            if exited || code.parse::<i32>().is_err() {
                return Err(protocol_error().into());
            }
            exited = true;
        } else if let Some(count) = line.strip_prefix("Original token count: ") {
            if count.parse::<u64>().is_err() {
                return Err(protocol_error().into());
            }
        } else {
            return Ok(NativeExecReply::Unknown);
        }
    }
    Ok(match process {
        Some(process_id) => NativeExecReply::Yielded { process_id },
        None if exited => NativeExecReply::Exited,
        None => NativeExecReply::Unknown,
    })
}

/// Allocate an opaque host item identity independently of native strings and derived reasoning keys.
fn new_item_id() -> ItemId {
    ItemId::new(uuid::Uuid::new_v4().to_string()).expect("UUID is nonempty")
}

/// Address one typed update at its immutable host item owner.
fn item_event(address: &TurnAddress, item_id: &ItemId, event: ItemEvent) -> AdapterActivity {
    AdapterActivity::Item {
        thread_id: address.thread_id.clone(),
        turn_id: address.turn_id.clone(),
        item_id: item_id.clone(),
        event,
    }
}

impl CodexNormalization {
    /// End the agent messages a turn is still streaming when a user message joins that turn.
    ///
    /// A user message that arrives during a turn is a steer. Codex abandons the draft it was
    /// streaming, never records it, and answers again from the start, so the draft ends
    /// interrupted when the steer is delivered rather than when the turn ends; the transcript
    /// hides an interrupted response. The turn's opening message arrives before any answer,
    /// so it ends nothing.
    fn abandon_streaming_drafts(
        &mut self,
        address: &TurnAddress,
        events: &mut Vec<AdapterActivity>,
    ) {
        for (key, item) in &mut self.items {
            if key.0 == address.turn_id
                && item.completed.is_none()
                && matches!(item.kind, NativeItemKind::AgentMessage(_))
            {
                events.push(finish_message(address, item, MessageOutcome::Interrupted));
                self.abandoned_drafts.insert(key.clone());
            }
        }
    }
}

/// Freeze partial or final text while retaining the admitted message representation.
fn finish_message(
    address: &TurnAddress,
    item: &mut NativeItem,
    outcome: MessageOutcome,
) -> AdapterActivity {
    let completion = MessageCompletion {
        text: item.text.clone().into(),
        outcome,
    };
    item.completed = Some(item.text.clone());
    let completion = match item.kind {
        NativeItemKind::UserMessage => ItemCompletion::UserMessage(completion),
        NativeItemKind::AgentMessage(_) => ItemCompletion::AgentMessage(completion),
        NativeItemKind::Reasoning => ItemCompletion::Reasoning(completion),
        NativeItemKind::Tool(_) => {
            unreachable!("text completion only applies to message items")
        }
    };
    item_event(address, &item.id, ItemEvent::Completed(completion))
}

/// Freeze actual native tool outcome and all independently observed final snapshots.
fn finish_tool(
    address: &TurnAddress,
    item: &mut NativeItem,
    outcome: ToolOutcome,
    descriptor: Option<forge_provider_api::tool::ToolDescriptor>,
    output: Option<String>,
) -> AdapterActivity {
    let completion = forge_provider_api::tool::ToolCompletion {
        outcome,
        descriptor,
        output,
        changes: std::mem::take(&mut item.changes),
    };
    item.completed = Some(String::new());
    let completion = match item.kind {
        NativeItemKind::Tool(NativeToolKind::Command) => ItemCompletion::CommandExecution(completion),
        NativeItemKind::Tool(NativeToolKind::FileChange) => ItemCompletion::FileChange(completion),
        NativeItemKind::Tool(NativeToolKind::ToolCall) => ItemCompletion::ToolCall(completion),
        NativeItemKind::UserMessage | NativeItemKind::AgentMessage(_) | NativeItemKind::Reasoning => {
            unreachable!("tool completion only applies to tool items")
        }
    };
    item_event(address, &item.id, ItemEvent::Completed(completion))
}

/// Capture the native observation time before cleanup or delayed publication.
fn timestamp() -> i64 {
    let elapsed = std::time::SystemTime::now()
        .duration_since(std::time::UNIX_EPOCH)
        .unwrap_or_default();
    i64::try_from(elapsed.as_millis()).unwrap_or(i64::MAX)
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;

    /// Resolve in-turn compaction through its native turn even when the thread has older turns.
    #[test]
    fn compaction_keeps_the_native_turn_owner() -> Result<()> {
        let thread = forge_provider_api::testing::root_thread("session");
        let mut normalization = CodexNormalization::default();
        normalization.admit_turn(
            "native",
            "previous",
            &InvocationScope::new(thread.clone(), "one"),
        )?;
        let owner =
            normalization.admit_turn("native", "current", &InvocationScope::new(thread, "two"))?;
        for method in ["item/started", "item/completed"] {
            let event = normalization.activities(
                &json!({"method":method, "params":{
                    "threadId":"native", "turnId":"current",
                    "item":{"type":"contextCompaction","id":"compaction"}
                }}),
                "",
            )?;
            assert_eq!(
                normalization.activity_address(&event[0]),
                Some(owner.clone())
            );
        }
        let event = normalization.activities(
            &json!({"method":"item/completed", "params":{
                "threadId":"native", "item":{"type":"contextCompaction","id":"unscoped"}
            }}),
            "",
        )?;
        assert_eq!(normalization.activity_address(&event[0]), None);
        Ok(())
    }

    /// Refine an admitted message in place and reject conflicting terminal replays.
    #[test]
    fn retained_message_refines_once_and_checks_terminal_replay() -> Result<()> {
        let scope =
            InvocationScope::new(forge_provider_api::testing::root_thread("session"), "one");
        let mut normalization = CodexNormalization::default();
        normalization.admit_turn("native", "turn", &scope)?;
        let notification = |method: &str, phase: Option<&str>, text: Option<&str>| {
            json!({"method":method,"params":{"threadId":"native","turnId":"turn",
                "item":{"type":"agentMessage","id":"message","phase":phase,"text":text}}})
        };

        let started = normalization.activities(&notification("item/started", None, None), "")?;
        let [AdapterActivity::Item {
            item_id,
            event: ItemEvent::Started(ItemStart::AgentMessage(start)),
            ..
        }] = started.as_slice()
        else {
            panic!("first observation admits one message: {started:?}");
        };
        assert_eq!(start.classification, MessageClassification::Unclassified);

        let refined = normalization.activities(
            &notification("item/started", Some("commentary"), None),
            "",
        )?;
        assert!(matches!(refined.as_slice(), [AdapterActivity::Item {
            item_id: refined_id,
            event: ItemEvent::Message {
                event: MessageItemEvent::Classified(MessageClassification::Known(
                    AgentMessageRole::Commentary,
                )),
            },
            ..
        }] if refined_id == item_id));

        let completion = notification("item/completed", Some("commentary"), Some("authoritative"));
        let completed = normalization.activities(&completion, "")?;
        assert!(matches!(completed.as_slice(), [AdapterActivity::Item {
            item_id: completed_id,
            event: ItemEvent::Completed(ItemCompletion::AgentMessage(message)),
            ..
        }] if completed_id == item_id && message.text.as_str() == "authoritative"));
        assert!(normalization.activities(&completion, "")?.is_empty());
        assert!(normalization
            .activities(&notification("item/completed", Some("final_answer"), Some("authoritative")), "")
            .is_err());
        assert!(normalization.activities(&completion, "")?.is_empty());
        Ok(())
    }

    /// Sparse output keeps the original descriptor and final output replaces all earlier text.
    #[test]
    fn tool_output_delta_retains_descriptor_and_terminal_output_is_authoritative() -> Result<()> {
        let scope =
            InvocationScope::new(forge_provider_api::testing::root_thread("session"), "one");
        let mut normalization = CodexNormalization::default();
        normalization.admit_turn("native", "turn", &scope)?;
        let start = normalization.activities(
            &json!({"method":"item/started","params":{"threadId":"native","turnId":"turn",
                "item":{"type":"commandExecution","id":"shell","command":"echo old","cwd":".",
                    "status":"inProgress"}}}),
            "",
        )?;
        let [AdapterActivity::Item {
            item_id: original,
            event: ItemEvent::Started(ItemStart::CommandExecution(descriptor)),
            ..
        }, AdapterActivity::Item {
            event: ItemEvent::Tool { event: ToolItemEvent::ExecutionStarted },
            ..
        }] = start.as_slice() else {
            panic!("expected command start and execution timing, got {start:?}");
        };

        let delta = normalization.activities(
            &json!({"method":"item/commandExecution/outputDelta","params":{
                "threadId":"native","turnId":"turn","itemId":"shell","delta":"old"}}),
            "",
        )?;
        assert!(matches!(delta.as_slice(), [AdapterActivity::Item {
            item_id,
            event: ItemEvent::Tool { event: ToolItemEvent::Output(TextUpdate::Append(text)) },
            ..
        }] if item_id == original && text == "old"), "{delta:?}");

        let terminal = json!({"method":"item/completed","params":{"threadId":"native",
            "turnId":"turn","item":{"type":"commandExecution","id":"shell","status":"completed",
                "aggregatedOutput":""}}});
        let completed = normalization.activities(&terminal, "")?;
        assert!(matches!(completed.as_slice(), [
            AdapterActivity::Item {
                item_id: replacement,
                event: ItemEvent::Tool { event: ToolItemEvent::Output(TextUpdate::Replace(text)) },
                ..
            },
            AdapterActivity::Item {
                item_id,
                event: ItemEvent::Completed(ItemCompletion::CommandExecution(completion)),
                ..
            },
        ] if replacement == original && item_id == original && text.is_empty()
            && completion.descriptor.as_ref() == Some(descriptor)
            && completion.output.as_deref() == Some("")), "{completed:?}");
        assert!(normalization.activities(&terminal, "")?.is_empty());
        Ok(())
    }

    /// Codex abandons the answer it is streaming when a steer reaches the turn and never
    /// records it, so the steer's native user message ends that draft as interrupted at once,
    /// and a late fragment of the abandoned draft is ignored rather than rejected.
    #[tokio::test]
    async fn a_delivered_steer_interrupts_the_streaming_draft() -> Result<()> {
        let scope =
            InvocationScope::new(forge_provider_api::testing::root_thread("session"), "one");
        let mut normalization = CodexNormalization::default();
        normalization.admit_turn("native", "turn", &scope)?;
        let mut output = CodexOutput::default();
        for notification in [
            json!({"method":"item/started","params":{"threadId":"native","turnId":"turn",
                "item":{"type":"agentMessage","id":"draft","phase":"final_answer","text":""}}}),
            json!({"method":"item/agentMessage/delta","params":{"threadId":"native",
                "turnId":"turn","itemId":"draft","delta":"A Bloom filter answers"}}),
            json!({"method":"item/started","params":{"threadId":"native","turnId":"turn",
                "item":{"type":"userMessage","id":"steer",
                    "content":[{"type":"text","text":"Also mention the word anchor once."}]}}}),
            json!({"method":"item/agentMessage/delta","params":{"threadId":"native",
                "turnId":"turn","itemId":"draft","delta":" a narrow question"}}),
        ] {
            normalization
                .normalize(&notification, &mut output, None, "")
                .await?;
        }
        let interrupted = output
            .event
            .iter()
            .filter(|event| {
                matches!(event, AdapterActivity::Item {
                    event: ItemEvent::Completed(ItemCompletion::AgentMessage(MessageCompletion {
                        outcome: MessageOutcome::Interrupted,
                        text,
                    })),
                    ..
                } if text.as_str() == "A Bloom filter answers")
            })
            .count();
        assert_eq!(interrupted, 1, "{:#?}", output.event);
        Ok(())
    }

    /// Codex reports a sampling request it is about to retry with `willRetry`, and that error
    /// does not interrupt the turn; only an error Codex will not retry belongs to the turn.
    #[test]
    fn only_an_error_codex_will_not_retry_is_attributed_to_the_turn() -> Result<()> {
        let scope =
            InvocationScope::new(forge_provider_api::testing::root_thread("session"), "one");
        let mut normalization = CodexNormalization::default();
        let address = normalization.admit_turn("native", "turn", &scope)?;
        let stream_error = |will_retry: bool| {
            json!({"method":"error","params":{"threadId":"native","turnId":"turn",
                "willRetry":will_retry,"error":{"message":"stream disconnected",
                    "codexErrorInfo":{"responseStreamDisconnected":{"httpStatusCode":null}}}}})
        };
        let retried = normalization.activities(&stream_error(true), "")?;
        assert!(retried.is_empty(), "{retried:#?}");
        let terminal = normalization.activities(&stream_error(false), "")?;
        assert!(
            matches!(terminal.as_slice(), [AdapterActivity::Turn {
                thread_id,
                turn_id,
                event: TurnMetadataEvent::Error { error },
            }] if thread_id == &address.thread_id
                && turn_id == &address.turn_id
                && error.kind() == ProviderFailureKind::Transport),
            "{terminal:#?}"
        );
        Ok(())
    }

    /// Only successful reported command reads produce instruction activity at their admitted turn.
    #[tokio::test]
    async fn instruction_reads_follow_reported_commands_and_original_owners() -> Result<()> {
        let scope =
            InvocationScope::new(forge_provider_api::testing::root_thread("session"), "one");
        let mut normalization = CodexNormalization::default();
        let address = normalization.admit_turn("native", "turn", &scope)?;
        let workspace = tempfile::tempdir()?;
        let workspace = workspace.path().to_string_lossy().into_owned();
        let mut output = CodexOutput::default();
        for (native_id, path, status, exit_code) in [
            ("ordinary", "README.md", "completed", 0),
            ("failed", "AGENTS.md", "failed", 1),
            ("instruction", "nested/AGENTS.md", "completed", 0),
        ] {
            for method in ["item/started", "item/completed"] {
                let completed = method == "item/completed";
                normalization.normalize(&json!({
                    "method":method,"params":{"threadId":"native","turnId":"turn","item":{
                        "type":"commandExecution","id":native_id,"command":format!("cat {path}"),
                        "cwd":workspace,"status":if completed {status} else {"inProgress"},
                        "exitCode":if completed {Some(exit_code)} else {None}
                    }}
                }), &mut output, None, &workspace).await?;
            }
        }
        let reads = output
            .event
            .iter()
            .filter_map(|event| match event {
                AdapterActivity::Turn {
                    thread_id,
                    turn_id,
                    event: TurnMetadataEvent::InstructionRead(read),
                } => {
                    assert_eq!(thread_id, &address.thread_id);
                    assert_eq!(turn_id, &address.turn_id);
                    Some(read)
                }
                _ => None,
            })
            .collect::<Vec<_>>();
        assert_eq!(reads.len(), 1);
        assert_eq!(reads[0].file_name, "AGENTS.md");
        assert_eq!(
            std::path::Path::new(&reads[0].path),
            std::path::Path::new(&workspace).join("nested/AGENTS.md")
        );
        Ok(())
    }

    /// Trust only generated header lifetime evidence for the exact original unified-exec call and process.
    #[test]
    fn raw_yield_evidence_checks_owner_process_and_ignores_stdout_spoofing() -> Result<()> {
        for (reported_process, stdout_spoof, expected) in [
            ("42", false, true),
            ("99", false, false),
            ("42", true, false),
        ] {
            let scope =
                InvocationScope::new(forge_provider_api::testing::root_thread("session"), "one");
            let mut normalization = CodexNormalization::default();
            let address = normalization.admit_turn("native", "turn", &scope)?;
            normalization.activities(&json!({"method":"item/started","params":{"threadId":"native","turnId":"turn","item":{"type":"commandExecution","id":"command","command":"server","status":"inProgress","source":"unifiedExecStartup","processId":"42"}}}), "")?;
            let output = if stdout_spoof {
                "Wall time: 0.0100 seconds\nProcess exited with code 0\nOutput:\nProcess running with session ID 42".to_owned()
            } else {
                format!(
                    "Chunk ID: native-chunk\nWall time: 0.0100 seconds\nProcess running with session ID {reported_process}\nOriginal token count: 2\nOutput:\nready"
                )
            };
            let result = normalization.activities(&json!({"method":"rawResponseItem/completed","params":{"threadId":"native","turnId":"turn","item":{"type":"function_call_output","call_id":"command","output":output}}}), "");
            assert_eq!(normalization.has_pending_background_tools(), expected);
            assert_eq!(result.is_ok(), reported_process == "42");
            normalization.activities(&json!({"method":"turn/completed","params":{"threadId":"native","turn":{"id":"turn","status":"interrupted"}}}), "")?;
            assert_eq!(
                normalization.has_unresolved_sessions(&address),
                !expected && !stdout_spoof
            );
        }
        Ok(())
    }
}
