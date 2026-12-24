use crate::events::decode::CodexDecodeError;
use crate::events::decode::*;
use crate::events::notice::{self, Notice, ReviewFinished, ReviewStatus};
use crate::events::retry::Failure;
use forge_provider_api::compaction::CompactionResult;
use forge_provider_runtime::error::now_ms;

use crate::transport::protocol::NativeMessage;
use forge_provider_api::*;
use serde::Deserialize;
use std::collections::HashMap;

mod commands;
mod messages;
mod tools;
mod turn_end;
mod usage;

use tools::finish_tool;

type Result<T> = std::result::Result<T, CodexDecodeError>;

#[derive(Debug, thiserror::Error)]
#[error("Codex protocol invariant failed: {diagnostic}")]
struct ProtocolViolationError {
    diagnostic: &'static str,
}

/// Classify terminal status once for transcript and retained native execution.
pub(crate) fn terminal_outcome(
    turn: &NativeTurn<'_>,
    failure: Option<&Failure<'_>>,
) -> forge_provider_api::turn::TurnOutcome {
    use forge_provider_api::turn::{TurnEndReason, TurnOutcome};
    match turn.status.text() {
        Some("completed") => TurnOutcome::Completed {
            stop_reason: TurnEndReason::Normal,
        },
        Some("interrupted" | "cancelled") => TurnOutcome::Interrupted,
        Some("failed") => TurnOutcome::Failed {
            error: ProviderOperationError::new(
                ProviderOperation::TurnStart,
                failure.map_or(ProviderErrorKind::Unknown, Failure::terminal_kind),
            )
            .at_phase(ProviderPhase::Observation, FailureDisposition::Uncertain),
            retry: forge_provider_api::turn::RetryDecision::NotAllowed,
        },
        Some(_) | None => TurnOutcome::Unknown,
    }
}

/// Validate every supplied spelling of one native error identity before resolving ownership.
fn error_identity<const N: usize>(
    fields: [NativeField<'_>; N],
) -> std::result::Result<Option<String>, ProviderError> {
    let mut identity = None;
    for field in fields {
        match field {
            NativeField::Absent | NativeField::Null => {}
            NativeField::Text(value) if !value.trim().is_empty() => {
                if identity.is_some_and(|retained| retained != value) {
                    return Err(protocol_error(
                        "native error contains conflicting thread identities",
                    ));
                }
                identity = Some(value);
            }
            NativeField::Text(_) | NativeField::Invalid(_) => {
                return Err(protocol_error(
                    "native error contains an empty or malformed identity",
                ));
            }
        }
    }
    Ok(identity.map(str::to_owned))
}

/// Keep the method on malformed parameters so required turn and item events still fail validation.
fn addressed_notice(message: &NativeMessage) -> (&str, NativeAddress<'_>) {
    (
        &message.method,
        NativeAddress::deserialize(&message.params).unwrap_or_default(),
    )
}

#[derive(Deserialize)]
#[serde(untagged)]
enum ErrorDetails<'a> {
    Nested {
        #[serde(borrow)]
        error: Observation<Failure<'a>>,
    },
    Direct(#[serde(borrow)] Failure<'a>),
}

#[derive(Deserialize)]
#[serde(rename_all = "camelCase")]
struct RetryNotice {
    will_retry: bool,
}

struct NativeFailure<'a> {
    details: Option<Failure<'a>>,
    will_retry: bool,
}

impl<'a> NativeFailure<'a> {
    fn from_message(message: &'a NativeMessage) -> Self {
        let details =
            ErrorDetails::deserialize(&message.params)
                .ok()
                .and_then(|notice| match notice {
                    ErrorDetails::Nested { error } => error.known(),
                    ErrorDetails::Direct(error) => Some(error),
                });
        let will_retry =
            RetryNotice::deserialize(&message.params).is_ok_and(|notice| notice.will_retry);
        Self {
            details,
            will_retry,
        }
    }
}

pub(crate) fn protocol_error(diagnostic: &'static str) -> ProviderError {
    ProviderError::from_failure(
        ProviderOperationError::new(ProviderOperation::TurnStart, ProviderErrorKind::Protocol)
            .at_phase(ProviderPhase::Observation, FailureDisposition::Uncertain),
        Some(diagnostic.to_owned()),
    )
    .with_source(ProtocolViolationError { diagnostic })
}

/// Describe the rejected data without displaying native values from decoder errors.
pub(crate) fn safe_diagnostic(error: &CodexDecodeError) -> &'static str {
    match error {
        CodexDecodeError::Json(error) => match error.classify() {
            serde_json::error::Category::Io => "Codex event JSON read failed",
            serde_json::error::Category::Syntax => "Codex event contains invalid JSON syntax",
            serde_json::error::Category::Data => "Codex event fields do not match the expected schema",
            serde_json::error::Category::Eof => "Codex event ended before its JSON value was complete",
        },
        CodexDecodeError::CollaborationItem(_) => "Codex collaboration item has invalid fields",
        CodexDecodeError::ToolStatus(_) => "Codex reported an unsupported tool status",
        CodexDecodeError::Provider(provider) => provider
            .attached_sources()
            .into_iter()
            .find_map(|source| source.downcast_ref::<ProtocolViolationError>())
            .map_or("Codex event rejected during provider validation", |violation| violation.diagnostic),
    }
}

/// Keep the original normalized reason when a decoder wraps a provider rejection.
pub(crate) fn decode_failure(error: CodexDecodeError) -> ProviderError {
    match error {
        CodexDecodeError::Provider(error) => error,
        other => protocol_error(safe_diagnostic(&other)).with_source(other),
    }
}

/// Preserve the admitted turn and report only the rejected observation, without native values.
pub(crate) fn observation_warning(address: &TurnAddress, detail: &'static str) -> AdapterActivity {
    AdapterActivity::Warning(ProviderWarning {
        severity: ProviderNoticeSeverity::Warning,
        scope: WarningScope::Turn {
            thread_id: address.thread_id.clone(),
            turn_id: address.turn_id.clone(),
        },
        kind: ProviderWarningKind::NativeNotice { category: ProviderErrorKind::Protocol },
        message: SanitizedMessage::new(detail).expect("static warning is nonempty"),
    })
}

/// Map native protocol identities to normalized host objects under exact retained owners.
#[derive(Default)]
pub struct CodexNormalization {
    pub(crate) instructions: forge_provider_runtime::instructions::InstructionTracker,
    scope: Option<EventScope>,
    threads: HashMap<String, ThreadId>,
    turns: HashMap<(String, String), TurnAddress>,
    items: HashMap<(TurnId, String, ItemPart), NativeItem>,
    /// Native `(thread, turn)` cycles that carried a host session operation, such as
    /// manual compaction. They own no host invocation, so late notifications for them
    /// contribute only thread-level facts.
    operation_turns: std::collections::HashSet<(String, String)>,
    terminal: HashMap<TurnId, (forge_provider_api::turn::TurnOutcome, i64)>,
    usage: usage::TurnUsage,
    models: HashMap<TurnId, ModelId>,
    unresolved_commands: std::collections::HashSet<TurnId>,
    /// Host answers that refused approvals, by host turn and native item. Codex reports an
    /// item as declined whether the host denied or cancelled its approval, and its decline
    /// reply has no reason field, so the declined item reports the answer retained here.
    approval_refusals: HashMap<(TurnId, String), ApprovalRefusal>,
    reported_event_types: std::collections::HashSet<String>,
    compactions: HashMap<(String, String), (String, CompactionState)>,
    /// Agent messages a delivered steer ended. Codex drops such a draft from its thread
    /// and may still send a fragment it had queued, which is ignored.
    abandoned_drafts: std::collections::HashSet<(TurnId, String, ItemPart)>,
    pub replay_sensitive: bool,
}

/// Name how the host answered an approval that it did not allow.
#[derive(Clone, Debug)]
pub(crate) enum ApprovalRefusal {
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
pub(crate) struct BackgroundItemAddress {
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

struct NativeItem {
    id: ItemId,
    kind: NativeItemKind,
    text: String,
    completed: Option<String>,
    tool_outcome: Option<ToolOutcome>,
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
    fn new(kind: NativeItemKind) -> Self {
        Self {
            id: ItemId::new(uuid::Uuid::new_v4().to_string()).expect("UUID is nonempty"),
            kind,
            text: String::new(),
            completed: None,
            tool_outcome: None,
            lifetime: NativeItemLifetime::Foreground,
            descriptor: None,
            changes: Default::default(),
        }
    }

    fn background(&mut self, address: &TurnAddress) -> AdapterActivity {
        self.lifetime = NativeItemLifetime::Background;
        item_event(address, &self.id, ItemEvent::Tool { event: ToolItemEvent::Backgrounded })
    }

    /// Report whether Forge closed this tool itself, at turn end or background
    /// teardown, rather than from a native terminal snapshot. Native completions
    /// record their non-empty JSON signature; `finish_tool` records an empty one.
    fn has_synthetic_finish(&self) -> bool {
        self.completed.as_deref() == Some("") && matches!(self.kind, NativeItemKind::Tool(_))
    }
}

impl CodexNormalization {
    /// Bind the next admitted operation without reassigning retained native objects.
    pub fn bind(&mut self, scope: Option<impl Into<EventScope>>) {
        self.scope = scope.map(Into::into);
        self.replay_sensitive = false;
    }

    /// Register a positively established native thread with its independent host owner.
    pub(crate) fn admit_thread(
        &mut self,
        native: &str,
        owner: &ThreadId,
    ) -> std::result::Result<(), ProviderError> {
        if native.trim().is_empty() || self.threads.get(native).is_some_and(|old| old != owner) {
            return Err(protocol_error(
                "native thread identity is empty or already belongs to another host thread",
            ));
        }
        self.threads.insert(native.to_owned(), owner.clone());
        Ok(())
    }

    /// Allocate one host turn identity for the acknowledged native response cycle.
    pub(crate) fn admit_turn(
        &mut self,
        thread: &str,
        native_turn: &str,
        scope: &InvocationScope,
    ) -> std::result::Result<TurnAddress, ProviderError> {
        self.admit_thread(thread, &scope.thread_id)?;
        if native_turn.trim().is_empty() {
            return Err(protocol_error("native turn identity is empty"));
        }
        let key = (thread.to_owned(), native_turn.to_owned());
        if let Some(old) = self.turns.get(&key) {
            if &old.scope != scope {
                return Err(protocol_error(
                    "native turn was admitted under a different host invocation",
                ));
            }
            return Ok(old.clone());
        }
        let address = TurnAddress {
            scope: scope.clone(),
            thread_id: scope.thread_id.clone(),
            turn_id: scope.turn_id.clone(),
        };
        self.turns.insert(key, address.clone());
        Ok(address)
    }

    /// Resolve the host item admitted for one native tool call in a host turn.
    ///
    /// Native callbacks such as approvals name the native item ID only. Codex announces each
    /// item before requesting its approval, so the item is admitted by then; a callback that
    /// names an unadmitted item resolves to `None`.
    pub(crate) fn tool_item_id(&self, turn_id: &TurnId, native_item_id: &str) -> Option<ItemId> {
        self.items
            .get(&(turn_id.clone(), native_item_id.to_owned(), ItemPart::Tool))
            .map(|item| item.id.clone())
    }

    /// Retain how the host refused a native item's approval until Codex reports the item declined.
    pub(crate) fn approval_refusal_record(
        &mut self,
        turn_id: &TurnId,
        native_item_id: &str,
        refusal: ApprovalRefusal,
    ) {
        self.approval_refusals
            .insert((turn_id.clone(), native_item_id.to_owned()), refusal);
    }

    /// Identify a native turn that a host session operation, not an invocation, owns.
    fn operation_turn(&self, params: &NativeAddress<'_>) -> bool {
        let Some(thread) = params.primary_thread() else {
            return false;
        };
        first_identity(params.turn_fields())
            .is_some_and(|turn| self.operation_turns.contains(&(thread, turn)))
    }

    /// Identify a compaction item by the bound host operation when it compacts that
    /// operation's thread, so host attempt and native progress settle one record.
    fn compaction_id(
        &self,
        thread: &ThreadId,
        params: &NativeAddress<'_>,
    ) -> std::result::Result<String, ProviderError> {
        if let Some(EventScope::SessionOperation {
            thread_id: owner,
            operation_id,
        }) = &self.scope
            && owner == thread
        {
            return Ok(operation_id.as_str().to_owned());
        }
        params
            .item
            .as_ref()
            .and_then(|item| first_identity([item.id]))
            .ok_or_else(|| protocol_error("compaction notification has no native item identity"))
    }

    /// Require a live callback to name the exact admitted invocation.
    pub(crate) fn validate_callback(
        &self,
        params: &NativeAddress<'_>,
        scope: &InvocationScope,
    ) -> std::result::Result<(), ProviderError> {
        let thread = error_identity(params.thread_fields())?
            .ok_or_else(|| protocol_error("callback omitted its native thread identity"))?;
        let turn = error_identity(params.turn_fields())?
            .ok_or_else(|| protocol_error("callback omitted its native turn identity"))?;
        let address = self
            .turns
            .get(&(thread.clone(), turn))
            .ok_or_else(|| protocol_error("callback references a turn that was never admitted"))?;
        if &address.scope != scope || self.terminal.contains_key(&address.turn_id) {
            return Err(protocol_error(
                "callback does not belong to the active invocation or targets a completed turn",
            ));
        }
        Ok(())
    }

    /// Get the native terminal outcome retained before any provider collection waits.
    pub(crate) fn terminal_evidence(
        &self,
        address: &TurnAddress,
    ) -> Option<(forge_provider_api::turn::TurnOutcome, i64)> {
        self.terminal.get(&address.turn_id).copied()
    }

    /// Publish a newly confirmed model under the original turn while deduplicating identical replay.
    pub(crate) fn resolve_model(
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
    pub(crate) fn has_unresolved_commands(&self, address: &TurnAddress) -> bool {
        self.unresolved_commands.contains(&address.turn_id)
    }

    /// Get identified accounting retained for the original response cycle.
    pub(crate) fn final_usage(&self, address: &TurnAddress) -> Vec<TurnUsageReport> {
        self.usage.reports(&address.turn_id)
    }

    /// Resolve a normalized activity to its retained native owner's writer scope.
    pub(crate) fn activity_address(&self, activity: &AdapterActivity) -> Option<TurnAddress> {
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
    fn address(&self, params: &NativeAddress<'_>) -> Option<TurnAddress> {
        let thread = first_identity(params.thread_fields())?;
        if let Some(turn) = first_identity(params.turn_fields()) {
            return self.turns.get(&(thread, turn)).cloned();
        }
        if params
            .turn_fields()
            .iter()
            .any(|field| !matches!(field, NativeField::Absent))
        {
            return None;
        }
        let item = params.item_identity()?;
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
        params: &NativeAddress<'_>,
        failure: NativeFailure<'_>,
    ) -> std::result::Result<Vec<AdapterActivity>, ProviderError> {
        let thread = error_identity([
            params.thread,
            params.thread_id,
            params
                .owner
                .as_ref()
                .map(|owner| owner.id)
                .unwrap_or_default(),
        ])?
        .ok_or_else(|| protocol_error("native error omitted its thread identity"))?;
        let native = failure.details;
        let kind = native
            .as_ref()
            .map_or(ProviderErrorKind::Unknown, Failure::kind);
        if failure.will_retry {
            let status = self.address(params).and_then(|address| {
                (!self.terminal.contains_key(&address.turn_id))
                    .then(|| turn_status(address, Some("Retrying API request...")))
            });
            return Ok(status.into_iter().collect());
        }
        let message = native
            .as_ref()
            .and_then(|error| error.message.text())
            .filter(|text| !text.trim().is_empty())
            .map(str::to_owned)
            .or_else(|| {
                native
                    .as_ref()
                    .and_then(Failure::code)
                    .map(|code| format!("Codex error code: {code}"))
            });
        let error = ProviderOperationError::new(ProviderOperation::TurnStart, kind)
            .at_phase(ProviderPhase::Observation, FailureDisposition::Uncertain);
        let activity = match error_identity(params.turn_fields())? {
            Some(turn)
                if !self
                    .operation_turns
                    .contains(&(thread.clone(), turn.clone())) =>
            {
                let address = self.turns.get(&(thread, turn)).ok_or_else(|| {
                    protocol_error("native turn error references a turn that was never admitted")
                })?;
                AdapterActivity::Turn {
                    thread_id: address.thread_id.clone(),
                    turn_id: address.turn_id.clone(),
                    event: TurnMetadataEvent::Error { error, message },
                }
            }
            Some(_) | None => AdapterActivity::Thread {
                thread_id: self
                    .threads
                    .get(&thread)
                    .ok_or_else(|| protocol_error("native error references an unadmitted thread"))?
                    .clone(),
                event: ThreadEvent::Error { error, message },
            },
        };
        Ok(vec![activity])
    }

    /// Normalize late observations only for exact retained native ownership.
    pub(crate) fn normalize_retained(
        &mut self,
        message: &NativeMessage,
        workspace: &str,
    ) -> Result<Option<Vec<AdapterActivity>>> {
        let (method, params) = addressed_notice(message);
        let params = &params;
        if first_identity(params.thread_fields())
            .is_some_and(|thread| !self.threads.contains_key(&thread))
        {
            return Ok(None);
        }
        if method.eq_ignore_ascii_case("error") {
            return Ok(Some(
                self.native_error(params, NativeFailure::from_message(message))?,
            ));
        }
        if self.operation_turn(params) {
            return self
                .normalize_addressed(message, params, workspace)
                .map(Some);
        }
        if self.address(params).is_none()
            && !matches!(method, "turn/started" | "thread/compacted" | "thread/tokenUsage/updated")
            && is_execution_event(method)
        {
            return Ok(None);
        }
        if method == "turn/started"
            && params.primary_thread().is_some()
            && self.address(params).is_none()
        {
            return Err(
                protocol_error("turn started without a previously admitted native turn").into(),
            );
        }
        self.normalize_addressed(message, params, workspace)
            .map(Some)
    }

    /// Observe output for positively established independent background work.
    pub(crate) fn normalize_background(
        &mut self,
        message: &NativeMessage,
        workspace: &str,
    ) -> Result<Option<Vec<AdapterActivity>>> {
        let (_, params) = addressed_notice(message);
        let params = &params;
        let Some(address) = self.address(params) else {
            return Ok(None);
        };
        let Some(item) = params.item_identity() else {
            return Ok(None);
        };
        if !self
            .items
            .get(&(address.turn_id, item, ItemPart::Tool))
            .is_some_and(|item| item.lifetime == NativeItemLifetime::Background)
        {
            return Ok(None);
        }
        self.normalize_addressed(message, params, workspace)
            .map(Some)
    }

    /// Identify retained background work without reopening completed foreground items.
    pub fn has_pending_background_tools(&self) -> bool {
        self.items
            .values()
            .any(|item| item.lifetime == NativeItemLifetime::Background && item.completed.is_none())
    }

    /// Preserve native worker ownership until every retained command on this turn ends.
    pub(crate) fn pending_commands(&self, address: &TurnAddress) -> bool {
        self.items.iter().any(|((turn, _, _), item)| {
            turn == &address.turn_id
                && item.lifetime == NativeItemLifetime::Background
                && item.completed.is_none()
        })
    }

    /// Resolve a retained host command to private protocol identities for exact native collection.
    pub(crate) fn native_tool(&self, address: &BackgroundItemAddress) -> Option<(String, String)> {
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
    pub(crate) fn pending_background_addresses(&self) -> Vec<BackgroundItemAddress> {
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

    /// Get command items that the terminal list must omit as foreground work.
    ///
    /// Codex can list commands still running from an interrupted turn. Keep those items
    /// associated with their original foreground interaction. A command that outlasted a
    /// normally completed turn can become a background terminal.
    pub(crate) fn thread_foreground_command_items(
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
                        || item.has_synthetic_finish()
                            && matches!(
                                self.terminal.get(turn),
                                Some((forge_provider_api::turn::TurnOutcome::Interrupted, _))
                            ))
            })
            .map(|((_, native, _), _)| native.clone())
            .collect()
    }

    /// Close retained background work only after the native inventory establishes absence.
    pub(crate) fn interrupt_background(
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

    /// Normalize activity and append each instruction read after its source event.
    pub(crate) fn normalize(
        &mut self,
        message: &NativeMessage,
        workspace: &str,
    ) -> Result<Vec<AdapterActivity>> {
        let activities = self.activities(message, workspace)?;
        let mut output = Vec::with_capacity(activities.len());
        for activity in activities {
            let reads = self.instructions.observe(&activity, workspace);
            output.push(activity);
            output.extend(reads);
        }
        Ok(output)
    }

    /// Deduplicate unknown methods across the binding's root and child readers.
    pub(crate) fn normalize_unsupported(
        &mut self,
        message: &NativeMessage,
    ) -> Option<Option<AdapterActivity>> {
        if message.id.is_some()
            || message.method.is_empty()
            || is_execution_event(&message.method)
            || notice::ignored(&message.method)
            || notice::decode(message).is_some()
        {
            return None;
        }
        let (_, params) = addressed_notice(message);
        Some(self.unsupported_notification(message, &params))
    }

    /// Preserve typed item identity, content, outcome, and exact native error scope.
    fn activities(
        &mut self,
        message: &NativeMessage,
        workspace: &str,
    ) -> Result<Vec<AdapterActivity>> {
        let (_, params) = addressed_notice(message);
        self.normalize_addressed(message, &params, workspace)
    }

    fn normalize_addressed(
        &mut self,
        message: &NativeMessage,
        params: &NativeAddress<'_>,
        workspace: &str,
    ) -> Result<Vec<AdapterActivity>> {
        let method = message.method.as_str();
        if notice::ignored(method) {
            return Ok(Vec::new());
        }
        if let Some(notice) = notice::decode(message) {
            return Ok(self.observe_notice(params, notice));
        }
        if !is_execution_event(method) {
            return Ok(self.unsupported_notification(message, params).into_iter().collect());
        }
        let empty_item = NativeItemData::default();
        let item_data = params.item.as_ref().unwrap_or(&empty_item);
        let item_type = item_data.kind.text().unwrap_or_default();
        if method.eq_ignore_ascii_case("error") || item_type == "error" {
            return self
                .native_error(params, NativeFailure::from_message(message))
                .map_err(Into::into);
        }
        let mut events = Vec::new();
        let native_thread = params.primary_thread();
        let usage_report = NativeUsageReport::deserialize(&message.params);
        let invalid_usage = usage_report.is_err();
        let usage_report = usage_report.unwrap_or_default();
        if let Some(usage) = context_usage(&usage_report)
            && let Some(thread) = native_thread
                .as_ref()
                .and_then(|thread| self.threads.get(thread))
        {
            events.push(AdapterActivity::Thread {
                thread_id: thread.clone(),
                event: ThreadEvent::ContextUsage(usage),
            });
        }
        if method == "thread/compacted"
            || (matches!(method, "item/started" | "item/completed") && item_type == "contextCompaction")
        {
            events.extend(self.compaction_update(method, params)?);
            return Ok(events);
        }
        if self.admit_compaction_turn(method, native_thread.as_ref(), params)?
            || self.operation_turn(params)
        {
            return Ok(events);
        }
        let Some(address) = self.execution_address(method, params)? else {
            return Ok(events);
        };
        let agent_delta = method.eq_ignore_ascii_case("item/agentMessage/delta");
        let reasoning_delta = method.starts_with("item/reasoning/");
        if (agent_delta || reasoning_delta) && self.terminal.contains_key(&address.turn_id) {
            return Ok(events);
        }
        events.extend(self.model_update(&address, params));
        let item_lifecycle = matches!(method, "item/started" | "item/completed");
        if method == "rawResponseItem/completed" {
            commands::raw_response(self, item_data, &address, &mut events)?;
        } else if method == "turn/completed" {
            turn_end::turn_end(self, params, &address, &mut events)?;
        } else if method == "thread/tokenUsage/updated" {
            self.usage.record(&usage_report, invalid_usage, &address, &mut events);
        } else if item_lifecycle && item_type == "userMessage" {
            messages::user_message(self, message, params, item_data, &address, &mut events)?;
        } else if agent_delta || (item_lifecycle && item_type == "agentMessage") {
            messages::agent_message(self, params, item_data, method, agent_delta, &address, &mut events)?;
        } else if reasoning_delta || (item_lifecycle && item_type == "reasoning") {
            messages::reasoning(self, message, params, &address, &mut events)?;
        } else if method == "item/commandExecution/terminalInteraction" {
            commands::terminal_input(self, params, &address, &mut events)?;
        } else if is_tool_lifecycle_event(&method.to_ascii_lowercase(), message) {
            tools::update(self, message, item_data, &address, workspace, &mut events)?;
        }
        Ok(events)
    }

    fn admit_compaction_turn(
        &mut self,
        method: &str,
        native_thread: Option<&String>,
        params: &NativeAddress<'_>,
    ) -> Result<bool> {
        if method != "turn/started" {
            return Ok(false);
        }
        let (Some(thread), Some(turn)) = (
            native_thread,
            first_identity([params.turn, params.turn_fields()[2]]),
        ) else {
            return Ok(false);
        };
        let key = (thread.clone(), turn);
        if self.turns.contains_key(&key) {
            return Ok(false);
        }
        let owner = self.threads.get(thread)
            .ok_or_else(|| protocol_error("turn started for an unadmitted native thread"))?;
        // Codex uses a native turn to run manual compaction. That turn owns no host invocation.
        if let Some(EventScope::SessionOperation { thread_id, .. }) = &self.scope
            && thread_id == owner
        {
            self.operation_turns.insert(key);
            return Ok(true);
        }
        Err(protocol_error("native item arrived without its owning turn").into())
    }

    fn execution_address(
        &self,
        method: &str,
        params: &NativeAddress<'_>,
    ) -> Result<Option<TurnAddress>> {
        if let Some(address) = self.address(params) {
            return Ok(Some(address));
        }
        if method.eq_ignore_ascii_case("item/agentMessage/delta")
            || method.starts_with("item/reasoning/")
            || method == "item/mcpToolCall/progress"
        {
            tracing::warn!("Codex reported an unattributable display update");
            return Ok(None);
        }
        if matches!(method, "turn/started" | "turn/completed") || method.starts_with("item/") {
            return Err(protocol_error(
                "required turn or item event could not be associated with an admitted turn",
            )
            .into());
        }
        Ok(None)
    }

    fn model_update(
        &mut self,
        address: &TurnAddress,
        params: &NativeAddress<'_>,
    ) -> Option<AdapterActivity> {
        let model = params.nested.as_ref().map(|turn| turn.model).unwrap_or_default().or(params.model);
        if matches!(model, NativeField::Absent | NativeField::Null) {
            return None;
        }
        let Some(model_id) = model.text().and_then(|value| ModelId::new(value).ok()) else {
            return Some(observation_warning(
                address,
                "Codex reported an invalid model ID. Kept the previous model.",
            ));
        };
        self.resolve_model(address, ResolvedModel { model_id, confirmed_at_ms: now_ms() })
    }

    fn observe_notice(&mut self, params: &NativeAddress<'_>, notice: Notice) -> Vec<AdapterActivity> {
        let address = self.address(params);
        let scope = self.notice_scope(params, address.as_ref());
        let live_address = address.filter(|address| !self.terminal.contains_key(&address.turn_id));
        let mut events = Vec::new();
        match notice {
            Notice::Display(severity, category, message) => {
                events.push(native_notice(scope, severity, category, message));
            }
            Notice::Rerouted { from_model, to_model } => {
                if let Some(address) = live_address
                    && let Ok(model_id) = ModelId::new(to_model.as_str())
                {
                    events.extend(self.resolve_model(&address, ResolvedModel {
                        model_id,
                        confirmed_at_ms: now_ms(),
                    }));
                }
                events.push(native_notice(scope, ProviderNoticeSeverity::Warning,
                    ProviderErrorKind::Policy, format!("Codex rerouted from {from_model} to {to_model}.")));
            }
            Notice::Status(status) => {
                events.extend(live_address.map(|address| turn_status(address, status)));
            }
            Notice::ReviewFinished(review) => {
                if let Some(address) = live_address {
                    self.finish_review(address, scope, review, &mut events);
                }
            }
            Notice::Ignored => {}
        }
        events
    }

    fn finish_review(
        &mut self,
        address: TurnAddress,
        scope: WarningScope,
        finished: ReviewFinished,
        events: &mut Vec<AdapterActivity>,
    ) {
        match finished.review.status {
            ReviewStatus::Denied => {
                if let Some(item) = finished.target_item_id.filter(|item| !item.trim().is_empty()) {
                    let mut message = "Codex Guardian denied approval".to_owned();
                    if let Some(risk) = finished.review.risk_level {
                        message.push_str(&format!(" (risk level: {risk})"));
                    }
                    if let Some(rationale) = finished.review.rationale {
                        message.push_str(&format!(": {rationale}"));
                    }
                    let reason = SanitizedMessage::new(message).expect("denial has a static prefix");
                    self.approval_refusal_record(&address.turn_id, &item, ApprovalRefusal::Denied { reason });
                }
            }
            ReviewStatus::TimedOut => events.push(native_notice(scope, ProviderNoticeSeverity::Warning,
                ProviderErrorKind::Timeout, "Codex Guardian review timed out.".to_owned())),
            ReviewStatus::Other => {}
        }
        events.push(turn_status(address, None));
    }

    fn notice_scope(&self, params: &NativeAddress<'_>, address: Option<&TurnAddress>) -> WarningScope {
        if let Some(address) = address {
            return WarningScope::Turn {
                thread_id: address.thread_id.clone(),
                turn_id: address.turn_id.clone(),
            };
        }
        params.primary_thread()
            .and_then(|thread| self.threads.get(&thread))
            .map_or(WarningScope::Provider, |thread| WarningScope::Thread {
                thread_id: thread.clone(),
            })
    }

    fn unsupported_notification(
        &mut self,
        message: &NativeMessage,
        params: &NativeAddress<'_>,
    ) -> Option<AdapterActivity> {
        if message.id.is_some() || message.method.is_empty()
            || !self.reported_event_types.insert(message.method.clone())
        {
            return None;
        }
        Some(AdapterActivity::Warning(ProviderWarning {
            severity: ProviderNoticeSeverity::Warning,
            scope: self.notice_scope(params, self.address(params).as_ref()),
            kind: ProviderWarningKind::UnsupportedNativeEvent,
            message: SanitizedMessage::new(format!("Codex notification is unsupported: {}", message.method))
                .expect("warning has a static prefix"),
        }))
    }

    fn compaction_update(
        &mut self,
        method: &str,
        params: &NativeAddress<'_>,
    ) -> Result<Option<AdapterActivity>> {
        let thread = params.primary_thread()
            .ok_or_else(|| protocol_error("compaction event omitted its thread identity"))?;
        let owner = self.threads.get(&thread)
            .ok_or_else(|| protocol_error("compaction event references an unadmitted thread"))?;
        let cycle = first_identity(params.turn_fields()).map(|turn| (thread, turn));
        let previous = cycle.as_ref().and_then(|cycle| self.compactions.get(cycle));
        let fallback = method == "thread/compacted";
        if fallback && previous.is_some_and(|(_, state)| *state == CompactionState::Completed) {
            return Ok(None);
        }
        let id = if fallback {
            let Some(cycle) = cycle.as_ref() else {
                return Err(protocol_error("compaction event omitted its turn identity").into());
            };
            previous.map(|(id, _)| id.clone()).unwrap_or_else(|| {
                self.compaction_id(owner, params).unwrap_or_else(|_| format!("compaction:{}", cycle.1))
            })
        } else {
            self.compaction_id(owner, params)?
        };
        let state = if method == "item/started" { CompactionState::Running } else { CompactionState::Completed };
        if let Some(cycle) = cycle {
            self.compactions.insert(cycle, (id.clone(), state));
        }
        let manual = self.scope.as_ref().is_some_and(|scope| scope.invocation().is_none());
        let turn_id = if manual { None } else { self.address(params).map(|address| address.turn_id) };
        Ok(Some(AdapterActivity::Thread {
            thread_id: owner.clone(),
            event: ThreadEvent::CompactionUpdated {
                turn_id,
                compaction: Box::new(Compaction {
                    id,
                    thread_id: owner.as_str().to_owned(),
                    state,
                    manual,
                    started_at_ms: None,
                    completed_at_ms: None,
                    result: CompactionResult::default(),
                }.with_event_time(now_ms())),
            },
        }))
    }

}

fn turn_status(address: TurnAddress, status: Option<&str>) -> AdapterActivity {
    AdapterActivity::Turn {
        thread_id: address.thread_id,
        turn_id: address.turn_id,
        event: TurnMetadataEvent::Status(status.map(|text| SanitizedMessage::new(text).expect("static status is nonempty"))),
    }
}

fn native_notice(
    scope: WarningScope,
    severity: ProviderNoticeSeverity,
    category: ProviderErrorKind,
    message: String,
) -> AdapterActivity {
    AdapterActivity::Warning(ProviderWarning {
        severity,
        scope,
        kind: ProviderWarningKind::NativeNotice { category },
        message: SanitizedMessage::new(message).expect("notice has display text"),
    })
}

fn is_execution_event(method: &str) -> bool {
    method.eq_ignore_ascii_case("error")
        || method.eq_ignore_ascii_case("item/agentMessage/delta")
        || matches!(
            method,
            "turn/started" | "turn/completed" | "item/started" | "item/completed"
                | "rawResponseItem/completed" | "thread/tokenUsage/updated" | "thread/compacted"
                | "item/reasoning/summaryTextDelta" | "item/reasoning/summaryPartAdded"
                | "item/reasoning/textDelta" | "item/commandExecution/terminalInteraction"
                | "item/commandExecution/outputDelta" | "item/fileChange/outputDelta"
                | "item/fileChange/patchUpdated" | "item/mcpToolCall/progress"
        )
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

#[cfg(test)]
mod tests;
