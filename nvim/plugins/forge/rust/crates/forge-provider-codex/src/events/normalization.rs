use crate::events::decode::CodexDecodeError;
use crate::events::decode::*;
use crate::events::notice::{self, Notice, ReviewFinished, ReviewStatus};
use crate::events::retry::Failure;
use forge_provider_api::compaction::CompactionResult;
use forge_provider_runtime::error::now_ms;

use crate::transport::protocol::NativeMessage;
use forge_provider_api::*;
use serde::Deserialize;
use std::collections::{HashMap, hash_map::Entry};

type Result<T> = std::result::Result<T, CodexDecodeError>;

#[derive(Debug, thiserror::Error)]
#[error("Codex protocol invariant failed: {diagnostic}")]
struct ProtocolViolation {
    diagnostic: &'static str,
}

/// Classify terminal status once for transcript and retained native execution.
pub(crate) fn terminal_outcome(
    turn: &NativeTurn<'_>,
    failure: Option<&Failure<'_>>,
) -> forge_provider_api::turn::TurnOutcome {
    use forge_provider_api::turn::{TurnCompletionReason, TurnOutcome};
    match turn.status.text() {
        Some("completed") => TurnOutcome::Completed {
            stop_reason: TurnCompletionReason::Normal,
        },
        Some("interrupted" | "cancelled") => TurnOutcome::Interrupted,
        Some("failed") => TurnOutcome::Failed {
            error: ProviderFailure::new(
                ProviderOperation::TurnStart,
                failure.map_or(ProviderFailureKind::Unknown, Failure::terminal_kind),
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

#[derive(Deserialize, Default)]
struct MessageParts<'a> {
    #[serde(borrow)]
    content: Option<Observation<Vec<MessagePart<'a>>>>,
    #[serde(borrow)]
    summary: Option<Observation<Vec<MessagePart<'a>>>>,
}

#[derive(Deserialize)]
#[serde(untagged)]
enum MessagePart<'a> {
    Plain(&'a str),
    Structured { text: &'a str },
    Other(serde::de::IgnoredAny),
}

impl<'a> MessagePart<'a> {
    fn text(&self) -> Option<&'a str> {
        match self {
            Self::Plain(text) | Self::Structured { text } => Some(text),
            Self::Other(_) => None,
        }
    }
}

/// Keep the method on malformed parameters so required turn and item events still fail validation.
fn addressed_notice(message: &NativeMessage) -> (&str, NativeAddress<'_>) {
    (
        &message.method,
        NativeAddress::deserialize(&message.params).unwrap_or_default(),
    )
}

#[derive(Deserialize)]
struct MessageItem<'a> {
    #[serde(borrow)]
    item: MessageParts<'a>,
}

fn message_parts(message: &NativeMessage) -> MessageParts<'_> {
    MessageItem::deserialize(&message.params)
        .map(|notice| notice.item)
        .unwrap_or_default()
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
        ProviderFailure::new(ProviderOperation::TurnStart, ProviderFailureKind::Protocol)
            .at_phase(ProviderPhase::Observation, FailureDisposition::Uncertain),
        Some(diagnostic.to_owned()),
    )
    .with_source(ProtocolViolation { diagnostic })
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
        CodexDecodeError::Delivery(_) => "Codex event delivery to the bound host failed",
        CodexDecodeError::Provider(provider) => provider
            .attached_sources()
            .into_iter()
            .find_map(|source| source.downcast_ref::<ProtocolViolation>())
            .map_or("Codex event rejected during provider validation", |violation| violation.diagnostic),
    }
}

/// Keep the original normalized reason when a decoder wraps a provider rejection.
pub(crate) fn decode_failure(error: CodexDecodeError) -> ProviderError {
    match error {
        CodexDecodeError::Provider(error) => error,
        CodexDecodeError::Delivery(error) => error.into(),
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
        kind: ProviderWarningKind::NativeNotice { category: ProviderFailureKind::Protocol },
        message: SanitizedMessage::new(detail).expect("static warning is nonempty"),
    })
}

/// Collect decoded activity before ordered delivery to the retained host owner.
#[derive(Default)]
pub(crate) struct CodexOutput {
    pub(crate) event: Vec<AdapterActivity>,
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
    usage: HashMap<TurnId, Vec<TurnUsageReport>>,
    /// Native thread → the turn that owns its latest cumulative usage key. Codex
    /// repeats the previous call's `last` breakdown with an unchanged cumulative
    /// total when a later turn ends before any model call completes.
    thread_usage: HashMap<String, (TurnId, String)>,
    models: HashMap<TurnId, ModelId>,
    unresolved_sessions: std::collections::HashSet<TurnId>,
    /// Host answers that refused approvals, by host turn and native item. Codex reports an
    /// item as declined whether the host denied or cancelled its approval, and its decline
    /// reply has no reason field, so the declined item reports the answer retained here.
    approval_refusals: HashMap<(TurnId, String), ApprovalRefusal>,
    reported_event_types: std::collections::HashSet<String>,
    compactions: HashMap<(String, String), (String, CompactionState)>,
    /// Agent messages a delivered steer ended. Codex drops such a draft from its conversation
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
            turn_id: scope.turn_id().map_err(|source| {
                protocol_error("host invocation scope has no valid turn identity")
                    .with_source(source)
            })?,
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
    pub(crate) fn has_unresolved_sessions(&self, address: &TurnAddress) -> bool {
        self.unresolved_sessions.contains(&address.turn_id)
    }

    /// Get identified accounting retained for the original response cycle.
    pub(crate) fn final_usage(&self, address: &TurnAddress) -> Vec<TurnUsageReport> {
        self.usage
            .get(&address.turn_id)
            .cloned()
            .unwrap_or_default()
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
            .map_or(ProviderFailureKind::Unknown, Failure::kind);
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
        let error = ProviderFailure::new(ProviderOperation::TurnStart, kind)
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

    /// Preserve live responses, including unphased messages that may already be the answer.
    pub(crate) fn needs_child_reply(&self, address: &TurnAddress) -> bool {
        !self.terminal.contains_key(&address.turn_id)
            && !self.items.iter().any(|((turn, _, _), item)| {
                turn == &address.turn_id
                    && item.completed.is_some()
                    && matches!(
                        item.kind,
                        NativeItemKind::AgentMessage(
                            MessageClassification::Known(AgentMessageRole::Response)
                                | MessageClassification::Unclassified
                        )
                    )
            })
    }

    /// Complete a missing final answer through the live message path without replacing
    /// an unrelated item, a conflicting partial text or an abandoned draft.
    pub(crate) fn recover_child_reply(
        &mut self,
        address: &TurnAddress,
        id: String,
        text: &str,
    ) -> Vec<AdapterActivity> {
        if id.trim().is_empty() || text.trim().is_empty() || !self.needs_child_reply(address) {
            return Vec::new();
        }
        let classification = MessageClassification::Known(AgentMessageRole::Response);
        if self.items.iter().any(|((turn, native, _), item)| {
            if turn != &address.turn_id {
                return false;
            }
            let reply = matches!(item.kind, NativeItemKind::AgentMessage(role)
                if role == classification || role == MessageClassification::Unclassified);
            if native == &id {
                !reply || !text.starts_with(&item.text)
            } else {
                reply
            }
        }) {
            return Vec::new();
        }
        let mut events = Vec::new();
        if self.message(
            address, id, ItemPart::Message,
            ItemStart::AgentMessage(AgentMessageStart {
                text: Default::default(),
                classification,
            }),
            NativeTextObservation::Completed(Some(text)),
            &mut events,
        ).is_err() {
            return Vec::new();
        }
        events
    }

    /// Normalize late observations only for exact retained native ownership.
    pub async fn normalize_retained(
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
                .addressed_activities(message, params, workspace)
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
        self.addressed_activities(message, params, workspace)
            .map(Some)
    }

    /// Observe output for positively established independent background work.
    pub async fn normalize_background(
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
        self.addressed_activities(message, params, workspace)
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

    /// Decode one native notification into restricted activity records.
    pub(crate) async fn normalize(
        &mut self,
        message: &NativeMessage,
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
        self.addressed_activities(message, &params, workspace)
    }

    fn addressed_activities(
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
            return Ok(self.native_error(params, NativeFailure::from_message(message))?);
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
        if method == "turn/started"
            && let (Some(thread), Some(turn)) = (
                native_thread.as_ref(),
                first_identity([params.turn, params.turn_fields()[2]]),
            )
            && !self.turns.contains_key(&(thread.clone(), turn.clone()))
        {
            let owner =
                self.threads.get(thread).cloned().ok_or_else(|| {
                    protocol_error("turn started for an unadmitted native thread")
                })?;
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
            return Err(protocol_error("native item arrived without its owning turn").into());
        }
        if self.operation_turn(params) {
            return Ok(events);
        }
        let Some(address) = self.address(params) else {
            if method.eq_ignore_ascii_case("item/agentMessage/delta")
                || method.starts_with("item/reasoning/")
                || method == "item/mcpToolCall/progress"
            {
                tracing::warn!("Codex reported an unattributable display update");
                return Ok(events);
            }
            if method == "turn/started" || method == "turn/completed" || method.starts_with("item/")
            {
                return Err(protocol_error(
                    "required turn or item event could not be associated with an admitted turn",
                )
                .into());
            }
            return Ok(events);
        };
        let agent_delta = method.eq_ignore_ascii_case("item/agentMessage/delta");
        let reasoning_delta = method.starts_with("item/reasoning/");
        if (agent_delta || reasoning_delta) && self.terminal.contains_key(&address.turn_id) {
            return Ok(events);
        }
        let model = params.nested.as_ref().map(|turn| turn.model).unwrap_or_default().or(params.model);
        match model {
            NativeField::Absent | NativeField::Null => {}
            _ => match model.text().and_then(|value| ModelId::new(value).ok()) {
                Some(model_id) => {
                    let model = ResolvedModel { model_id, observed_at_ms: now_ms() };
                    if let Some(event) = self.resolve_model(&address, model) {
                        events.push(event);
                    }
                }
                None => events.push(observation_warning(
                    &address,
                    "Codex reported an invalid model ID. Kept the previous model.",
                )),
            },
        }
        if method == "rawResponseItem/completed" {
            let raw = item_data;
            if matches!(
                raw.kind.text(),
                Some("function_call_output" | "custom_tool_call_output")
            ) {
                let Some(call) = raw.call_id.text().filter(|call| !call.is_empty()) else {
                    events.push(observation_warning(
                        &address,
                        "Codex raw command output has no call ID. Skipped the output.",
                    ));
                    return Ok(events);
                };
                if let Some(item) =
                    self.items
                        .get_mut(&(address.turn_id.clone(), call.to_owned(), ItemPart::Tool))
                    && item.completed.is_none()
                    && let NativeItemLifetime::UnifiedExec { process_id } = &item.lifetime
                {
                    let Some(output) = raw.output.text() else {
                        events.push(observation_warning(
                            &address,
                            "Codex raw command output has no text. Kept the command state.",
                        ));
                        return Ok(events);
                    };
                    match native_exec_reply(output, &address, &mut events)? {
                        NativeExecReply::Yielded {
                            process_id: observed,
                        } => {
                            if process_id != observed {
                                return Err(protocol_error("command output process identity conflicts with its admitted process").into());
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
            let turn = params
                .nested
                .as_ref()
                .ok_or_else(|| protocol_error("turn completion omitted its terminal payload"))?;
            let failure = match &turn.error {
                Some(Observation::Known(failure)) => Some(failure),
                _ => None,
            };
            if failure.is_some_and(|failure| matches!(failure.message, NativeField::Invalid(_))) {
                events.push(observation_warning(
                    &address,
                    "Codex reported a malformed failure message. Omitted the message.",
                ));
            }
            let outcome = terminal_outcome(turn, failure);
            match self.terminal.entry(address.turn_id.clone()) {
                Entry::Vacant(entry) => {
                    entry.insert((outcome, now_ms()));
                }
                Entry::Occupied(mut entry) if entry.get().0 != outcome => {
                    entry.get_mut().0 = forge_provider_api::turn::TurnOutcome::Unknown;
                    tracing::warn!("Codex reported conflicting terminal turn outcomes");
                    return Ok(events);
                }
                Entry::Occupied(_) => return Ok(events),
            }
            // Codex 0.164 keeps unified_exec_manager in Session after normal TurnComplete;
            // only its exit watcher emits command completion. A known started process with
            // no command-end at this ordered boundary therefore retains an independent lifetime.
            if matches!(
                outcome,
                forge_provider_api::turn::TurnOutcome::Completed { .. }
                    | forge_provider_api::turn::TurnOutcome::Unknown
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
                // Native interruption closes the foreground interaction. Codex owns any
                // command process that outlives it.
                if !matches!(outcome, forge_provider_api::turn::TurnOutcome::Interrupted)
                    && matches!(
                        item.lifetime,
                        NativeItemLifetime::UnifiedExec { .. }
                            | NativeItemLifetime::UnobservableProcess
                    )
                {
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
                            if matches!(outcome, forge_provider_api::turn::TurnOutcome::Interrupted) {
                                ToolOutcome::Interrupted
                            } else {
                                ToolOutcome::Unknown
                            },
                            None,
                            None,
                        ));
                    }
                }
            }
        } else if method.to_ascii_lowercase().contains("tokenusage") {
            if invalid_usage {
                events.push(observation_warning(
                    &address,
                    "Codex token usage contains invalid counters. Skipped this report.",
                ));
                return Ok(events);
            }
            // Context adjustments describe occupancy and do not certify token expenditure.
            if let Some(NativeUsageObservation::Expenditure {
                report_key,
                usage,
                cumulative,
                cumulative_total,
            }) = usage_update(&usage_report)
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
                let Ok(report_id) = UsageReportId::new(report_key.clone()) else {
                    events.push(observation_warning(
                        &address,
                        "Codex token usage has an invalid report ID. Skipped this report.",
                    ));
                    return Ok(events);
                };
                let Ok(report) = TurnUsageReport::tokens(
                    report_id,
                    None,
                    now_ms(),
                    Some(usage),
                    Some(cumulative),
                    cumulative_total,
                ) else {
                    events.push(observation_warning(
                        &address,
                        "Codex token usage contains inconsistent measurements. Skipped this report.",
                    ));
                    return Ok(events);
                };
                let reports = self.usage.entry(address.turn_id.clone()).or_default();
                if let Some(old) = reports
                    .iter_mut()
                    .find(|old| old.report_id() == report.report_id())
                {
                    if old.merge(&report).is_err() {
                        events.push(observation_warning(
                            &address,
                            "Codex replayed token usage with conflicting measurements. Kept the original report.",
                        ));
                        return Ok(events);
                    }
                } else {
                    reports.push(report.clone());
                }
                self.thread_usage.insert(thread, (address.turn_id.clone(), report_key));
                events.push(AdapterActivity::Turn {
                    thread_id: address.thread_id.clone(),
                    turn_id: address.turn_id.clone(),
                    event: TurnMetadataEvent::Usage(report),
                });
            }
        } else if matches!(method, "item/started" | "item/completed") && item_type == "userMessage"
        {
            let native = params
                .item
                .as_ref()
                .and_then(|item| first_identity([item.id]))
                .ok_or_else(|| protocol_error("user message event omitted its item identity"))?;
            if !self.items.contains_key(&(
                address.turn_id.clone(),
                native.clone(),
                ItemPart::Message,
            )) {
                self.abandon_streaming_drafts(&address, &mut events);
            }
            let parts = message_parts(message);
            let text = parts
                .content
                .and_then(Observation::known)
                .map(|content| {
                    content
                        .iter()
                        .filter_map(|part| match part {
                            MessagePart::Structured { text } => Some(*text),
                            _ => None,
                        })
                        .collect::<Vec<_>>()
                        .join("\n")
                })
                .or_else(|| item_data.text.text().map(str::to_owned));
            self.message(
                &address,
                native,
                ItemPart::Message,
                ItemStart::UserMessage(UserMessageStart {
                    text: String::new(),
                    submission_id: item_data
                        .client_id
                        .text()
                        .and_then(crate::provider::input::submission_from_client_id),
                }),
                if method == "item/completed" {
                    NativeTextObservation::Completed(text.as_deref())
                } else {
                    NativeTextObservation::Progress(text.as_deref())
                },
                &mut events,
            )?;
        } else if agent_delta
            || (matches!(method, "item/started" | "item/completed") && item_type == "agentMessage")
        {
            let Some(native) = params.item_identity() else {
                events.push(observation_warning(
                    &address,
                    "Codex message has no item ID. Skipped the unaddressed message.",
                ));
                return Ok(events);
            };
            let text = if agent_delta { params.delta } else { item_data.text };
            if matches!(text, NativeField::Invalid(_)) || (agent_delta && text.text().is_none()) {
                events.push(observation_warning(
                    &address,
                    "Codex message has missing or invalid text. Kept the previous text.",
                ));
                if agent_delta {
                    return Ok(events);
                }
            }
            let classification = match item_data.phase.or(params.phase) {
                NativeField::Absent | NativeField::Null => MessageClassification::Unclassified,
                NativeField::Text("commentary") => {
                    MessageClassification::Known(AgentMessageRole::Commentary)
                }
                NativeField::Text("final_answer") => {
                    MessageClassification::Known(AgentMessageRole::Response)
                }
                NativeField::Text(_) => {
                    events.push(AdapterActivity::Warning(ProviderWarning {
                        severity: ProviderNoticeSeverity::Warning,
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
                NativeField::Invalid(_) => {
                    events.push(observation_warning(
                        &address,
                        "Codex message phase is malformed. Preserved the text without assigning a phase.",
                    ));
                    MessageClassification::Unclassified
                }
            };
            let completed = method == "item/completed";
            self.message(
                &address,
                native,
                ItemPart::Message,
                ItemStart::AgentMessage(AgentMessageStart {
                    text: Default::default(),
                    classification,
                }),
                if completed {
                    NativeTextObservation::Completed(text.text())
                } else {
                    NativeTextObservation::Progress(text.text())
                },
                &mut events,
            )?;
        } else if reasoning_delta
            || (matches!(method, "item/started" | "item/completed") && item_type == "reasoning")
        {
            let Some(native) = params.item_identity() else {
                events.push(observation_warning(
                    &address,
                    "Codex reasoning has no item ID. Skipped this reasoning update.",
                ));
                return Ok(events);
            };
            if method.ends_with("summaryTextDelta")
                || method.ends_with("textDelta")
                || method.ends_with("summaryPartAdded")
            {
                let summary =
                    method.ends_with("summaryTextDelta") || method.ends_with("summaryPartAdded");
                let part = if summary { &params.summary_index } else { &params.content_index };
                let Some(&index) = part.as_ref().and_then(Observation::value) else {
                    events.push(observation_warning(
                        &address,
                        "Codex reasoning has a missing or invalid part index. Skipped this reasoning update.",
                    ));
                    return Ok(events);
                };
                if !method.ends_with("summaryPartAdded") && params.delta.text().is_none() {
                    events.push(observation_warning(
                        &address,
                        "Codex reasoning has missing or invalid text. Skipped this reasoning update.",
                    ));
                    return Ok(events);
                }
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
                    NativeTextObservation::Progress(params.delta.text()),
                    &mut events,
                )?;
            } else if matches!(method, "item/started" | "item/completed") {
                let parts = message_parts(message);
                for (field, summary) in [(parts.summary, true), (parts.content, false)] {
                    let field = field.and_then(Observation::known);
                    for (index, text) in field.into_iter().flatten().enumerate() {
                        let index = u64::try_from(index).map_err(|source| {
                            protocol_error(
                                "native reasoning part index exceeds the supported range",
                            )
                            .with_source(source)
                        })?;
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
                                NativeTextObservation::Completed(text.text())
                            } else {
                                NativeTextObservation::Progress(text.text())
                            },
                            &mut events,
                        )?;
                    }
                }
            }
        } else if method == "item/commandExecution/terminalInteraction" {
            let native = first_identity([params.item_key, params.item_id]).ok_or_else(|| {
                protocol_error("terminal interaction omitted its native item identity")
            })?;
            let process = first_identity([params.process, params.process_id])
                .filter(|id| !id.is_empty())
                .ok_or_else(|| {
                    protocol_error("terminal interaction omitted its process identity")
                })?;
            let stdin = params
                .stdin
                .text()
                .ok_or_else(|| protocol_error("terminal interaction omitted its stdin payload"))?;
            let item = self
                .items
                .get_mut(&(address.turn_id.clone(), native, ItemPart::Tool))
                .ok_or_else(|| {
                    protocol_error("terminal interaction references an unadmitted command")
                })?;
            if item.completion_synthesized()
                && matches!(item.kind, NativeItemKind::Tool(NativeToolKind::Command))
            {
                return Ok(events);
            }
            if !matches!(item.kind, NativeItemKind::Tool(NativeToolKind::Command))
                || item.completed.is_some()
            {
                return Err(protocol_error(
                    "terminal interaction targets a non-command or completed command",
                )
                .into());
            }
            if let NativeItemLifetime::UnifiedExec { process_id } = &item.lifetime
                && process_id != &process
            {
                return Err(protocol_error(
                    "terminal interaction process identity conflicts with its admitted process",
                )
                .into());
            }
            // In pinned process_manager::write_stdin, empty stdin emits TerminalInteraction
            // only while its response retains process_id; nonempty stdin also emits on exit.
            if !stdin.is_empty() {
                events.push(item_event(
                    &address,
                    &item.id,
                    ItemEvent::Tool {
                        event: ToolItemEvent::Input(ToolInputUpdate::Text(TextUpdate::Append(stdin.to_owned()))),
                    },
                ));
            } else if item.lifetime != NativeItemLifetime::Background {
                item.lifetime = NativeItemLifetime::Background;
                events.push(item_event(
                    &address,
                    &item.id,
                    ItemEvent::Tool {
                        event: forge_provider_api::tool::ToolItemEvent::Backgrounded,
                    },
                ));
            }
        } else if is_tool_lifecycle_event(&method.to_ascii_lowercase(), message) {
            let snapshot =
                normalize_tool_activity(method, message, workspace)?.ok_or_else(|| {
                    protocol_error("native tool lifecycle event could not be normalized")
                })?;
            if snapshot.output_delta && snapshot.output.is_none() {
                events.push(observation_warning(
                    &address,
                    "Codex tool output delta has missing or invalid text. Skipped the output.",
                ));
                if snapshot.status.is_none()
                    && !snapshot.descriptor.arguments_supplied
                    && snapshot.change.is_empty()
                {
                    return Ok(events);
                }
            }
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
                return Err(
                    protocol_error("native tool started after its turn had completed").into(),
                );
            }
            let item = self.items.entry(key).or_insert_with(|| NativeItem {
                id: new_item_id(),
                kind: NativeItemKind::Tool(snapshot.kind),
                text: String::new(),
                completed: None,
                tool_outcome: None,
                lifetime: NativeItemLifetime::Foreground,
                descriptor: None,
                changes: Default::default(),
            });
            if method == "item/started"
                && snapshot.kind == NativeToolKind::Command
                && snapshot.status == Some(ToolStatus::Running)
                && item_data.source.text() == Some("unifiedExecStartup")
            {
                let process_id = item_data
                    .process_id
                    .text()
                    .filter(|id| !id.is_empty())
                    .ok_or_else(|| {
                        protocol_error("unified exec startup omitted its process identity")
                    })?;
                match &item.lifetime {
                    NativeItemLifetime::UnifiedExec {
                        process_id: retained,
                    } if retained != process_id => {
                        return Err(protocol_error(
                            "unified exec process identity changed after admission",
                        )
                        .into());
                    }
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
                && item_data.process_id.text().is_some_and(|id| !id.is_empty())
                && item_data.source.text().is_none_or(|source| {
                    !matches!(
                        source,
                        "agent" | "userShell" | "unifiedExecStartup" | "unifiedExecInteraction"
                    )
                })
            {
                item.lifetime = NativeItemLifetime::UnobservableProcess;
            }
            if !matches!(item.kind, NativeItemKind::Tool(kind) if snapshot.kind == kind) {
                return Err(
                    protocol_error("native tool item changed its admitted tool kind").into(),
                );
            }
            if item.completion_synthesized() {
                // Codex keeps a process alive after `turn/interrupt`, so its output and
                // final status can arrive after Forge closed the item as interrupted.
                // The turn is settled; this late activity belongs to no observer.
                return Ok(events);
            }
            // Resolve terminal replay evidence before moving the incoming payloads.
            let descriptor = crate::tools::semantics::normalize_descriptor(
                snapshot.descriptor,
                snapshot.kind,
                workspace,
                item.descriptor.as_ref(),
            );
            let effective = descriptor
                .as_ref()
                .or(item.descriptor.as_ref())
                .expect("an admitted tool has a descriptor");
            let outcome = match snapshot.status {
                Some(ToolStatus::Succeeded) => Some(ToolOutcome::Succeeded),
                Some(ToolStatus::Cancelled) => Some(ToolOutcome::Cancelled),
                Some(ToolStatus::Interrupted) => Some(ToolOutcome::Interrupted),
                Some(ToolStatus::Failed) => Some(ToolOutcome::Failed {
                    diagnostic: ToolDiagnostic {
                        kind: ProviderFailureKind::Unknown,
                        message: SanitizedMessage::new("Provider tool failed")
                            .expect("static text"),
                    },
                }),
                Some(ToolStatus::Denied) => Some(declined_outcome),
                Some(ToolStatus::Unknown) => Some(ToolOutcome::Unknown),
                Some(ToolStatus::Running) | None => None,
            };
            let completion = outcome
                .map(|outcome| {
                    let signature = serde_json::to_string(&(
                        &outcome,
                        effective,
                        &snapshot.output,
                        &snapshot.change,
                    ))?;
                    Ok::<_, serde_json::Error>((outcome, signature))
                })
                .transpose()?;
            if let Some(previous) = &item.completed {
                if method == "item/completed"
                    && completion
                        .as_ref()
                        .is_some_and(|(_, signature)| signature == previous)
                {
                    return Ok(events);
                }
                if let Some((outcome, _)) = completion
                    && method == "item/completed"
                    && snapshot.change.is_empty()
                {
                    tracing::warn!("Codex reported conflicting tool completion data");
                    if !self.terminal.contains_key(&address.turn_id)
                        && item.tool_outcome.as_ref().is_some_and(|previous| {
                            previous != &outcome
                                && !matches!(previous, ToolOutcome::Unknown | ToolOutcome::Denied { .. } | ToolOutcome::Cancelled)
                        })
                        && !matches!(outcome, ToolOutcome::Denied { .. } | ToolOutcome::Cancelled)
                    {
                        item.tool_outcome = Some(ToolOutcome::Unknown);
                        events.push(item_event(&address, &item.id, ItemEvent::Tool {
                            event: forge_provider_api::tool::ToolItemEvent::OutcomeUnconfirmed,
                        }));
                    }
                    return Ok(events);
                }
                return Err(protocol_error(
                    "native tool completion conflicts with its previously observed effects",
                ).into());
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
                        event: forge_provider_api::tool::ToolItemEvent::Changes(snapshot.change),
                    },
                ));
            }
            if let Some((outcome, signature)) = completion {
                let descriptor = item.descriptor.clone();
                item.tool_outcome = Some(outcome.clone());
                let event = finish_tool(&address, item, outcome, descriptor, final_output);
                item.completed = Some(signature);
                events.push(event);
            }
        }
        Ok(events)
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
                        observed_at_ms: now_ms(),
                    }));
                }
                events.push(native_notice(scope, ProviderNoticeSeverity::Warning,
                    ProviderFailureKind::Policy, format!("Codex rerouted from {from_model} to {to_model}.")));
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
                ProviderFailureKind::Timeout, "Codex Guardian review timed out.".to_owned())),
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
                }),
            },
        }))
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
            ItemStart::AgentMessage(message) => {
                NativeItemKind::AgentMessage(message.classification)
            }
            ItemStart::Reasoning(_) => NativeItemKind::Reasoning,
            ItemStart::CommandExecution(_) | ItemStart::FileChange(_) | ItemStart::ToolCall(_) => {
                unreachable!("message observation requires a message start")
            }
        };
        let item = match self.items.entry(key) {
            Entry::Vacant(entry) => {
                if self.terminal.contains_key(&address.turn_id) {
                    return Err(
                        protocol_error("native message arrived after its turn completed").into(),
                    );
                }
                let item = entry.insert(NativeItem {
                    id: new_item_id(),
                    kind: incoming,
                    text: String::new(),
                    completed: None,
                    tool_outcome: None,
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
                        | (
                            NativeItemKind::AgentMessage(_),
                            NativeItemKind::AgentMessage(_)
                        )
                        | (NativeItemKind::Reasoning, NativeItemKind::Reasoning)
                );
                if !same_kind {
                    return Err(protocol_error(
                        "native item changed from one message kind to another",
                    )
                    .into());
                }
                if let (NativeItemKind::AgentMessage(old), NativeItemKind::AgentMessage(incoming)) =
                    (&mut item.kind, incoming)
                    && incoming != MessageClassification::Unclassified
                    && incoming != *old
                {
                    if *old != MessageClassification::Unclassified || item.completed.is_some() {
                        return Err(protocol_error(
                            "native message classification changed after it was established",
                        )
                        .into());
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
                    return Err(protocol_error(
                        "native message completion conflicts with its previously observed text",
                    )
                    .into());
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
    category: ProviderFailureKind,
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
fn native_exec_reply<'a>(
    output: &'a str,
    address: &TurnAddress,
    events: &mut Vec<AdapterActivity>,
) -> Result<NativeExecReply<'a>> {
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
                return Err(protocol_error(
                    "unified exec output contains duplicate or malformed process identity",
                )
                .into());
            }
        } else if let Some(code) = line.strip_prefix("Process exited with code ") {
            if exited || code.parse::<i32>().is_err() {
                return Err(protocol_error(
                    "unified exec output contains an invalid or duplicate exit status",
                )
                .into());
            }
            exited = true;
        } else if let Some(count) = line.strip_prefix("Original token count: ") {
            if count.parse::<u64>().is_err() {
                events.push(observation_warning(
                    address,
                    "Codex command output has an invalid original token count. Ignored the count.",
                ));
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
        NativeItemKind::Tool(NativeToolKind::Command) => {
            ItemCompletion::CommandExecution(completion)
        }
        NativeItemKind::Tool(NativeToolKind::FileChange) => ItemCompletion::FileChange(completion),
        NativeItemKind::Tool(NativeToolKind::ToolCall) => ItemCompletion::ToolCall(completion),
        NativeItemKind::UserMessage
        | NativeItemKind::AgentMessage(_)
        | NativeItemKind::Reasoning => {
            unreachable!("tool completion only applies to tool items")
        }
    };
    item_event(address, &item.id, ItemEvent::Completed(completion))
}

#[cfg(test)]
mod tests {
    use super::*;

    type TestResult<T> = std::result::Result<T, Box<dyn std::error::Error>>;

    #[test]
    fn protocol_invariant_retains_safe_diagnostic_as_typed_source() {
        let error = protocol_error("native event omitted its admitted turn identity");
        let decoded = CodexDecodeError::Provider(error.clone());
        let source = std::error::Error::source(&error).expect("protocol cause is retained");

        assert!(
            error
                .to_string()
                .contains("native event omitted its admitted turn identity")
        );
        assert_eq!(
            safe_diagnostic(&decoded),
            "native event omitted its admitted turn identity"
        );
        assert_eq!(
            source.to_string(),
            "Codex protocol invariant failed: native event omitted its admitted turn identity"
        );
    }

    #[derive(serde::Serialize)]
    struct Event<'a, P> {
        method: &'a str,
        params: P,
    }

    #[derive(serde::Serialize)]
    #[serde(rename_all = "camelCase")]
    struct Delta<'a> {
        thread_id: &'a str,
        turn_id: &'a str,
        item_id: &'a str,
        delta: &'a str,
    }

    #[derive(serde::Serialize)]
    #[serde(rename_all = "camelCase")]
    struct Interrupted {
        thread_id: &'static str,
        turn: End,
    }

    #[derive(serde::Serialize)]
    struct End {
        id: &'static str,
        status: &'static str,
    }

    #[derive(serde::Serialize)]
    #[serde(rename_all = "camelCase")]
    struct StreamError {
        thread_id: &'static str,
        turn_id: &'static str,
        will_retry: bool,
        error: Disconnect,
    }

    #[derive(serde::Serialize)]
    #[serde(rename_all = "camelCase")]
    struct Disconnect {
        message: &'static str,
        codex_error_info: ErrorKind,
    }

    #[derive(serde::Serialize)]
    #[serde(rename_all = "camelCase")]
    enum ErrorKind {
        ResponseStreamDisconnected {
            #[serde(rename = "httpStatusCode")]
            http_status_code: Option<u16>,
        },
    }

    #[derive(serde::Serialize)]
    #[serde(rename_all = "camelCase")]
    struct ThreadError {
        thread_id: &'static str,
        message: &'static str,
        error: NativeFailure,
    }

    #[derive(serde::Serialize)]
    struct NativeFailure {
        message: Explanation,
        data: &'static str,
    }

    #[derive(serde::Serialize)]
    #[serde(untagged)]
    enum Explanation {
        Text(&'static str),
        Details { data: &'static str },
    }

    #[derive(serde::Serialize)]
    #[serde(tag = "type", rename = "text")]
    struct Text {
        text: &'static str,
    }

    fn event(method: &str, params: impl serde::Serialize) -> NativeMessage {
        crate::transport::protocol::fixture(Event { method, params })
    }

    fn delta(method: &str, item_id: &str, delta: &str) -> NativeMessage {
        event(
            method,
            Delta {
                thread_id: "native",
                turn_id: "turn",
                item_id,
                delta,
            },
        )
    }

    fn stream_error(will_retry: bool) -> NativeMessage {
        event(
            "error",
            StreamError {
                thread_id: "native",
                turn_id: "turn",
                will_retry,
                error: Disconnect {
                    message: "stream disconnected",
                    codex_error_info: ErrorKind::ResponseStreamDisconnected {
                        http_status_code: None,
                    },
                },
            },
        )
    }

    fn thread_error(message: Explanation) -> NativeMessage {
        event(
            "error",
            ThreadError {
                thread_id: "native",
                message: "outer payload",
                error: NativeFailure {
                    message,
                    data: "private payload",
                },
            },
        )
    }

    #[derive(serde::Serialize)]
    #[serde(rename_all = "camelCase")]
    struct ItemEventParams<'a> {
        thread_id: &'a str,
        #[serde(skip_serializing_if = "Option::is_none")]
        turn_id: Option<&'a str>,
        item: Item<'a>,
    }

    #[derive(serde::Serialize)]
    #[serde(tag = "type", rename_all = "camelCase")]
    enum Item<'a> {
        ContextCompaction {
            id: &'a str,
        },
        UserMessage {
            id: &'a str,
            content: [Text; 1],
        },
        #[serde(rename = "commandExecution")]
        CommandEnded {
            id: &'a str,
            status: &'a str,
            #[serde(rename = "aggregatedOutput")]
            aggregated_output: &'a str,
        },
        #[serde(rename = "commandExecution")]
        Process {
            id: &'a str,
            command: &'a str,
            status: &'a str,
            source: &'a str,
            #[serde(rename = "processId")]
            process_id: &'a str,
        },
        AgentMessage {
            id: &'a str,
            phase: Option<&'a str>,
            text: Option<&'a str>,
        },
        CommandExecution {
            id: &'a str,
            command: String,
            cwd: &'a str,
            status: &'a str,
            #[serde(rename = "exitCode")]
            exit_code: Option<i32>,
        },
        #[serde(rename = "function_call_output")]
        Output {
            call_id: &'a str,
            output: String,
        },
    }

    fn item_event_frame(method: &str, item: Item<'_>) -> NativeMessage {
        event(
            method,
            ItemEventParams {
                thread_id: "native",
                turn_id: Some("turn"),
                item,
            },
        )
    }

    /// Resolve in-turn compaction through its native turn even when the thread has older turns.
    #[test]
    fn compaction_keeps_the_native_turn_owner() -> TestResult<()> {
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
            let frame = event(
                method,
                ItemEventParams {
                    thread_id: "native",
                    turn_id: Some("current"),
                    item: Item::ContextCompaction { id: "compaction" },
                },
            );
            let event = normalization.activities(&frame, "")?;
            assert_eq!(
                normalization.activity_address(&event[0]),
                Some(owner.clone())
            );
        }
        let event = normalization.activities(
            &event(
                "item/completed",
                ItemEventParams {
                    thread_id: "native",
                    turn_id: None,
                    item: Item::ContextCompaction { id: "unscoped" },
                },
            ),
            "",
        )?;
        assert_eq!(normalization.activity_address(&event[0]), None);
        Ok(())
    }

    fn admitted_turn() -> TestResult<(CodexNormalization, TurnAddress)> {
        let scope =
            InvocationScope::new(forge_provider_api::testing::root_thread("session"), "one");
        let mut normalization = CodexNormalization::default();
        let address = normalization.admit_turn("native", "turn", &scope)?;
        Ok((normalization, address))
    }

    /// Rejected counters must not mask a later valid report or replace committed usage.
    #[test]
    fn rejected_usage_keeps_the_last_valid_accounting_boundary() -> TestResult<()> {
        #[derive(serde::Serialize)]
        #[serde(rename_all = "camelCase")]
        struct Counts {
            input_tokens: u64,
            cached_input_tokens: u64,
        }
        #[derive(serde::Serialize)]
        struct Report {
            last: Counts,
            total: Counts,
        }
        #[derive(serde::Serialize)]
        #[serde(rename_all = "camelCase")]
        struct Usage {
            thread_id: &'static str,
            turn_id: &'static str,
            token_usage: Report,
        }
        let update = |cached| event("thread/tokenUsage/updated", Usage {
            thread_id: "native",
            turn_id: "turn",
            token_usage: Report {
                last: Counts { input_tokens: 5, cached_input_tokens: cached },
                total: Counts { input_tokens: 11, cached_input_tokens: 4 },
            },
        });
        let (mut normalization, address) = admitted_turn()?;
        let invalid = normalization.activities(&update(6), "")?;
        assert!(matches!(invalid.as_slice(), [AdapterActivity::Warning(_)]));
        assert!(normalization.thread_usage.is_empty());
        assert!(normalization.final_usage(&address).is_empty());
        normalization.activities(&update(2), "")?;
        let accepted = normalization.final_usage(&address);
        assert_eq!(accepted.len(), 1);
        let conflict = normalization.activities(&update(3), "")?;
        assert!(matches!(conflict.as_slice(), [AdapterActivity::Warning(_)]));
        assert_eq!(normalization.final_usage(&address), accepted);
        Ok(())
    }

    /// Refine an admitted message in place and reject conflicting terminal replays.
    #[test]
    fn retained_message_refines_once_and_checks_terminal_replay() -> TestResult<()> {
        let (mut normalization, _) = admitted_turn()?;
        let notification = |method: &str, phase: Option<&str>, text: Option<&str>| {
            item_event_frame(
                method,
                Item::AgentMessage {
                    id: "message",
                    phase,
                    text,
                },
            )
        };

        let started = normalization.activities(&notification("item/started", None, None), "")?;
        let [
            AdapterActivity::Item {
                item_id,
                event: ItemEvent::Started(ItemStart::AgentMessage(start)),
                ..
            },
        ] = started.as_slice()
        else {
            panic!("first observation admits one message: {started:?}");
        };
        assert_eq!(start.classification, MessageClassification::Unclassified);

        let refined = normalization
            .activities(&notification("item/started", Some("commentary"), None), "")?;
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
        assert!(
            normalization
                .activities(
                    &notification(
                        "item/completed",
                        Some("final_answer"),
                        Some("authoritative")
                    ),
                    ""
                )
                .is_err()
        );
        assert!(normalization.activities(&completion, "")?.is_empty());
        Ok(())
    }

    /// Sparse output keeps the original descriptor and final output replaces all earlier text.
    #[test]
    fn tool_output_delta_retains_descriptor_and_terminal_output_is_authoritative() -> TestResult<()>
    {
        let (mut normalization, _) = admitted_turn()?;
        let start = normalization.activities(
            &item_event_frame(
                "item/started",
                Item::CommandExecution {
                    id: "shell",
                    command: "echo old".into(),
                    cwd: ".",
                    status: "inProgress",
                    exit_code: None,
                },
            ),
            "",
        )?;
        let [
            AdapterActivity::Item {
                item_id: original,
                event: ItemEvent::Started(ItemStart::CommandExecution(descriptor)),
                ..
            },
            AdapterActivity::Item {
                event:
                    ItemEvent::Tool {
                        event: ToolItemEvent::ExecutionStarted,
                    },
                ..
            },
        ] = start.as_slice()
        else {
            panic!("expected command start and execution timing, got {start:?}");
        };

        let delta = normalization.activities(
            &delta("item/commandExecution/outputDelta", "shell", "old"),
            "",
        )?;
        assert!(
            matches!(delta.as_slice(), [AdapterActivity::Item {
            item_id,
            event: ItemEvent::Tool { event: ToolItemEvent::Output(TextUpdate::Append(text)) },
            ..
        }] if item_id == original && text == "old"),
            "{delta:?}"
        );

        let terminal = item_event_frame(
            "item/completed",
            Item::CommandEnded {
                id: "shell",
                status: "completed",
                aggregated_output: "",
            },
        );
        let completed = normalization.activities(&terminal, "")?;
        assert!(
            matches!(completed.as_slice(), [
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
            && completion.output.as_deref() == Some("")),
            "{completed:?}"
        );
        assert!(normalization.activities(&terminal, "")?.is_empty());
        Ok(())
    }

    /// Codex abandons the answer it is streaming when a steer reaches the turn and never
    /// records it, so the steer's native user message ends that draft as interrupted at once,
    /// and a late fragment of the abandoned draft is ignored rather than rejected.
    #[tokio::test]
    async fn a_delivered_steer_interrupts_the_streaming_draft() -> TestResult<()> {
        let (mut normalization, _) = admitted_turn()?;
        let mut output = CodexOutput::default();
        for notification in [
            item_event_frame(
                "item/started",
                Item::AgentMessage {
                    id: "draft",
                    phase: Some("final_answer"),
                    text: Some(""),
                },
            ),
            delta("item/agentMessage/delta", "draft", "A Bloom filter answers"),
            item_event_frame(
                "item/started",
                Item::UserMessage {
                    id: "steer",
                    content: [Text {
                        text: "Also mention the word anchor once.",
                    }],
                },
            ),
            delta("item/agentMessage/delta", "draft", " a narrow question"),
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
    fn only_an_error_codex_will_not_retry_is_attributed_to_the_turn() -> TestResult<()> {
        let (mut normalization, address) = admitted_turn()?;
        let retried = normalization.activities(&stream_error(true), "")?;
        assert!(matches!(retried.as_slice(), [AdapterActivity::Turn {
            event: TurnMetadataEvent::Status(Some(status)), ..
        }] if status.as_str().contains("Retrying")));
        let terminal = normalization.activities(&stream_error(false), "")?;
        assert!(
            matches!(terminal.as_slice(), [AdapterActivity::Turn {
                thread_id,
                turn_id,
                event: TurnMetadataEvent::Error { error, message },
            }] if thread_id == &address.thread_id
                && turn_id == &address.turn_id
                && message.as_deref() == Some("stream disconnected")
                && error.kind() == ProviderFailureKind::Transport),
            "{terminal:#?}"
        );
        for (frame, expected) in [
            (
                thread_error(Explanation::Text("  unknown Ω\nsecond line ")),
                Some("  unknown Ω\nsecond line "),
            ),
            (thread_error(Explanation::Text("  ")), None),
            (
                thread_error(Explanation::Details {
                    data: "private payload",
                }),
                None,
            ),
        ] {
            let events = normalization.activities(&frame, "")?;
            assert!(matches!(events.as_slice(), [AdapterActivity::Thread {
                thread_id,
                event: ThreadEvent::Error { message, .. },
            }] if thread_id == &address.thread_id && message.as_deref() == expected));
        }
        Ok(())
    }

    /// Only successful reported command reads produce instruction activity at their admitted turn.
    #[tokio::test]
    async fn instruction_reads_follow_reported_commands_and_original_owners() -> TestResult<()> {
        let (mut normalization, address) = admitted_turn()?;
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
                let frame = item_event_frame(
                    method,
                    Item::CommandExecution {
                        id: native_id,
                        command: format!("cat {path}"),
                        cwd: &workspace,
                        status: if completed { status } else { "inProgress" },
                        exit_code: completed.then_some(exit_code),
                    },
                );
                normalization
                    .normalize(&frame, &mut output, None, &workspace)
                    .await?;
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
    fn raw_yield_evidence_checks_owner_process_and_ignores_stdout_spoofing() -> TestResult<()> {
        for (reported_process, stdout_spoof, expected) in [
            ("42", false, true),
            ("99", false, false),
            ("42", true, false),
        ] {
            let (mut normalization, address) = admitted_turn()?;
            normalization.activities(
                &item_event_frame(
                    "item/started",
                    Item::Process {
                        id: "command",
                        command: "server",
                        status: "inProgress",
                        source: "unifiedExecStartup",
                        process_id: "42",
                    },
                ),
                "",
            )?;
            let output = if stdout_spoof {
                "Wall time: 0.0100 seconds\nProcess exited with code 0\nOutput:\nProcess running with session ID 42".to_owned()
            } else {
                format!(
                    "Chunk ID: native-chunk\nWall time: 0.0100 seconds\nProcess running with session ID {reported_process}\nOriginal token count: 2\nOutput:\nready"
                )
            };
            let result = normalization.activities(
                &item_event_frame(
                    "rawResponseItem/completed",
                    Item::Output {
                        call_id: "command",
                        output,
                    },
                ),
                "",
            );
            assert_eq!(normalization.has_pending_background_tools(), expected);
            assert_eq!(result.is_ok(), reported_process == "42");
            normalization.activities(
                &event(
                    "turn/completed",
                    Interrupted {
                        thread_id: "native",
                        turn: End {
                            id: "turn",
                            status: "interrupted",
                        },
                    },
                ),
                "",
            )?;
            assert!(!normalization.has_unresolved_sessions(&address));
            assert_eq!(normalization.has_pending_background_tools(), expected);
            if !expected {
                let late_output = normalization.activities(&item_event_frame("rawResponseItem/completed", Item::Output { call_id: "command", output: "Chunk ID: native-chunk\nWall time: 0.0100 seconds\nProcess running with session ID 42\nOriginal token count: 2\nOutput:\nready".into() }), "")?;
                assert!(late_output.is_empty());
                assert!(!normalization.has_pending_background_tools());
            }
        }
        Ok(())
    }
}
