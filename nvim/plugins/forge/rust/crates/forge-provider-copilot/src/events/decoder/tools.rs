//! Translate Copilot tool declarations, execution updates, and sandbox outcomes.

use super::{CopilotEventDecoder, ItemAddress, NativeTurn, ReplayDigest, allocated_item_id};
use crate::tools::semantics::{NativeToolDescription, NativeToolKind};
use crate::transport::wire::{Identity, ToolEvent, ToolRequest, fields};
use copilot_sdk::SessionEvent;
use forge_provider_api::change::ProviderChangeSet;
use forge_provider_api::{
    AdapterActivity, AdapterActivityWriter, FinishedItem, InspectableArguments, InvocationScope,
    ItemEvent, ItemStart, ProviderError, ProviderErrorKind, SanitizedMessage, TextUpdate, ThreadId,
    ToolDescriptor, ToolDiagnostic, ToolInputUpdate, ToolItemEvent, ToolOutcome, ToolSnapshot,
    TurnAddress,
};
use forge_provider_runtime::error::LockUnpoisoned;
use serde::Deserialize;
use std::collections::HashMap;

#[derive(Deserialize)]
#[serde(tag = "kind", rename_all = "snake_case", rename_all_fields = "camelCase")]
enum SandboxDecision<'a> {
    AccessDenied {
        tool_call_id: Option<&'a str>,
        control: &'a str,
        denial_class: &'a str,
        denied_resource: Option<&'a str>,
    },
    BypassDecided { outcome: &'a str },
    PermissiveRetryDecided { outcome: &'a str },
    PolicyResolved { outcome: &'a str },
    #[serde(other)]
    Other,
}

/// Turn and publication state borrowed while applying a native tool notification.
pub(super) struct ToolContext<'a> {
    pub(super) source: &'a str,
    pub(super) turns: &'a HashMap<String, NativeTurn>,
    pub(super) settled_root: Option<&'a str>,
    pub(super) invocation_settled: bool,
    pub(super) workspace: &'a str,
    pub(super) spill_directory: Option<&'a crate::file_change::SpillDirectory>,
    pub(super) callbacks: Option<&'a dyn crate::provider::callbacks::NativeCallbackRouter>,
    pub(super) instructions: &'a std::sync::Mutex<forge_provider_runtime::instructions::InstructionTracker>,
}

/// Keep native tool IDs scoped to the SDK event source and the owning turn decoder.
#[derive(Default)]
pub(super) struct ToolEvents {
    calls: HashMap<(String, String), NativeTool>,
    pending_input: HashMap<(String, String), String>,
}

impl ToolEvents {
    /// Match a tool call already translated in this invocation.
    pub(super) fn has_call(&self, call: &str) -> bool {
        self.calls.keys().any(|(_, id)| id == call)
    }

    /// Find the normalized address of a tool from the same native source.
    pub(super) fn address(&self, source: &str, call: &str) -> Option<&ItemAddress> {
        self.calls
            .get(&(source.to_owned(), call.to_owned()))
            .map(|tool| &tool.address)
    }

    /// Find a running tool for a native progress message.
    pub(super) fn active_address(&self, source: &str, call: &str) -> Option<&ItemAddress> {
        self.calls
            .get(&(source.to_owned(), call.to_owned()))
            .filter(|tool| !tool.finished)
            .map(|tool| &tool.address)
    }

    /// Find the tool's turn when it belongs to this invocation.
    pub(super) fn callback_address(&self, call: &str, scope: &InvocationScope) -> Option<TurnAddress> {
        self.calls
            .iter()
            .find(|((_, id), tool)| id == call && &tool.address.turn.scope == scope)
            .map(|(_, tool)| tool.address.turn.clone())
    }

    /// Check for a foreground tool whose execution has not ended.
    pub(super) fn has_unfinished(&self, thread: &ThreadId) -> bool {
        self.calls.values().any(|tool| !tool.finished && &tool.address.turn.thread_id == thread)
    }

    /// Mark interrupted foreground tools before collecting callbacks.
    pub(super) async fn interrupt(
        &mut self,
        thread: &ThreadId,
        sink: &AdapterActivityWriter,
    ) -> Result<(), ProviderError> {
        for tool in self.calls.values_mut().filter(|tool| {
            !tool.finished && &tool.address.turn.thread_id == thread
        }) {
            sink.send_wait(tool.address.activity(finished_tool(tool.kind, ToolOutcome::Interrupted)))
                .await?;
            tool.finished = true;
        }
        Ok(())
    }

    /// Append native tool arguments or retain them until the tool's start.
    pub(super) async fn input_delta(
        &mut self,
        source: &str,
        event: &SessionEvent,
        sink: &AdapterActivityWriter,
    ) -> Result<(), ProviderError> {
        #[derive(Default, serde::Deserialize)]
        #[serde(rename_all = "camelCase")]
        struct Input<'a> {
            input_delta: Option<&'a str>,
        }
        let id = fields::<Identity>(&event.data)
            .tool_call_id
            .ok_or_else(|| CopilotEventDecoder::protocol("Copilot tool input omitted toolCallId"))?;
        if let Some(text) = fields::<Input>(&event.data).input_delta {
            if let Some(tool) = self.calls.get(&(source.to_owned(), id.into())) {
                sink.send_wait(tool.address.activity(ItemEvent::Tool {
                    event: ToolItemEvent::Input(ToolInputUpdate::Text(TextUpdate::Append(
                        text.into(),
                    ))),
                }))
                .await?;
            } else {
                self.pending_input
                    .entry((source.to_owned(), id.into()))
                    .or_default()
                    .push_str(text);
            }
        } else {
            CopilotEventDecoder::observation_warning(sink, "Copilot sent a malformed tool input fragment. Skipped the fragment.").await;
        }
        Ok(())
    }

    /// Publish or reconcile a native tool declaration.
    pub(super) async fn request(
        &mut self,
        context: &ToolContext<'_>,
        request: ToolRequest,
        sink: &AdapterActivityWriter,
    ) -> Result<(), ProviderError> {
        let id = request
            .tool_call_id
            .or(request.id)
            .ok_or_else(|| CopilotEventDecoder::protocol("Copilot tool request omitted toolCallId"))?;
        let key = (context.source.into(), id.clone());
        if (context.settled_root == Some(context.source)
            || context.turns.get(context.source).is_some_and(|turn| turn.settled))
            && !self.calls.contains_key(&key)
        {
            return Err(CopilotEventDecoder::protocol(
                "new foreground tool follows native completion",
            ));
        }
        let name = request
            .name
            .or(request.tool_name)
            .ok_or_else(|| CopilotEventDecoder::protocol("Copilot tool request omitted tool name"))?;
        let arguments = request.arguments;
        #[derive(Default, serde::Deserialize)]
        struct Edit<'a> {
            command: Option<&'a str>,
        }
        let file_tool = matches!(name.as_str(), "apply_patch" | "edit" | "create")
            || name == "str_replace_editor"
                && matches!(
                    fields::<Edit>(&arguments).command,
                    Some("str_replace" | "create" | "insert" | "undo_edit")
                );
        let NativeToolDescription {
            name,
            title,
            semantics,
            arguments,
            kind,
        } = crate::tools::semantics::normalize_invocation(
            NativeToolDescription {
                semantics: Default::default(),
                kind: if file_tool {
                    NativeToolKind::FileChange
                } else {
                    NativeToolKind::ToolCall
                },
                title: forge_provider_runtime::tool_display::call_title(&name, &arguments)
                    .unwrap_or_else(|| name.clone()),
                name,
                arguments,
            },
            context.workspace,
        );
        let descriptor = ToolDescriptor {
            name,
            title,
            semantics,
            arguments: InspectableArguments::new(arguments),
        };
        if let Some(existing) = self.calls.get_mut(&key) {
            if existing.kind != kind || existing.finished && existing.descriptor != descriptor {
                return Err(CopilotEventDecoder::protocol(
                    "tool replay conflicts with its immutable item",
                ));
            }
            if existing.descriptor != descriptor {
                sink.send_wait(existing.address.activity(ItemEvent::Tool {
                    event: ToolItemEvent::DescriptorUpdated(descriptor.clone()),
                }))
                .await?;
                existing.descriptor = descriptor;
            }
            return Ok(());
        }
        let address = ItemAddress {
            turn: super::turn_address(context.turns, context.source)?,
            item_id: allocated_item_id(),
            reasoning: false,
        };
        sink.send_wait(address.activity(tool_start(kind, descriptor.clone())))
            .await?;
        if let Some(callbacks) = context.callbacks {
            callbacks
                .observe_native_tool_item(&id, &address.item_id)
                .await;
        }
        let input = self.pending_input.remove(&key).unwrap_or_default();
        if !input.is_empty() {
            sink.send_wait(address.activity(ItemEvent::Tool {
                event: ToolItemEvent::Input(ToolInputUpdate::Text(TextUpdate::Append(
                    input,
                ))),
            }))
            .await?;
        }
        self.calls.insert(
            key,
            NativeTool {
                address,
                kind,
                descriptor,
                started: false,
                finished: false,
                output_sequence: None,
                output_chunks: HashMap::new(),
                final_native: None,
                has_changes: false,
                sandbox_denial: None,
            },
        );
        Ok(())
    }

    /// Apply execution, output, and terminal evidence to the original tool item.
    pub(super) async fn apply(
        &mut self,
        event: &SessionEvent,
        context: &ToolContext<'_>,
        sink: &AdapterActivityWriter,
    ) -> Result<(), ProviderError> {
        let detail: ToolEvent = fields(&event.data);
        let mut changes = crate::events::decode::provider_change_set(fields(&event.data));
        let Some(id) = detail
            .tool_call_id
            .or(detail.id)
            .filter(|id| !id.trim().is_empty())
        else {
            if changes.is_empty()
                && matches!(
                    event.event_type.as_str(),
                    "tool.shell_output"
                        | "tool.execution_partial_result"
                        | "tool.execution_progress"
                )
            {
                tracing::warn!("Copilot tool progress omitted its tool ID");
                return Ok(());
            }
            return Err(CopilotEventDecoder::protocol("Copilot tool event omitted identity"));
        };
        let shell_chunk = if event.event_type == "tool.shell_output" {
            let Some(chunk) = detail.sequence.zip(detail.text) else {
                CopilotEventDecoder::observation_warning(sink, "Copilot sent an incomplete shell output fragment. Skipped the fragment.").await;
                return Ok(());
            };
            Some(chunk)
        } else {
            None
        };
        let progress = detail.partial_output.or(detail.progress_message)
            .or(detail.text).or(detail.output).or(detail.chunk);
        if matches!(event.event_type.as_str(), "tool.execution_partial_result" | "tool.execution_progress")
            && progress.is_none() && changes.is_empty()
        {
            CopilotEventDecoder::observation_warning(sink, "Copilot sent malformed tool progress. Skipped the observation.").await;
            return Ok(());
        }
        let key = (context.source.into(), id.to_owned());
        if !self.calls.contains_key(&key) {
            self.request(context, fields(&event.data), sink).await?;
        }
        let tool = self.calls.get_mut(&key).expect("tool request inserted");
        if let Some((sequence, chunk)) = shell_chunk
            && !tool.record_output_chunk(sequence, chunk, sink).await?
        {
            return Ok(());
        }
        if event.event_type == "tool.execution_start" {
            return tool.start_execution(changes, sink).await;
        }
        let complete = event.event_type == "tool.execution_complete";
        if complete
            && tool.check_terminal_replay(event, detail.success, &changes, context.invocation_settled, sink).await?
        {
            return Ok(());
        }
        let succeeded = complete && detail.success == Some(true);
        let detailed = detail
            .result
            .as_ref()
            .and_then(|result| result.detailed_content.as_ref());
        let text = if complete {
            match detailed {
                Some(field) => field.0,
                None => detail.result.as_ref().and_then(|result| result.content),
            }
            .map(strip_ansi_escapes::strip_str)
        } else {
            progress.map(str::to_owned)
        };
        if complete
            && succeeded
            && changes.is_empty()
            && !tool.has_changes
            && tool.kind == NativeToolKind::FileChange
        {
            match crate::file_change::from_result(
                text.as_deref().unwrap_or_default(),
                context.workspace,
                context.spill_directory,
            )
            .await
            {
                Ok(reported) => changes = reported,
                Err(_) => {
                    sink.send_wait(AdapterActivity::Warning(
                        forge_provider_api::ProviderWarning {
                            scope: forge_provider_api::WarningScope::Thread {
                                thread_id: sink.scope().thread_id().clone(),
                            },
                            kind: forge_provider_api::ProviderWarningKind::NativeNotice {
                                category: ProviderErrorKind::Protocol,
                            },
                            severity: forge_provider_api::ProviderNoticeSeverity::Warning,
                            message: SanitizedMessage::new(
                                "Provider file changes could not be normalized",
                            )
                            .expect("static diagnostic is nonempty"),
                        },
                    ))
                    .await?;
                }
            }
        }
        let retain_streamed_output =
            complete && tool.output_sequence.is_some() && detailed.is_none();
        let denial = tool.sandbox_denial.as_ref().map(SanitizedMessage::as_str)
            .or_else(|| crate::events::decode::denial_reason(&detail));
        let failed = complete && (detail.success == Some(false) || detail.error.is_some());
        let failure_message = if failed && !succeeded && denial.is_none() {
            detail
                .error
                .as_ref()
                .and_then(|error| error.message)
                .map(strip_ansi_escapes::strip_str)
                .filter(|message| !message.trim().is_empty())
        } else {
            None
        };
        let final_output = text.as_deref().filter(|_| !retain_streamed_output);
        let additional_error = failure_message
            .as_deref()
            .filter(|message| !final_output.is_some_and(|output| output.contains(message)));
        let has_output =
            final_output.is_some_and(|output| !output.is_empty()) || retain_streamed_output;
        if let Some(text) = text.filter(|_| !retain_streamed_output) {
            let update = if event.event_type == "tool.shell_output" {
                TextUpdate::Append(text)
            } else {
                TextUpdate::Replace(text)
            };
            sink.send_wait(tool.address.activity(ItemEvent::Tool {
                event: ToolItemEvent::Output(update),
            }))
            .await?;
        }
        if let Some(message) = additional_error {
            // Keep the actual error with tool output, not in sanitized transport metadata.
            let update = if has_output {
                TextUpdate::Append(format!("\n{message}"))
            } else {
                TextUpdate::Replace(message.to_owned())
            };
            sink.send_wait(tool.address.activity(ItemEvent::Tool {
                event: ToolItemEvent::Output(update),
            }))
            .await?;
        }
        let outcome = if !complete || tool.finished {
            None
        } else if succeeded {
            Some(ToolOutcome::Succeeded)
        } else if let Some(reason) = denial {
            Some(ToolOutcome::Denied {
                reason: forge_provider_api::diagnostic::SanitizedMessage::new(reason)
                    .expect("static denial is nonempty"),
            })
        } else if failed {
            Some(ToolOutcome::Failed {
                diagnostic: ToolDiagnostic {
                    kind: crate::error::tool_failure_kind(&detail),
                    message: SanitizedMessage::new(if failure_message.is_some() {
                        "Copilot reported a tool failure"
                    } else {
                        "Copilot reported failure without an error message"
                    })
                    .expect("static diagnostic is nonempty"),
                },
            })
        } else {
            Some(ToolOutcome::Unknown)
        };
        tool.publish_changes(changes, sink).await?;
        if let Some(outcome) = outcome {
            let activity = tool.address.activity(finished_tool(tool.kind, outcome));
            let reads = {
                let mut tracker = context.instructions.lock_unpoisoned();
                tracker.observe(
                    &tool
                        .address
                        .activity(tool_start(tool.kind, tool.descriptor.clone())),
                    context.workspace,
                );
                tracker.observe(&activity, context.workspace)
            };
            sink.send_wait(activity).await?;
            for read in reads {
                sink.send_wait(read).await?;
            }
            tool.finished = true;
            tool.final_native = Some((ReplayDigest::payload(event), detail.success));
        }
        Ok(())
    }

    /// Record tool denials and report session-level sandbox decisions.
    pub(super) async fn sandbox_decision(
        &mut self,
        thread: &str,
        event: &SessionEvent,
        sink: &AdapterActivityWriter,
    ) -> Result<(), ProviderError> {
        use forge_provider_api::ProviderNoticeSeverity::{Info, Warning};
        let Ok(decision) = SandboxDecision::deserialize(&event.data) else {
            return Ok(());
        };
        let (severity, message) = match decision {
            SandboxDecision::AccessDenied { tool_call_id, control, denial_class, denied_resource } => {
                self.record_sandbox_denial(thread, tool_call_id, control, denial_class, denied_resource);
                return Ok(());
            }
            SandboxDecision::BypassDecided { outcome: "approved" } =>
                (Warning, "Copilot approved a command outside the sandbox"),
            SandboxDecision::PermissiveRetryDecided { outcome: "approved" } =>
                (Warning, "Copilot approved a permissive sandbox retry"),
            SandboxDecision::PermissiveRetryDecided { outcome: "declined" } =>
                (Info, "Copilot declined a permissive sandbox retry"),
            SandboxDecision::PolicyResolved { outcome: "degraded" } =>
                (Warning, "Copilot resolved a degraded sandbox policy"),
            _ => return Ok(()),
        };
        if let Some(activity) = crate::events::notice::activity(
            sink.scope().thread_id(), severity, ProviderErrorKind::Policy, message,
        ) {
            sink.send_wait(activity).await?;
        }
        Ok(())
    }

    fn record_sandbox_denial(
        &mut self,
        thread: &str,
        tool_call_id: Option<&str>,
        control: &str,
        denial_class: &str,
        denied_resource: Option<&str>,
    ) {
        if let Some(id) = tool_call_id
            && let Some(tool) = self.calls.get_mut(&(thread.to_owned(), id.to_owned()))
            && !tool.finished
        {
            let resource = denied_resource.map(|resource| format!(" for {resource}")).unwrap_or_default();
            tool.sandbox_denial = SanitizedMessage::new(
                format!("Copilot sandbox denied {control} access{resource} ({denial_class})"),
            ).ok();
        }
    }

}

struct NativeTool {
    address: ItemAddress,
    kind: NativeToolKind,
    descriptor: ToolDescriptor,
    started: bool,
    finished: bool,
    output_sequence: Option<u64>,
    output_chunks: HashMap<u64, String>,
    final_native: Option<(ReplayDigest, Option<bool>)>,
    has_changes: bool,
    sandbox_denial: Option<SanitizedMessage>,
}

impl NativeTool {
    async fn start_execution(
        &mut self,
        changes: ProviderChangeSet,
        sink: &AdapterActivityWriter,
    ) -> Result<(), ProviderError> {
        if !self.started && !self.finished {
            sink.send_wait(self.address.activity(ItemEvent::Tool {
                event: ToolItemEvent::ExecutionStarted,
            }))
            .await?;
            self.started = true;
        }
        self.publish_changes(changes, sink).await
    }

    async fn publish_changes(
        &mut self,
        changes: ProviderChangeSet,
        sink: &AdapterActivityWriter,
    ) -> Result<(), ProviderError> {
        if changes.is_empty() {
            return Ok(());
        }
        self.has_changes = true;
        sink.send_wait(self.address.activity(ItemEvent::Tool {
            event: ToolItemEvent::Changes(changes),
        }))
        .await?;
        Ok(())
    }

    /// Record one output sequence before appending text. Skip identical replays.
    async fn record_output_chunk(
        &mut self,
        sequence: u64,
        chunk: &str,
        sink: &AdapterActivityWriter,
    ) -> Result<bool, ProviderError> {
        if let Some(previous) = self.output_chunks.get(&sequence) {
            if previous != chunk {
                return Err(CopilotEventDecoder::protocol(
                    "shell output sequence conflicts with retained text",
                ));
            }
            return Ok(false);
        }
        if self
            .output_sequence
            .is_some_and(|previous| sequence < previous)
        {
            return Err(CopilotEventDecoder::protocol("shell output sequence arrived out of order"));
        }
        if self
            .output_sequence
            .is_some_and(|previous| previous.checked_add(1) != Some(sequence))
        {
            sink.send_wait(AdapterActivity::Warning(
                forge_provider_api::ProviderWarning {
                    scope: forge_provider_api::WarningScope::Thread {
                        thread_id: sink.scope().thread_id().clone(),
                    },
                    kind: forge_provider_api::ProviderWarningKind::NativeNotice {
                        category: ProviderErrorKind::Protocol,
                    },
                    severity: forge_provider_api::ProviderNoticeSeverity::Warning,
                    message: SanitizedMessage::new(
                        "Provider tool output sequence was incomplete",
                    )
                    .expect("static diagnostic is nonempty"),
                },
            ))
            .await?;
        }
        self.output_chunks.insert(sequence, chunk.to_owned());
        self.output_sequence = Some(sequence);
        Ok(true)
    }

    /// Keep the first terminal report and retract a conflicting success claim if allowed.
    async fn check_terminal_replay(
        &mut self,
        event: &SessionEvent,
        reported_success: Option<bool>,
        changes: &ProviderChangeSet,
        invocation_settled: bool,
        sink: &AdapterActivityWriter,
    ) -> Result<bool, ProviderError> {
        let Some((digest, success)) = &mut self.final_native else {
            return Ok(false);
        };
        if digest != &ReplayDigest::payload(event) {
            if !changes.is_empty() {
                return Err(CopilotEventDecoder::protocol(
                    "tool completion replay conflicts with retained file changes",
                ));
            }
            tracing::warn!("Copilot reported conflicting tool completion data");
            if !invocation_settled
                && success.is_some()
                && reported_success.is_some()
                && *success != reported_success
                && self.sandbox_denial.is_none()
            {
                sink.send_wait(self.address.activity(ItemEvent::Tool {
                    event: ToolItemEvent::OutcomeUnconfirmed,
                }))
                .await?;
                *success = None;
            }
        }
        Ok(true)
    }
}

/// Admit a native operation with a stable item type.
fn tool_start(kind: NativeToolKind, descriptor: ToolDescriptor) -> ItemEvent {
    ItemEvent::Started(match kind {
        NativeToolKind::Command => ItemStart::CommandExecution(descriptor),
        NativeToolKind::FileChange => ItemStart::FileChange(descriptor),
        NativeToolKind::ToolCall => ItemStart::ToolCall(descriptor),
    })
}

/// Complete the originally admitted operation type without inventing absent snapshots.
fn finished_tool(kind: NativeToolKind, outcome: ToolOutcome) -> ItemEvent {
    let snapshot = ToolSnapshot {
        outcome,
        descriptor: None,
        output: None,
        changes: Default::default(),
    };
    ItemEvent::Completed(match kind {
        NativeToolKind::Command => FinishedItem::CommandExecution(snapshot),
        NativeToolKind::FileChange => FinishedItem::FileChange(snapshot),
        NativeToolKind::ToolCall => FinishedItem::ToolCall(snapshot),
    })
}

