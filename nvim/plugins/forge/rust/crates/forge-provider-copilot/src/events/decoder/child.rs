//! Retain one native child launch and recover missing durable reply snapshots.

use super::CopilotEventDecoder;
use crate::events::message_state::CopilotPhaseMetadata;
use crate::transport::wire::{Identity, fields};
use copilot_sdk::SessionEvent;
use forge_provider_api::ProviderError;
use std::collections::HashSet;

/// Retain the native lease and independent content reducer through terminal evidence.
pub(super) struct NativeChild {
    pub(super) launch: String,
    pub(super) interaction: Option<String>,
    pub(super) role: String,
    pub(super) configured: Option<copilot_sdk::session_events::SubagentConfiguredData>,
    pub(super) call: String,
    pub(super) agent: forge_provider_runtime::agent::AgentPublisher,
    pub(super) decoder: CopilotEventDecoder,
}

impl NativeChild {
    /// Recover the last verified child reply from its native launch window.
    pub(super) async fn recover_messages<F>(
        &mut self,
        actor: &str,
        terminal: &str,
        read: impl FnMut(copilot_sdk::rpc::EventLogReadRequest) -> F,
    ) -> Result<(), ProviderError>
    where
        F: Future<Output = Option<copilot_sdk::types::EventsReadResultWithMetadata>> + Send,
    {
        if let Some(snapshot) = self.reply_snapshot(actor, terminal, read).await {
            self.decoder
                .message(&snapshot, actor, self.agent.writer())
                .await?;
        }
        Ok(())
    }

    /// Read only the current launch's durable snapshots. SDK pages are chronological
    /// even in reverse reads. Do not publish anything before proving both boundaries.
    async fn reply_snapshot<F>(
        &self,
        actor: &str,
        terminal: &str,
        mut read: impl FnMut(copilot_sdk::rpc::EventLogReadRequest) -> F,
    ) -> Option<SessionEvent>
    where
        F: Future<Output = Option<copilot_sdk::types::EventsReadResultWithMetadata>> + Send,
    {
        use copilot_sdk::rpc::{EventLogReadRequest, EventsCursorStatus, EventsReadDirection};
        #[derive(serde::Deserialize)]
        #[serde(rename_all = "camelCase")]
        struct Reply<'a> {
            message_id: &'a str,
            content: &'a str,
            phase: Option<&'a str>,
            // A tool request means the text is a preamble. Never replay its arguments.
            tool_requests: Option<Vec<serde::de::IgnoredAny>>,
        }
        let mut cursor = None;
        let mut seen = HashSet::new();
        let mut snapshot: Option<SessionEvent> = None;
        let mut ended = false;
        loop {
            let page = read(EventLogReadRequest {
                agent_ids: Some(vec![actor.to_owned()]),
                direction: Some(EventsReadDirection::Backward),
                include_ephemeral: Some(false),
                wait_ms: Some(0),
                cursor,
                ..Default::default()
            })
            .await?;
            if page.cursor_status != EventsCursorStatus::Ok {
                return None;
            }
            for entry in page.events.into_iter().rev() {
                let event = entry.event;
                if event.agent_id.as_deref() != Some(actor)
                    || entry.checkpoint == Some(true)
                    || event.ephemeral == Some(true)
                    || event.id.trim().is_empty()
                {
                    continue;
                }
                let identity: Identity = fields(&event.data);
                match event.event_type.as_str() {
                    "subagent.completed"
                        if event.id == terminal
                            && identity.tool_call_id == Some(self.call.as_str())
                            && !ended =>
                    {
                        ended = true
                    }
                    "subagent.started"
                        if event.id == self.launch
                            && identity.tool_call_id == Some(self.call.as_str())
                            && ended =>
                    {
                        return snapshot;
                    }
                    "subagent.started" | "subagent.completed" | "subagent.failed" => return None,
                    "assistant.message" if ended => {
                        let reply: Reply<'_> = serde::Deserialize::deserialize(&event.data).ok()?;
                        if let Some(previous) = &snapshot {
                            if fields::<Identity>(&previous.data).message_id
                                == Some(reply.message_id)
                            {
                                return None;
                            }
                            continue;
                        }
                        if reply.content.trim().is_empty()
                            || reply.tool_requests.is_some_and(|tools| !tools.is_empty())
                            || !self.decoder.message.can_recover(
                                actor,
                                reply.message_id,
                                CopilotPhaseMetadata::parse(reply.phase),
                            )
                        {
                            return None;
                        }
                        snapshot = Some(event);
                    }
                    _ => {}
                }
            }
            if !page.has_more || !seen.insert(page.cursor.clone()) {
                return None;
            }
            cursor = Some(page.cursor);
        }
    }
}
