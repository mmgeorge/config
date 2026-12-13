//! Validates resumed native history before admitting another model request.

use super::request::SdkRequest;
use forge_provider_api::{ProviderError, ProviderFailureKind, ProviderOperation};
use github_copilot_sdk::SessionEvent;
use github_copilot_sdk::rpc::{
    EventLogReadRequest, EventsAgentScope, EventsCursorStatus, HistoryTruncateRequest,
};
use github_copilot_sdk::session_events::{
    AssistantMessageData, SessionEventType, ToolExecutionCompleteData,
};
use std::collections::{HashMap, HashSet};

type Result<T> = std::result::Result<T, ProviderError>;

/// Records a native suffix repair without changing the user's submitted input.
///
/// The next prompt reports it as [`forge_provider_api::forge::Notice::HistoryRepaired`].
#[derive(Clone)]
pub struct HistoryRepair;

/// Remove a proven incomplete trailing suffix in one cut, then verify repair.
pub async fn repair(session: &super::handle::CopilotSession) -> Result<Option<HistoryRepair>> {
    let session = session.inner.as_ref();
    let history = read_history(session).await?;
    let Some(event_id) = repair_cut(&history)? else {
        return Ok(None);
    };
    let preserved = history
        .iter()
        .take_while(|event| event.id != event_id)
        .map(|event| event.id.as_str())
        .collect::<Vec<_>>();
    let result = session
        .rpc()
        .history()
        .truncate(HistoryTruncateRequest { event_id })
        .trace_request("session.history.truncate")
        .await
        .map_err(|error| {
            super::error::sdk_failure(
                ProviderOperation::ThreadOpen,
                ProviderFailureKind::Transport,
                &error,
            )
        })?;
    if result.events_removed == 0 {
        return Err(failure(ProviderFailureKind::Protocol));
    }
    let repaired = read_history(session).await?;
    if !repaired.iter().map(|event| event.id.as_str()).eq(preserved)
        || incomplete_suffix(&repaired)?.is_some()
        || unanswered_request(&repaired).is_some()
    {
        return Err(failure(ProviderFailureKind::Protocol));
    }
    Ok(Some(HistoryRepair))
}

/// Choose the one event at which truncation leaves a settled history.
///
/// An incomplete tool call is cut at the message that declared it. When the request that turn
/// answered was itself left unanswered before that declaration, removing only the call would
/// leave the request as the history's last word, which the next prompt's turn would carry out
/// and which verification rejects, so the cut moves back to that `user.message`.
fn repair_cut(history: &[SessionEvent]) -> Result<Option<String>> {
    let Some(boundary) = incomplete_suffix(history)? else {
        return Ok(unanswered_request(history));
    };
    let index = history
        .iter()
        .position(|event| event.id == boundary)
        .ok_or_else(|| failure(ProviderFailureKind::Protocol))?;
    Ok(Some(
        unanswered_request(&history[..index]).unwrap_or(boundary),
    ))
}

/// Read the entire persisted history of every agent without imposing a content limit.
///
/// Copilot chains each persisted event to the one appended before it, whichever agent wrote
/// it, so an abort recorded while a delegated agent runs names that agent's event as its
/// parent. The primary scope omits those events and breaks the ancestry that proves an abort
/// closed a call; every other check reads only main-agent events.
async fn read_history(session: &github_copilot_sdk::session::Session) -> Result<Vec<SessionEvent>> {
    let mut cursor = None;
    let mut history = Vec::new();
    let mut seen_cursor = HashSet::new();
    loop {
        let page = session
            .rpc()
            .event_log()
            .read(EventLogReadRequest {
                agent_ids: None,
                direction: None,
                include_ephemeral: Some(false),
                agent_scope: Some(EventsAgentScope::All),
                cursor: cursor.clone(),
                max: None,
                types: Some(serde_json::Value::from("*")),
                wait_ms: Some(0),
            })
            .trace_request("session.eventLog.read")
            .await
            .map_err(|error| {
                super::error::sdk_failure(
                    ProviderOperation::ThreadOpen,
                    ProviderFailureKind::Transport,
                    &error,
                )
            })?;
        if page.cursor_status != EventsCursorStatus::Ok {
            return Err(failure(ProviderFailureKind::Protocol));
        }
        history.extend(
            page.events
                .into_iter()
                .filter(|event| event.ephemeral != Some(true)),
        );
        if !page.has_more {
            return Ok(history);
        }
        if !seen_cursor.insert(page.cursor.clone()) {
            return Err(failure(ProviderFailureKind::Protocol));
        }
        cursor = Some(page.cursor);
    }
}

/// Find an unmatched declaration only when removing its suffix loses no later completed work.
///
/// A suffix that holds later answers, results, or requests cannot be cut without losing them,
/// so the history is refused as a [`ProviderFailureKind::HistoryConflict`]: the thread cannot
/// be resumed as it is, and the user continues in a new session.
fn incomplete_suffix(history: &[SessionEvent]) -> Result<Option<String>> {
    let mut declaration = HashMap::new();
    let mut pending = HashMap::new();
    for (index, event) in history
        .iter()
        .enumerate()
        .filter(|(_, event)| event.agent_id.is_none())
    {
        match event.parsed_type() {
            SessionEventType::AssistantMessage => {
                let message = event
                    .typed_data::<AssistantMessageData>()
                    .ok_or_else(|| failure(ProviderFailureKind::Protocol))?;
                for request in message.tool_requests.unwrap_or_default() {
                    if declaration
                        .insert(request.tool_call_id.clone(), index)
                        .is_some()
                    {
                        return Err(failure(ProviderFailureKind::Protocol));
                    }
                    pending.insert(request.tool_call_id, index);
                }
            }
            SessionEventType::ToolExecutionComplete => {
                let completion = event
                    .typed_data::<ToolExecutionCompleteData>()
                    .ok_or_else(|| failure(ProviderFailureKind::Protocol))?;
                pending.remove(&completion.tool_call_id);
            }
            _ => {}
        }
    }
    // Ancestry crosses delegated agents' events: an abort recorded while a delegated agent was
    // starting or running is parented to that agent's latest event.
    let ancestry = history
        .iter()
        .map(|event| (event.id.as_str(), event))
        .collect::<HashMap<_, _>>();
    // Copilot never records a completion for a call its abort interrupted, yet the abort closes
    // that call's turn and the session continues after it. Such a call is settled history; only a
    // call that no aborted turn closed can form the incomplete suffix of a lost process.
    pending.retain(|_, index| {
        let declaration = history[*index].id.as_str();
        !history.iter().skip(*index + 1).any(|event| {
            event.agent_id.is_none()
                && event.parsed_type() == SessionEventType::AssistantTurnEnd
                && interrupted_turn(&ancestry, event, declaration)
        })
    });
    let Some(boundary) = pending.values().copied().min() else {
        return Ok(None);
    };
    for event in history
        .iter()
        .skip(boundary + 1)
        .filter(|event| event.agent_id.is_none())
    {
        match event.parsed_type() {
            SessionEventType::AssistantMessage => {
                let message = event
                    .typed_data::<AssistantMessageData>()
                    .ok_or_else(|| failure(ProviderFailureKind::Protocol))?;
                if !message.content.is_empty() {
                    return Err(failure(ProviderFailureKind::HistoryConflict));
                }
            }
            SessionEventType::ToolExecutionComplete => {
                let completion = event
                    .typed_data::<ToolExecutionCompleteData>()
                    .ok_or_else(|| failure(ProviderFailureKind::Protocol))?;
                if !declaration
                    .get(&completion.tool_call_id)
                    .is_some_and(|index| *index == boundary)
                {
                    return Err(failure(ProviderFailureKind::HistoryConflict));
                }
            }
            SessionEventType::AssistantTurnEnd => {
                // Copilot closes failed query turns before recording their linked error.
                let failed = history.iter().any(|candidate| {
                    candidate.agent_id.is_none()
                        && candidate.parsed_type() == SessionEventType::SessionError
                        && candidate.parent_id.as_deref() == Some(event.id.as_str())
                });
                if !failed && !interrupted_turn(&ancestry, event, &history[boundary].id) {
                    return Err(failure(ProviderFailureKind::HistoryConflict));
                }
            }
            SessionEventType::UserMessage => {
                return Err(failure(ProviderFailureKind::HistoryConflict));
            }
            _ => {}
        }
    }
    Ok(Some(history[boundary].id.clone()))
}

/// Find a trailing user request the model never began answering.
///
/// The host settles a prompt it interrupted before Copilot answered it, but Copilot keeps the
/// accepted `user.message` and its opened turn, and the next prompt's turn then carries out the
/// interrupted request. Only turn opening, hooks, and the model selection a resume records may
/// follow it; any answer, tool call, abort, or turn end means the model acted on the request
/// and its history is kept.
fn unanswered_request(history: &[SessionEvent]) -> Option<String> {
    let primary = history
        .iter()
        .filter(|event| event.agent_id.is_none())
        .collect::<Vec<_>>();
    let request = primary
        .iter()
        .rposition(|event| event.parsed_type() == SessionEventType::UserMessage)?;
    primary[request + 1..]
        .iter()
        .all(|event| {
            matches!(
                event.parsed_type(),
                SessionEventType::AssistantTurnStart
                    | SessionEventType::HookStart
                    | SessionEventType::HookEnd
                    | SessionEventType::SessionModelChange
            )
        })
        .then(|| primary[request].id.clone())
}

/// Require an abort on this turn's ancestry, even when persisted after its terminal event.
///
/// `events` holds every agent's events, because the chain from a main-agent terminal event back
/// to its declaration passes through any delegated agent's events appended in between.
fn interrupted_turn(
    events: &HashMap<&str, &SessionEvent>,
    terminal: &SessionEvent,
    boundary: &str,
) -> bool {
    let mut cursor = Some(terminal);
    let mut visited = HashSet::new();
    let mut aborted = false;
    while let Some(event) = cursor {
        if !visited.insert(event.id.as_str()) {
            return false;
        }
        if event.id == boundary {
            return aborted;
        }
        // Only the main agent's abort ends the turn; a delegated agent's own abort does not.
        aborted |= event.agent_id.is_none() && event.parsed_type() == SessionEventType::Abort;
        cursor = event
            .parent_id
            .as_deref()
            .and_then(|id| events.get(id).copied());
    }
    false
}

/// Classify a history recovery failure without exposing native history or SDK diagnostics.
fn failure(kind: ProviderFailureKind) -> ProviderError {
    super::error::native_failure(ProviderOperation::ThreadOpen, kind)
}

#[cfg(test)]
mod tests {
    use super::*;

    /// Build persisted protocol events with their native identity intact.
    fn event(id: &str, kind: &str, data: serde_json::Value) -> SessionEvent {
        crate::test_peer::event(id, None, None, kind, "2026-10-30T00:00:00Z", data)
    }

    #[test]
    fn native_history_preserves_completed_prefix_and_parallel_results() -> Result<()> {
        let mut history = vec![
            event(
                "prefix",
                "assistant.message",
                crate::fixture::assistant("prefix", "done", &[]),
            ),
            event(
                "boundary",
                "assistant.message",
                crate::fixture::assistant(
                    "request",
                    "",
                    &[("shell", "done"), ("shell", "pending")],
                ),
            ),
            event(
                "result",
                "tool.execution_complete",
                crate::fixture::completed("done", true),
            ),
        ];
        assert_eq!(incomplete_suffix(&history)?, Some("boundary".into()));
        history.push(event(
            "result2",
            "tool.execution_complete",
            crate::fixture::completed("pending", false),
        ));
        assert_eq!(incomplete_suffix(&history)?, None);
        Ok(())
    }

    /// Build a persisted event with its native parent, as Copilot chains each record.
    fn child(id: &str, parent: &str, kind: &str, data: serde_json::Value) -> SessionEvent {
        crate::test_peer::event(id, Some(parent), None, kind, "2026-10-30T00:00:00Z", data)
    }

    /// Append one turn whose external shell call was interrupted: Copilot records the abort and
    /// closes the turn but never writes a completion for the call.
    fn interrupted_shell_turn(history: &mut Vec<SessionEvent>, turn: &str, parent: &str) {
        let id = |name: &str| format!("{turn}-{name}");
        history.extend([
            child(
                &id("user"),
                parent,
                "user.message",
                crate::fixture::user(turn),
            ),
            child(
                &id("start"),
                &id("user"),
                "assistant.turn_start",
                crate::test_peer::turn("0"),
            ),
            child(
                &id("request"),
                &id("start"),
                "assistant.message",
                crate::fixture::assistant(&id("request"), "", &[("powershell", &id("call"))]),
            ),
            child(
                &id("tool"),
                &id("request"),
                "tool.execution_start",
                crate::fixture::started(&id("call"), "powershell", None),
            ),
            child(
                &id("external"),
                &id("tool"),
                "external_tool.requested",
                crate::fixture::external(&id("external")),
            ),
            child(
                &id("abort"),
                &id("external"),
                "abort",
                crate::fixture::abort(),
            ),
            child(
                &id("released"),
                &id("abort"),
                "external_tool.completed",
                crate::fixture::external(&id("external")),
            ),
            child(
                &id("end"),
                &id("released"),
                "assistant.turn_end",
                crate::test_peer::turn("0"),
            ),
        ]);
    }

    /// A delegated call that an abort closed while its agent was starting is settled history.
    ///
    /// Copilot parents the abort to the delegated agent's last event, so the abort's ancestry
    /// reaches the call's declaration only through that agent's events, and the session went
    /// on to answer a later request after the abort.
    #[test]
    fn delegated_call_interrupted_during_agent_startup_needs_no_repair() -> Result<()> {
        use crate::{fixture as input, test_peer::turn};
        let delegated = |id: &str, parent: &str, kind: &str, data| {
            let mut event = child(id, parent, kind, data);
            event.agent_id = Some("search-agent".into());
            event
        };
        let history = [
            child(
                "request",
                "root",
                "user.message",
                input::user("Draft the plan"),
            ),
            child("start", "request", "assistant.turn_start", turn("0")),
            child(
                "declare",
                "start",
                "assistant.message",
                input::assistant(
                    "m1",
                    "I have the rule.",
                    &[("view", "view"), ("search_code_subagent", "search")],
                ),
            ),
            child(
                "search-start",
                "declare",
                "tool.execution_start",
                input::started("search", "search_code_subagent", None),
            ),
            delegated(
                "agent-started",
                "search-start",
                "subagent.started",
                input::agent_start("search"),
            ),
            child(
                "view-done",
                "agent-started",
                "tool.execution_complete",
                input::completed("view", true),
            ),
            delegated(
                "agent-request",
                "view-done",
                "user.message",
                input::user("Find how orders are represented"),
            ),
            delegated(
                "agent-turn",
                "agent-request",
                "assistant.turn_start",
                turn("0"),
            ),
            child("abort", "agent-turn", "abort", input::abort()),
            child("end", "abort", "assistant.turn_end", turn("0")),
            child(
                "later",
                "end",
                "user.message",
                input::user("Start the goal"),
            ),
            child("later-start", "later", "assistant.turn_start", turn("0")),
            child(
                "later-answer",
                "later-start",
                "assistant.message",
                input::assistant("m2", "Working on it", &[]),
            ),
            child("later-end", "later-answer", "assistant.turn_end", turn("0")),
        ];
        assert_eq!(repair_cut(&history)?, None);
        Ok(())
    }

    /// A call that an abort closed earlier is settled history, not an incomplete suffix.
    #[test]
    fn interrupted_calls_before_later_turns_need_no_repair() -> Result<()> {
        let mut history = Vec::new();
        interrupted_shell_turn(&mut history, "first", "root");
        interrupted_shell_turn(&mut history, "second", "first-end");
        history.extend([
            child(
                "later-user",
                "second-end",
                "user.message",
                crate::fixture::user("later"),
            ),
            child(
                "later-start",
                "later-user",
                "assistant.turn_start",
                crate::test_peer::turn("0"),
            ),
            child(
                "later-answer",
                "later-start",
                "assistant.message",
                crate::fixture::assistant("later-answer", "done", &[]),
            ),
            child(
                "later-end",
                "later-answer",
                "assistant.turn_end",
                crate::test_peer::turn("0"),
            ),
        ]);
        assert_eq!(incomplete_suffix(&history)?, None);
        // A trailing call that no abort closed is still repaired, at its own declaration.
        history.extend([
            child(
                "tail-user",
                "later-end",
                "user.message",
                crate::fixture::user("tail"),
            ),
            child(
                "tail-start",
                "tail-user",
                "assistant.turn_start",
                crate::test_peer::turn("0"),
            ),
            child(
                "tail-request",
                "tail-start",
                "assistant.message",
                crate::fixture::assistant("tail-request", "", &[("powershell", "tail-call")]),
            ),
        ]);
        assert_eq!(incomplete_suffix(&history)?, Some("tail-request".into()));
        Ok(())
    }

    /// Cut a dangling request as a whole until the request has produced completed work.
    #[test]
    fn repair_cuts_only_the_unanswered_suffix() -> Result<()> {
        use crate::{
            fixture as input,
            test_peer::{encode, turn},
        };
        use github_copilot_sdk::session_events::{
            HookEndData, HookStartData, SessionModelChangeData,
        };
        let mut history = vec![
            child("answered", "root", "user.message", input::user("first")),
            child(
                "answer",
                "answered",
                "assistant.message",
                input::assistant("m1", "done", &[]),
            ),
            child("answer-end", "answer", "assistant.turn_end", turn("0")),
        ];
        assert_eq!(repair_cut(&history)?, None);
        history.extend([
            child(
                "request",
                "answer-end",
                "user.message",
                input::user("Find the parser"),
            ),
            child("start", "request", "assistant.turn_start", turn("1")),
            child(
                "hook",
                "start",
                "hook.start",
                encode(HookStartData {
                    hook_invocation_id: "h".into(),
                    hook_type: "userPromptSubmitted".into(),
                    ..Default::default()
                }),
            ),
            child(
                "hook-end",
                "hook",
                "hook.end",
                encode(HookEndData {
                    hook_invocation_id: "h".into(),
                    hook_type: "userPromptSubmitted".into(),
                    success: true,
                    ..Default::default()
                }),
            ),
            child(
                "resume",
                "hook-end",
                "session.model_change",
                encode(SessionModelChangeData {
                    new_model: "gpt-5".into(),
                    ..Default::default()
                }),
            ),
        ]);
        assert_eq!(repair_cut(&history)?, Some("request".into()));
        history.push(child(
            "read",
            "resume",
            "assistant.message",
            input::assistant("m2", "", &[("view", "view")]),
        ));
        history.push(child(
            "reading",
            "read",
            "tool.execution_start",
            input::started("view", "view", None),
        ));
        assert_eq!(repair_cut(&history)?, Some("request".into()));
        history.push(child(
            "read-done",
            "reading",
            "tool.execution_complete",
            input::completed("view", true),
        ));
        assert_eq!(repair_cut(&history)?, None);
        history.push(child(
            "delegate",
            "read-done",
            "assistant.message",
            input::assistant("m3", "", &[("search_code_subagent", "search")]),
        ));
        assert_eq!(repair_cut(&history)?, Some("delegate".into()));
        Ok(())
    }

    /// Never discard a newer accepted user input while repairing an earlier incomplete tool call.
    #[test]
    fn native_history_refuses_later_user_input() {
        let history = vec![
            event(
                "boundary",
                "assistant.message",
                crate::fixture::assistant("request", "", &[("shell", "pending")]),
            ),
            event(
                "later",
                "user.message",
                crate::fixture::user("keep this input"),
            ),
        ];
        assert!(
            matches!(incomplete_suffix(&history), Err(ProviderError::Failure { failure: error, .. })
            if error.operation() == ProviderOperation::ThreadOpen
                && error.kind() == ProviderFailureKind::HistoryConflict)
        );
    }
}
