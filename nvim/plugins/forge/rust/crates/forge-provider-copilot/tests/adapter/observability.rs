use copilot_sdk::session_events as native;
use forge_provider_api::{
    FinishedItem, ItemEvent, ProviderConnectionEvent, ProviderErrorKind, ProviderEvent,
    ProviderNoticeSeverity, ProviderWarningKind, ToolOutcome, TurnEvent, provider::Provider,
};

use crate::{completed_turn_events, support, test_peer};
use test_peer::{Empty, Outbound, Request, notification};

#[tokio::test(start_paused = true)]
async fn conflicting_tool_reports_correct_the_result_without_a_second_end_event() {
    use forge_provider_api::ToolItemEvent;

    let events = run_turn(|session| {
        let start = native::ToolExecutionStartData {
            tool_call_id: "inspect-soil".into(),
            tool_name: "sample".into(),
            ..Default::default()
        };
        let result =
            |success: bool| serde_json::json!({ "toolCallId": "inspect-soil", "success": success });
        vec![
            notification(
                session,
                "begin",
                Some("native-start"),
                "tool.execution_start",
                start,
            ),
            notification(
                session,
                "end",
                Some("begin"),
                "tool.execution_complete",
                result(true),
            ),
            notification(
                session,
                "revision",
                Some("end"),
                "tool.execution_complete",
                result(false),
            ),
        ]
    })
    .await;
    let results = events
        .iter()
        .filter_map(|event| match event {
            ProviderEvent::Item {
                event:
                    event @ (ItemEvent::Completed(FinishedItem::ToolCall(_))
                    | ItemEvent::Tool {
                        event: ToolItemEvent::OutcomeUnconfirmed,
                    }),
                ..
            } => Some(event),
            _ => None,
        })
        .collect::<Vec<_>>();
    assert!(
        matches!(results.as_slice(), [
        ItemEvent::Completed(FinishedItem::ToolCall(result)),
        ItemEvent::Tool { event: ToolItemEvent::OutcomeUnconfirmed }
    ] if result.outcome == ToolOutcome::Succeeded),
        "{results:?}"
    );
}

#[tokio::test(start_paused = true)]
async fn empty_model_does_not_discard_turn_end() {
    let mut turn_count = 0;
    let (provider, mut opened, _root, _peer) =
        support::open(tempfile::tempdir().unwrap(), None, move |request| {
            if request.method != "session.send" {
                return support::session_reply(request);
            }
            turn_count += 1;
            let mut frames = turn_with_empty_model(request, turn_count);
            if turn_count == 1 {
                frames.insert(
                    3,
                    notification(
                        request.session_id(),
                        "unattributed-reasoning",
                        Some("start-1"),
                        "assistant.reasoning_delta",
                        serde_json::json!({ "deltaContent": "Inspect the print" }),
                    ),
                );
            }
            frames
        })
        .await;
    let binding = opened.binding.id;
    for label in ["lithograph", "engraving"] {
        completed_turn_events(&provider, &binding, &mut opened.events, label).await;
    }
    provider
        .thread_close(support::context("print-close"), &binding)
        .await
        .unwrap();
    provider
        .shutdown(support::context("print-shutdown"))
        .await
        .unwrap();
}

#[tokio::test(start_paused = true)]
async fn empty_usage_preserves_the_turn_result() {
    let events = run_turn(empty_usage).await;
    let input_counts: Vec<_> = events
        .iter()
        .filter_map(|event| {
            if let ProviderEvent::Turn {
                event: TurnEvent::Usage(report),
                ..
            } = event
            {
                return report.usage().as_ref().and_then(|usage| usage.input);
            }
            None
        })
        .collect();
    assert_eq!(input_counts, [73]);
}

#[tokio::test(start_paused = true)]
async fn malformed_message_delta_preserves_the_turn_result() {
    let events = run_turn(malformed_message_delta).await;
    assert!(events.iter().any(|event| matches!(
        event,
        ProviderEvent::Item { event: ItemEvent::Completed(FinishedItem::AgentMessage(message)), .. }
            if message.text.as_str() == "Native answer"
    )));
}

#[tokio::test(start_paused = true)]
async fn native_notices_keep_severity_and_rewind_stays_silent() {
    let events = run_turn(notices).await;
    let notices: Vec<_> = events
        .iter()
        .filter_map(|event| match event {
            ProviderEvent::Provider {
                event: ProviderConnectionEvent::Warning(warning),
            } => {
                let ProviderWarningKind::NativeNotice { category } = &warning.kind else {
                    panic!("unexpected warning: {warning:?}");
                };
                Some((warning.severity, *category, warning.message.as_str()))
            }
            _ => None,
        })
        .collect();
    use ProviderErrorKind::{ContextLimit, Rejected, Runtime, Unknown};
    use ProviderNoticeSeverity::{Error, Info, Warning};
    assert_eq!(
        notices,
        [
            (
                Warning,
                Runtime,
                "Copilot model request (meadow) failed with HTTP 503"
            ),
            (
                Warning,
                ContextLimit,
                "Copilot truncated the conversation context (3 messages and 72 tokens removed)"
            ),
            (Info, Unknown, "Workspace index is ready"),
            (
                Error,
                Rejected,
                "Forge does not support the Copilot interaction `elicitation.requested`"
            ),
        ]
    );
}

#[tokio::test(start_paused = true)]
async fn intent_retry_and_hosted_tool_progress_reach_the_active_turn() {
    let events = run_turn(progress).await;
    let status: Vec<_> = events
        .iter()
        .filter_map(|event| match event {
            ProviderEvent::Turn {
                event: TurnEvent::Status(status),
                ..
            } => Some(status.as_ref().map(|status| status.as_str())),
            _ => None,
        })
        .collect();
    assert_eq!(
        status,
        [
            Some("Comparing trail maps"),
            Some("Retrying API request..."),
            Some("Web search: searching..."),
            None,
        ]
    );
}

#[tokio::test(start_paused = true)]
async fn tool_end_without_success_retains_an_unknown_result() {
    let events = run_turn(|session| {
        let start = native::ToolExecutionStartData {
            tool_call_id: "sample-clay".into(),
            tool_name: "probe_clay".into(),
            ..Default::default()
        };
        vec![
            notification(
                session,
                "tool-start",
                Some("native-start"),
                "tool.execution_start",
                start,
            ),
            notification(
                session,
                "tool-end",
                Some("tool-start"),
                "tool.execution_complete",
                serde_json::json!({ "toolCallId": "sample-clay" }),
            ),
        ]
    })
    .await;
    assert!(events.iter().any(|event| matches!(
        event,
        ProviderEvent::Item {
            event: ItemEvent::Completed(FinishedItem::ToolCall(result)),
            ..
        } if result.outcome == ToolOutcome::Unknown
    )));
}

#[tokio::test(start_paused = true)]
async fn sandbox_denial_names_the_refused_resource_on_the_tool() {
    let events = run_turn(denied_tool).await;
    let reason = events.iter().find_map(|event| {
        if let ProviderEvent::Item {
            event: ItemEvent::Completed(FinishedItem::FileChange(snapshot)),
            ..
        } = event
            && let ToolOutcome::Denied { reason } = &snapshot.outcome
        {
            return Some(reason.as_str());
        }
        None
    });
    assert_eq!(
        reason,
        Some("Copilot sandbox denied filesystem access for archive/map.txt (filesystem_write)"),
    );
}

#[tokio::test(start_paused = true)]
async fn mcp_connection_failure_reaches_an_idle_binding() {
    let (provider, mut opened, _root, peer) =
        support::open(tempfile::tempdir().unwrap(), None, support::session_reply).await;
    let native_session = peer
        .requests()
        .into_iter()
        .find(|request| request.method == "session.create")
        .unwrap();
    peer.notify(&mcp_failure(native_session.session_id())).await;
    let warning = loop {
        let event = opened
            .events
            .recv()
            .await
            .unwrap()
            .expect("binding event")
            .event;
        if let ProviderEvent::Provider {
            event: ProviderConnectionEvent::Warning(warning),
        } = event
        {
            break warning;
        }
    };
    assert_eq!(warning.severity, ProviderNoticeSeverity::Warning);
    assert_eq!(
        warning.message.as_str(),
        "MCP server trail-map failed to connect\nService unavailable"
    );
    provider
        .thread_close(support::context("mcp-observed-close"), &opened.binding.id)
        .await
        .unwrap();
    provider
        .shutdown(support::context("mcp-observed-shutdown"))
        .await
        .unwrap();
}

#[tokio::test(start_paused = true)]
async fn compaction_outside_a_turn_reports_its_summary_on_completion() {
    let (provider, mut opened, _root, peer) =
        support::open(tempfile::tempdir().unwrap(), None, support::session_reply).await;
    let native_session = peer
        .requests()
        .into_iter()
        .find(|request| request.method == "session.create")
        .unwrap();
    for frame in compaction(native_session.session_id()) {
        peer.notify(&frame).await;
    }
    let updates = compaction_updates(&mut opened.events).await;
    use forge_provider_api::CompactionState::{Completed, Running};
    assert_eq!(
        updates,
        [
            (Running, None),
            (Completed, Some("The trail ends at the pond.".into())),
        ]
    );
    provider
        .thread_close(support::context("compact-close"), &opened.binding.id)
        .await
        .unwrap();
    provider
        .shutdown(support::context("compact-shutdown"))
        .await
        .unwrap();
}

async fn run_turn(script: fn(&str) -> Vec<Outbound>) -> Vec<ProviderEvent> {
    let (provider, mut opened, _root, _peer) =
        support::open(tempfile::tempdir().unwrap(), None, move |request| {
            if request.method == "session.send" {
                return turn_frames(request, script);
            }
            support::session_reply(request)
        })
        .await;
    let binding = opened.binding.id;
    let events = completed_turn_events(&provider, &binding, &mut opened.events, "observed").await;
    provider
        .thread_close(support::context("observed-close"), &binding)
        .await
        .unwrap();
    provider
        .shutdown(support::context("observed-shutdown"))
        .await
        .unwrap();
    events
}

fn turn_frames(request: &Request, script: fn(&str) -> Vec<Outbound>) -> Vec<Outbound> {
    let mut frames = support::session_reply(request);
    let terminal = frames.split_off(3);
    frames.extend(script(request.session_id()));
    frames.extend(terminal);
    frames
}

fn turn_with_empty_model(request: &Request, turn_count: u64) -> Vec<Outbound> {
    #[derive(serde::Serialize)]
    #[serde(rename_all = "camelCase")]
    struct TurnEnd<'a> {
        turn_id: &'a str,
        model: &'a str,
    }
    let id = |name| format!("{name}-{turn_count}");
    let session = request.session_id();
    let input = id("input");
    vec![
        test_peer::response(request, test_peer::message(&input, None)),
        notification(
            session,
            &id("user"),
            None,
            "user.message",
            test_peer::message(&input, Some("0")),
        ),
        notification(
            session,
            &id("start"),
            Some(&id("user")),
            "assistant.turn_start",
            test_peer::turn("0"),
        ),
        notification(
            session,
            &id("answer"),
            Some(&id("start")),
            "assistant.message",
            test_peer::answer(&id("print"), "The print is dry."),
        ),
        notification(
            session,
            &id("end"),
            Some(&id("answer")),
            "assistant.turn_end",
            TurnEnd {
                turn_id: "0",
                model: "",
            },
        ),
        notification(
            session,
            &id("idle"),
            Some(&id("end")),
            "session.idle",
            Empty {},
        ),
    ]
}

fn empty_usage(session: &str) -> Vec<Outbound> {
    #[derive(serde::Serialize)]
    #[serde(rename_all = "camelCase")]
    struct Usage<'a> {
        input_tokens: u64,
        output_tokens: &'a str,
    }
    vec![
        notification(
            session,
            "usage",
            Some("native-start"),
            "assistant.usage",
            Usage {
                input_tokens: 73,
                output_tokens: "unknown",
            },
        ),
        notification(
            session,
            "empty-usage",
            Some("usage"),
            "assistant.usage",
            Empty {},
        ),
    ]
}

fn malformed_message_delta(session: &str) -> Vec<Outbound> {
    #[derive(serde::Serialize)]
    #[serde(rename_all = "camelCase")]
    struct MessageDelta<'a> {
        message_id: &'a str,
        delta_content: u64,
    }
    vec![notification(
        session,
        "malformed-delta",
        Some("native-start"),
        "assistant.message_delta",
        MessageDelta {
            message_id: "answer",
            delta_content: 47,
        },
    )]
}

async fn compaction_updates(
    events: &mut forge_provider_api::ProviderEventStream,
) -> Vec<(forge_provider_api::CompactionState, Option<String>)> {
    let mut updates = Vec::new();
    loop {
        let envelope = events.recv().await.unwrap().expect("compaction event");
        if let ProviderEvent::Thread {
            event: forge_provider_api::ThreadEvent::CompactionUpdated { compaction, .. },
            ..
        } = envelope.event
        {
            updates.push((compaction.state, compaction.result.summary_content.clone()));
            if compaction.state == forge_provider_api::CompactionState::Completed {
                return updates;
            }
        }
    }
}

fn notices(session: &str) -> Vec<Outbound> {
    let mut info = native::SessionInfoData::default();
    info.info_type = "configuration".into();
    info.message = "Workspace index is ready".into();
    let mut disabled_tools = native::SessionInfoData::default();
    disabled_tools.info_type = "configuration".into();
    disabled_tools.message = "Disabled tools: measure_rainfall, mark_trail".into();
    let mut failure = native::ModelCallFailureData::default();
    failure.model = Some("meadow".into());
    failure.status_code = Some(503);
    failure.error_message = Some("restricted provider detail".into());
    let mut truncation = native::SessionTruncationData::default();
    truncation.messages_removed_during_truncation = 3;
    truncation.tokens_removed_during_truncation = 72;
    vec![
        notification(
            session,
            "model-failure",
            Some("native-start"),
            "model.call_failure",
            failure,
        ),
        notification(
            session,
            "context-truncation",
            Some("model-failure"),
            "session.truncation",
            truncation,
        ),
        notification(
            session,
            "context-info",
            Some("context-truncation"),
            "session.info",
            info,
        ),
        notification(
            session,
            "disabled-tools",
            Some("context-info"),
            "session.info",
            disabled_tools,
        ),
        notification(
            session,
            "elicitation",
            Some("disabled-tools"),
            "elicitation.requested",
            Empty {},
        ),
        notification(
            session,
            "rewind",
            Some("elicitation"),
            "session.snapshot_rewind",
            native::SessionSnapshotRewindData::default(),
        ),
    ]
}

fn progress(session: &str) -> Vec<Outbound> {
    let intent = native::AssistantIntentData {
        intent: "Comparing trail maps".into(),
    };
    let mut retry = native::AssistantTurnRetryData::default();
    retry.turn_id = "0".into();
    let mut search = native::AssistantServerToolProgressData::default();
    search.kind = "web_search".into();
    search.status = "searching".into();
    let completed = native::AssistantServerToolProgressData {
        status: "completed".into(),
        ..search.clone()
    };
    vec![
        notification(
            session,
            "intent",
            Some("native-start"),
            "assistant.intent",
            intent,
        ),
        notification(
            session,
            "retry",
            Some("intent"),
            "assistant.turn_retry",
            retry,
        ),
        notification(
            session,
            "search",
            Some("retry"),
            "assistant.server_tool_progress",
            search,
        ),
        notification(
            session,
            "search-done",
            Some("search"),
            "assistant.server_tool_progress",
            completed,
        ),
    ]
}

fn denied_tool(session: &str) -> Vec<Outbound> {
    #[derive(serde::Serialize)]
    #[serde(rename_all = "camelCase")]
    struct Decision<'a> {
        kind: &'a str,
        tool_call_id: &'a str,
        control: &'a str,
        denial_class: &'a str,
        denied_resource: &'a str,
    }
    let decision = Decision {
        kind: "access_denied",
        tool_call_id: "save-map",
        control: "filesystem",
        denial_class: "filesystem_write",
        denied_resource: "archive/map.txt",
    };
    let mut start = native::ToolExecutionStartData::default();
    start.tool_call_id = "save-map".into();
    start.tool_name = "apply_patch".into();
    let mut complete = native::ToolExecutionCompleteData::default();
    complete.tool_call_id = "save-map".into();
    complete.success = false;
    vec![
        notification(
            session,
            "tool-start",
            Some("native-start"),
            "tool.execution_start",
            start,
        ),
        notification(
            session,
            "denied",
            Some("tool-start"),
            "sandbox.decision",
            decision,
        ),
        notification(
            session,
            "tool-end",
            Some("denied"),
            "tool.execution_complete",
            complete,
        ),
    ]
}

fn compaction(session: &str) -> Vec<Outbound> {
    let mut start = native::SessionCompactionStartData::default();
    start.compaction_attempt_id = Some("trail-attempt".into());
    let mut summarized = native::SessionCompactionSummarizedData::default();
    summarized.compaction_attempt_id = "trail-attempt".into();
    summarized.apply_pending = true;
    summarized.success = true;
    let mut complete = native::SessionCompactionCompleteData::default();
    complete.compaction_attempt_id = Some("trail-attempt".into());
    complete.success = true;
    complete.summary_content = Some("The trail ends at the pond.".into());
    vec![
        notification(
            session,
            "compact-start",
            None,
            "session.compaction_start",
            start,
        ),
        notification(
            session,
            "summarized",
            Some("compact-start"),
            "session.compaction_summarized",
            summarized,
        ),
        notification(
            session,
            "compact-complete",
            Some("summarized"),
            "session.compaction_complete",
            complete,
        ),
    ]
}

fn mcp_failure(session: &str) -> Outbound {
    let mut failure = native::SessionMcpServerStatusChangedData::default();
    failure.status = native::McpServerStatus::Failed;
    failure.server_name = "trail-map".into();
    failure.error = Some("Service unavailable".into());
    notification(
        session,
        "mcp-failed",
        None,
        "session.mcp_server_status_changed",
        failure,
    )
}
