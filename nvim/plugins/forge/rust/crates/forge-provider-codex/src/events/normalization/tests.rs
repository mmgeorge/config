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
        let AdapterActivity::Thread {
            event: ThreadEvent::CompactionUpdated { compaction, .. },
            ..
        } = &event[0]
        else {
            panic!("expected compaction activity");
        };
        assert_eq!(compaction.started_at_ms.is_some(), method == "item/started");
        assert_eq!(
            compaction.completed_at_ms.is_some(),
            method == "item/completed"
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
    let scope = InvocationScope::new(forge_provider_api::testing::root_thread("session"), "one");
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
    let update = |turn_id, cached| {
        event(
            "thread/tokenUsage/updated",
            Usage {
                thread_id: "native",
                turn_id,
                token_usage: Report {
                    last: Counts {
                        input_tokens: 5,
                        cached_input_tokens: cached,
                    },
                    total: Counts {
                        input_tokens: 11,
                        cached_input_tokens: 4,
                    },
                },
            },
        )
    };
    let (mut normalization, address) = admitted_turn()?;
    let invalid = normalization.activities(&update("turn", 6), "")?;
    assert!(matches!(invalid.as_slice(), [AdapterActivity::Warning(_)]));
    assert!(normalization.final_usage(&address).is_empty());
    // A rejected report must not reserve its cumulative key on the previous turn.
    let next = InvocationScope::new(address.thread_id.clone(), "two");
    let address = normalization.admit_turn("native", "next", &next)?;
    normalization.activities(&update("next", 2), "")?;
    let accepted = normalization.final_usage(&address);
    assert_eq!(accepted.len(), 1);
    let conflict = normalization.activities(&update("next", 3), "")?;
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

    let refined =
        normalization.activities(&notification("item/started", Some("commentary"), None), "")?;
    assert!(matches!(refined.as_slice(), [AdapterActivity::Item {
        item_id: refined_id,
        event: ItemEvent::Message {
            event: MessageItemEvent::Classified(MessageClassification::Known(
                AgentMessageRole::Commentary,
            )),
        },
        ..
    }] if refined_id == item_id));

    let snapshot = notification("item/completed", Some("commentary"), Some("authoritative"));
    let completed = normalization.activities(&snapshot, "")?;
    assert!(matches!(completed.as_slice(), [AdapterActivity::Item {
        item_id: completed_id,
        event: ItemEvent::Completed(FinishedItem::AgentMessage(message)),
        ..
    }] if completed_id == item_id && message.text.as_str() == "authoritative"));
    assert!(normalization.activities(&snapshot, "")?.is_empty());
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
    assert!(normalization.activities(&snapshot, "")?.is_empty());
    Ok(())
}

/// Sparse output keeps the original descriptor and final output replaces all earlier text.
#[test]
fn tool_output_delta_retains_descriptor_and_terminal_output_is_authoritative() -> TestResult<()> {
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
            event: ItemEvent::Completed(FinishedItem::CommandExecution(snapshot)),
            ..
        },
    ] if replacement == original && item_id == original && text.is_empty()
        && snapshot.descriptor.as_ref() == Some(descriptor)
        && snapshot.output.as_deref() == Some("")),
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
    let mut output = Vec::new();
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
        output.extend(normalization.normalize(&notification, "")?);
    }
    let interrupted = output
        .iter()
        .filter(|event| {
            matches!(event, AdapterActivity::Item {
                event: ItemEvent::Completed(FinishedItem::AgentMessage(MessageSnapshot {
                    outcome: MessageOutcome::Interrupted,
                    text,
                })),
                ..
            } if text.as_str() == "A Bloom filter answers")
        })
        .count();
    assert_eq!(interrupted, 1, "{:#?}", output);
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
            && error.kind() == ProviderErrorKind::Transport),
        "{terminal:#?}"
    );
    for (frame, expected) in [
        (
            thread_error(Explanation::Text("  unknown Î©\nsecond line ")),
            Some("  unknown Î©\nsecond line "),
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
    let mut output = Vec::new();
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
            output.extend(normalization.normalize(&frame, &workspace)?);
        }
    }
    let reads = output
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
        assert!(!normalization.has_unresolved_commands(&address));
        assert_eq!(normalization.has_pending_background_tools(), expected);
        if !expected {
            let late_output = normalization.activities(&item_event_frame("rawResponseItem/completed", Item::Output { call_id: "command", output: "Chunk ID: native-chunk\nWall time: 0.0100 seconds\nProcess running with session ID 42\nOriginal token count: 2\nOutput:\nready".into() }), "")?;
            assert!(late_output.is_empty());
            assert!(!normalization.has_pending_background_tools());
        }
    }
    Ok(())
}
