use super::*;

/// A prompt streams its text, classifies the only message as the response, and commits acceptance
/// only after the CLI reports the input queued.
#[tokio::test]
async fn prompt_streams_text_and_completes_with_a_response() {
    use forge_provider_api::forge::{GoalTask, Task, TurnContext, TurnInput, TurnKind};

    let directory = tempfile::tempdir().unwrap();
    let launcher = PeerLauncher::new(|| answering_peer(&["hel", "lo"]));
    let (provider, mut opened) = open(launcher.clone(), directory.path()).await;
    let receipt = receipt("first");
    let mut request = prompt_request(
        &opened.binding.id,
        "turn-1",
        receipt.clone(),
        forge_provider_api::permissions::PermissionResponse::Allow,
    );
    request.context = TurnContext {
        record: "k3f9".into(),
        permissions: None,
        aside: None,
        agent: None,
        task: Some(Task::Goal(GoalTask {
            objective: "Ship.".into(),
        })),
        handoff: None,
    };
    request.input = TurnInput::new(TurnKind::PlanDiscussion {
        input: forge_provider_api::input::PromptInput::Text("why?".into()),
    });
    request.attachments = Arc::from([forge_provider_api::input::FileAttachment {
        path: directory.path().join("image.png"),
        label: "image.png".into(),
        media_type: "image/png".into(),
        contents: forge_provider_api::input::AttachmentContents::InlineImage(Arc::new(vec![
            1_u8, 2, 3,
        ])),
        context: "image context".into(),
    }]);
    provider
        .turn_start(operation_context(), &opened.binding.id, request)
        .await
        .unwrap();
    let (events, completed) = until_completed(&mut opened.events).await;

    assert_eq!(streamed_text(&events), "hello");
    assert_eq!(classifications(&events), ["Known(Response)"]);
    assert_eq!(
        completed.result().outcome(),
        forge_provider_api::turn::TurnOutcome::Completed {
            stop_reason: forge_provider_api::turn::TurnCompletionReason::Normal
        }
    );
    assert!(receipt.state.lock().unwrap().accepted);
    let prompt = &launcher.frames("user")[0];
    assert_eq!(prompt["client_composed"], true);
    assert!(prompt["uuid"].is_string());
    assert_eq!(prompt["origin"]["kind"], "human");
    let content = prompt["message"]["content"].as_array().unwrap();
    assert_eq!(content.len(), 4);
    assert_eq!(content[0]["text"], "image context");
    let instructions = content[2]["text"].as_str().unwrap();
    assert!(
        instructions.starts_with("<forge>\n<instructions>\nContinue discussing the active plan")
    );
    assert!(instructions.ends_with("</task>\n</forge>"));
    assert_eq!(content[3]["text"], "why?");
    assert_eq!(
        content[1],
        json!({"type":"image","source":{"type":"base64","media_type":"image/png","data":"AQID"}}),
    );
    provider.shutdown(operation_context()).await.unwrap();
}

/// Inspect a native context report without entering the user turn lifecycle.
#[tokio::test]
async fn context_inspection_preserves_claude_attribution() -> Result<()> {
    use forge_provider_api::context::{
        ContextCategoryKind, ContextPresence, ContextSection, ContextSource,
    };
    use std::path::Path;

    let directory = tempfile::tempdir()?;
    let launcher = PeerLauncher::new(|| {
        Box::new(|frame| {
            (frame["request"]["subtype"] == "get_context_usage").then(|| {
                vec![success(frame["request_id"].clone(), json!({
                    "totalTokens": 174, "maxTokens": 1000,
                    "categories": [
                        {"id":"messages", "name":"Localized messages", "tokens":120, "kind":"used"},
                        {"name":"Memory files", "tokens":25},
                        {"id":"skills", "name":"Skills", "tokens":9, "kind":"used"},
                        {"id":"mcp_tools", "name":"MCP tools", "tokens":20, "kind":"used"},
                        {"id":"mcp_tools_deferred", "name":"Deferred MCP tools", "tokens":81, "kind":"deferred"}
                    ],
                    "memoryFiles":[{"path":"CLAUDE.md","type":"Project","tokens":25}],
                    "skills":{"skillFrontmatter":[{"name":"review","tokens":9}]},
                    "mcpTools":[
                        {"name":"read","serverName":"files","tokens":7,"isLoaded":true},
                        {"name":"list","serverName":"files","tokens":13,"isLoaded":true},
                        {"name":"search","serverName":"files","tokens":81,"isLoaded":false}
                    ]
                }))]
            })
        })
    });
    let provider =
        ClaudeProvider::with_launcher(launcher.clone(), directory.path().join("runtime"));
    let opened = provider
        .thread_open(operation_context(), session_request(directory.path()))
        .await
        .unwrap();
    let report = provider
        .context_breakdown(operation_context(), &opened.binding.id)
        .await
        .unwrap()
        .unwrap();
    assert_eq!((report.usage.used, report.usage.size), (174, 1000));
    assert_eq!(report.categories[0].section, ContextSection::Conversation);
    let instructions = &report.categories[1];
    assert_eq!(instructions.section, ContextSection::CustomInstructions);
    assert_eq!(instructions.entries[0].presence, ContextPresence::Loaded);
    assert_eq!(
        Path::new(instructions.entries[0].path.as_deref().unwrap()),
        directory.path().join("CLAUDE.md"),
    );
    assert_eq!(
        report.categories[2].entries[0].presence,
        ContextPresence::ListingIncluded
    );
    let loaded = &report.categories[3].entries[0];
    assert_eq!(
        loaded.source,
        ContextSource::McpServer {
            name: "files".into()
        }
    );
    assert_eq!(loaded.tokens, Some(20));
    assert_eq!(loaded.entries.len(), 2);
    let deferred = &report.categories[4];
    assert_eq!(deferred.kind, ContextCategoryKind::Deferred);
    assert_eq!(
        deferred.entries[0].entries[0].presence,
        ContextPresence::Deferred
    );
    assert_eq!(context_queries(&launcher), 1);
    assert!(launcher.frames("user").is_empty());
    provider.shutdown(operation_context()).await?;
    Ok(())
}

/// Startup discovery runs once, and callbacks must name a prompt in the active turn.
#[tokio::test]
async fn initial_and_lazy_instruction_reads_keep_their_original_turn() {
    let directory = tempfile::tempdir().unwrap();
    let workspace = directory.path().to_string_lossy().into_owned();
    let initial = directory
        .path()
        .join("CLAUDE.md")
        .to_string_lossy()
        .into_owned();
    let nested = directory
        .path()
        .join("nested/CLAUDE.md")
        .to_string_lossy()
        .into_owned();
    let launcher = PeerLauncher::new({
        let initial = initial.clone();
        let nested = nested.clone();
        let workspace = workspace.clone();
        move || {
            let initial = initial.clone();
            let nested = nested.clone();
            let workspace = workspace.clone();
            let mut prompt = None;
            let mut previous_prompt = None;
            Box::new(move |frame| {
                if frame["request"]["subtype"] == "get_context_usage" {
                    return Some(vec![success(
                        frame["request_id"].clone(),
                        json!({"totalTokens":100,"maxTokens":200000,"memoryFiles":[{"path":initial,"type":"Project","tokens":20}]}),
                    )]);
                }
                if let Some(uuid) = user_uuid(frame) {
                    prompt = Some(uuid.clone());
                    return Some(vec![
                        lifecycle(&uuid, "queued"),
                        lifecycle(&uuid, "started"),
                        json!({
                            "type":"control_request","request_id":"stale-instruction-load","request":{
                                "subtype":"hook_callback","callback_id":"forge-instructions",
                                "input":{"hook_event_name":"InstructionsLoaded","file_path":format!("{workspace}/stale.md"),"prompt_id":previous_prompt}
                            }
                        }),
                        json!({
                            "type":"control_request","request_id":"instruction-load","request":{
                                "subtype":"hook_callback","callback_id":"forge-instructions",
                                "input":{"hook_event_name":"InstructionsLoaded","file_path":nested,"cwd":workspace,"load_reason":"nested_traversal","prompt_id":uuid}
                            }
                        }),
                    ]);
                }
                if frame["type"] == "control_response"
                    && frame["response"]["request_id"] == "instruction-load"
                {
                    let uuid = prompt.take().unwrap();
                    previous_prompt = Some(uuid.clone());
                    let mut frames = text_message("reply", &["done"]);
                    frames.push(lifecycle(&uuid, "completed"));
                    frames.push(result_success());
                    return Some(frames);
                }
                None
            })
        }
    });
    let (provider, mut opened) = open(launcher.clone(), directory.path()).await;
    for (turn, expected) in [
        ("first", vec![initial.clone(), nested.clone()]),
        ("second", vec![nested.clone()]),
    ] {
        provider
            .turn_start(
                operation_context(),
                &opened.binding.id,
                prompt_request(
                    &opened.binding.id,
                    turn,
                    receipt(turn),
                    forge_provider_api::permissions::PermissionResponse::Allow,
                ),
            )
            .await
            .unwrap();
        let (events, _) = until_completed(&mut opened.events).await;
        let reads = events
            .iter()
            .filter_map(|event| match event {
                forge_provider_api::ProviderEvent::Turn {
                    event: forge_provider_api::TurnEvent::InstructionRead(read),
                    ..
                } => Some(std::path::PathBuf::from(&read.path)),
                _ => None,
            })
            .collect::<Vec<_>>();
        assert_eq!(
            reads,
            expected
                .into_iter()
                .map(std::path::PathBuf::from)
                .collect::<Vec<_>>()
        );
    }
    let queries = launcher
        .frames("control_request")
        .into_iter()
        .filter(|frame| frame["request"]["subtype"] == "get_context_usage")
        .count();
    // Context accounting also queries at each completion; only the extra startup query is once.
    assert_eq!(queries, 3);
    provider.shutdown(operation_context()).await.unwrap();
}

/// Isolated prompts stream normally without a durable identity or inherited tool surface.
#[tokio::test]
async fn isolated_text_uses_an_unpersisted_tool_free_process() {
    let directory = tempfile::tempdir().unwrap();
    let launcher = PeerLauncher::new(|| answering_peer(&["generated", " subject"]));
    let provider =
        ClaudeProvider::with_launcher(launcher.clone(), directory.path().join("runtime"));
    let mut request = session_request(directory.path());
    request.history = forge_provider_api::SessionHistory::Temporary;
    let mut opened = provider
        .thread_open(operation_context(), request)
        .await
        .unwrap();
    assert!(opened.binding.provider_session_id.is_none());
    provider
        .turn_start(
            operation_context(),
            &opened.binding.id,
            prompt_request(
                &opened.binding.id,
                "isolated-turn",
                receipt("isolated"),
                forge_provider_api::permissions::PermissionResponse::Deny {
                    reason: Some("Tools disabled".into()),
                },
            ),
        )
        .await
        .unwrap();
    let (events, _) = until_completed(&mut opened.events).await;
    assert_eq!(streamed_text(&events), "generated subject");
    {
        let record = launcher.record.lock().unwrap();
        let arguments = &record.launches[0];
        for flag in [
            "--no-session-persistence",
            "--safe-mode",
            "--tools=",
            "--permission-prompts=none",
        ] {
            assert!(arguments.iter().any(|argument| argument == flag));
        }
        assert!(
            !arguments
                .iter()
                .any(|argument| argument.starts_with("--session-id=")
                    || argument.starts_with("--resume="))
        );
        let initialize = record
            .frames
            .iter()
            .find(|frame| frame["request"]["subtype"] == "initialize")
            .unwrap();
        assert!(initialize["request"]["sdkMcpServers"].is_null());
        assert_eq!(initialize["request"]["systemPrompt"], "fixture system");
    }
    provider.shutdown(operation_context()).await.unwrap();
}

/// Keep the failure text from the effective terminal result only.
#[tokio::test]
async fn provider_error_message_claude_results() {
    let directory = tempfile::tempdir().unwrap();
    let launcher = PeerLauncher::new(|| {
        let mut answer = answering_peer(&["assistant response"]);
        let mut results = [
            (
                "success",
                true,
                json!([" first Ω ", " ", {"data":"marker"}, "second"]),
            ),
            ("success", true, json!(["\t"])),
            ("success", true, Value::Null),
            ("error_during_execution", false, json!([])),
            ("error_max_turns", true, json!(["limit"])),
            ("success", false, json!([])),
        ]
        .into_iter();
        Box::new(move |frame| {
            let mut frames = answer(frame)?;
            let (subtype, is_error, errors) = results.next().unwrap();
            let result = frames.last_mut().unwrap();
            result["subtype"] = json!(subtype);
            result["is_error"] = json!(is_error);
            result["result"] = if errors.is_null() {
                json!({"data":"marker"})
            } else {
                json!("result text")
            };
            result["errors"] = errors;
            Some(frames)
        })
    });
    let (provider, mut opened) = open(launcher, directory.path()).await;
    for (turn, failed, message) in [
        ("multiple", true, Some(" first Ω \nsecond")),
        ("fallback", true, Some("result text")),
        ("malformed", true, None),
        ("unmarked", true, None),
        ("limit", false, None),
        ("success", false, None),
    ] {
        let completed = run_turn(&provider, &mut opened, turn, false).await;
        assert_eq!(
            completed.result().failure_error().is_some(),
            failed,
            "{turn}"
        );
        assert_eq!(completed.result().failure_message(), message, "{turn}");
    }
    provider.shutdown(operation_context()).await.unwrap();
}

/// A reply still streaming when a steer joins is commentary, so it never holds the final-answer
/// slot; the answer to the steer is the turn's response.
#[tokio::test]
async fn reply_streaming_when_a_steer_joins_is_commentary() {
    let directory = tempfile::tempdir().unwrap();
    let launcher = PeerLauncher::new(|| {
        let mut prompt: Option<Value> = None;
        Box::new(move |frame| {
            let uuid = user_uuid(frame)?;
            let first = text_message("msg-1", &["first"]);
            match prompt.take() {
                None => {
                    prompt = Some(uuid.clone());
                    // Stream the reply's text without ending its message.
                    let mut frames = vec![lifecycle(&uuid, "queued"), lifecycle(&uuid, "started")];
                    frames.extend(first[..3].iter().cloned());
                    Some(frames)
                }
                Some(original) => {
                    // The reply ends its turn with the steer still queued.
                    let mut frames = vec![lifecycle(&uuid, "queued")];
                    frames.extend(first[3..].iter().cloned());
                    frames.push(lifecycle(&original, "completed"));
                    frames.push(result_success());
                    frames.push(lifecycle(&uuid, "started"));
                    frames.extend(text_message("msg-2", &["second"]));
                    frames.push(lifecycle(&uuid, "completed"));
                    frames.push(result_success());
                    Some(frames)
                }
            }
        })
    });
    let (provider, mut opened) = open(launcher, directory.path()).await;
    let binding = opened.binding.id.clone();
    let scope = start_prompt(&provider, &binding, "turn-1").await;
    until_message(&mut opened.events).await;
    provider
        .turn_steer(
            operation_context(),
            &binding,
            steering_request(scope, "more"),
        )
        .await
        .unwrap();
    let (events, completed) = until_completed(&mut opened.events).await;

    assert_eq!(
        classifications(&events),
        ["Known(Commentary)", "Known(Response)"]
    );
    assert!(matches!(
        completed.result().outcome(),
        forge_provider_api::turn::TurnOutcome::Completed { .. }
    ));
    provider.shutdown(operation_context()).await.unwrap();
}

/// A `can_use_tool` request reaches Harness permissions, and a denial answers the CLI with deny.
#[tokio::test]
async fn permission_requests_route_through_harness_decisions() {
    let directory = tempfile::tempdir().unwrap();
    let launcher = PeerLauncher::new(|| {
        let mut prompt: Option<Value> = None;
        Box::new(move |frame| {
            if let Some(uuid) = user_uuid(frame) {
                prompt = Some(uuid.clone());
                return Some(vec![
                    lifecycle(&uuid, "queued"),
                    lifecycle(&uuid, "started"),
                    json!({"type": "control_request", "request_id": "cli-1", "request": {
                        "subtype": "can_use_tool", "tool_name": "Bash",
                        "input": {"command": "rm -rf build"}, "tool_use_id": "toolu_1"}}),
                ]);
            }
            if frame["type"] == "control_response" {
                let uuid = prompt.take()?;
                let mut frames = text_message("msg-1", &["denied"]);
                frames.push(lifecycle(&uuid, "completed"));
                frames.push(result_success());
                return Some(frames);
            }
            None
        })
    });
    let (provider, mut opened) = open(launcher.clone(), directory.path()).await;
    let binding = opened.binding.id.clone();
    provider
        .turn_start(
            operation_context(),
            &binding,
            prompt_request(
                &binding,
                "turn-1",
                receipt("first"),
                forge_provider_api::permissions::PermissionResponse::Deny { reason: None },
            ),
        )
        .await
        .unwrap();
    until_completed(&mut opened.events).await;

    let answer = launcher.frames("control_response").pop().unwrap();
    assert_eq!(answer["response"]["request_id"], "cli-1");
    assert_eq!(answer["response"]["response"]["behavior"], "deny");
    provider.shutdown(operation_context()).await.unwrap();
}
