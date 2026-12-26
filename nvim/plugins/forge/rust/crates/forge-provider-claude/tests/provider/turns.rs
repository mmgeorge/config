use super::*;

#[tokio::test]
async fn malformed_terminal_usage_preserves_success_and_binding() {
    let directory = tempfile::tempdir().unwrap();
    let launcher = PeerLauncher::new(|| {
        let mut answer = answering_peer(&["The pond has two islands", "The survey is complete"]);
        let mut first = true;
        Box::new(move |frame| {
            let mut replies = answer(frame)?;
            if std::mem::take(&mut first) {
                *replies.last_mut().unwrap() = Reply::ResultWithMalformedUsage {
                    subtype: "success",
                    is_error: false,
                    uuid: uuid::Uuid::new_v4(),
                    usage: "unavailable",
                };
            }
            Some(replies)
        })
    });
    let (provider, mut opened) = open(launcher, directory.path()).await;
    for prompt in ["Count the islands", "Finish the survey"] {
        let completed = run_turn(&provider, &mut opened, prompt, false).await;
        assert!(matches!(
            completed.result().outcome(),
            forge_provider_api::turn::TurnOutcome::Completed { .. }
        ));
    }
    provider.shutdown(operation_context()).await.unwrap();
}

#[tokio::test]
async fn unattributed_progress_and_unknown_result_preserve_the_binding() {
    use forge_provider_api::turn::TurnOutcome;

    let directory = tempfile::tempdir().unwrap();
    let launcher = PeerLauncher::new(|| {
        let mut answer = answering_peer(&["Chart the inlet", "Record the tide"]);
        let mut first = true;
        Box::new(move |frame| {
            let mut replies = answer(frame)?;
            if std::mem::take(&mut first) {
                replies.pop().unwrap();
                replies.push(Reply::ToolProgressWithoutIdentity {
                    elapsed_time_seconds: 2,
                });
                replies.push(Reply::ResultWithMalformedUsage {
                    subtype: "new_terminal_result",
                    is_error: false,
                    uuid: uuid::Uuid::new_v4(),
                    usage: "unavailable",
                });
            }
            Some(replies)
        })
    });
    let (provider, mut opened) = open(launcher, directory.path()).await;
    let first = run_turn(&provider, &mut opened, "Chart the inlet", false).await;
    assert_eq!(first.result().outcome(), TurnOutcome::Unknown);
    let follow_up = run_turn(&provider, &mut opened, "Record the tide", false).await;
    assert!(matches!(
        follow_up.result().outcome(),
        TurnOutcome::Completed { .. }
    ));
    provider.shutdown(operation_context()).await.unwrap();
}

#[tokio::test]
async fn interactive_tool_prompt_is_denied_without_stopping_turn() {
    use forge_provider_api::{ProviderConnectionEvent, ProviderEvent, ProviderNoticeSeverity};
    let directory = tempfile::tempdir().unwrap();
    let launcher = PeerLauncher::new(|| {
        let mut prompt = None;
        Box::new(move |frame| {
            if let Some(uuid) = user_uuid(frame) {
                let started = lifecycle(&uuid, "started");
                prompt = Some(uuid);
                return Some(vec![started, Reply::interactive_permission()]);
            }
            let uuid = prompt
                .take()
                .filter(|_| frame.response.request_id == "pond-question")?;
            Some(vec![lifecycle(&uuid, "completed"), result_success()])
        })
    });
    let provider =
        ClaudeProvider::with_launcher(launcher.clone(), directory.path().join("runtime"));
    let mut opened = provider
        .thread_open(operation_context(), session_request(directory.path()))
        .await
        .unwrap();
    let request = prompt_request(
        &opened.binding.id,
        "Count the ponds",
        receipt("ponds"),
        forge_provider_api::permissions::PermissionResponse::Allow,
    );
    provider
        .turn_start(operation_context(), &opened.binding.id, request)
        .await
        .unwrap();
    let (events, _) = until_completed(&mut opened.events).await;
    assert!(events.iter().any(|event| matches!(event,
        ProviderEvent::Provider { event: ProviderConnectionEvent::Warning(warning) }
            if warning.severity == ProviderNoticeSeverity::Error && warning.message.as_str().contains("interactive tool prompts")
    )));
    let frames = launcher.frames("control_response");
    let response = frames
        .iter()
        .find(|frame| frame.response.request_id == "pond-question")
        .unwrap();
    assert_eq!(response.response.response.behavior, "deny");
    provider.shutdown(operation_context()).await.unwrap();
}

#[tokio::test]
async fn native_advisories_surface_their_category_and_detail() {
    use forge_provider_api::{
        ProviderConnectionEvent, ProviderErrorKind, ProviderEvent, ProviderNoticeSeverity,
        ProviderWarningKind,
    };
    let events = record_pond_turn_events(Reply::pond_advisories()).await;
    let warnings = events
        .iter()
        .filter_map(|event| match event {
            ProviderEvent::Provider {
                event: ProviderConnectionEvent::Warning(warning),
            } => Some(warning),
            _ => None,
        })
        .collect::<Vec<_>>();
    for text in [
        "Heron",
        "Stream survey blocked",
        "Conversation reset",
        "Field notes too large",
    ] {
        assert!(
            warnings.iter().any(
                |warning| warning.severity == ProviderNoticeSeverity::Warning
                    && warning.message.as_str().contains(text)
            ),
            "missing notice containing {text}"
        );
    }
    assert!(warnings.iter().any(|warning| matches!(
        warning.kind,
        ProviderWarningKind::NativeNotice {
            category: ProviderErrorKind::Authorization
        }
    )));
}

#[tokio::test]
async fn streamed_tool_details_reach_the_admitted_item() {
    use forge_provider_api::{ItemEvent, ProviderEvent, TextUpdate, ToolItemEvent};
    let events = record_pond_turn_events(Reply::pond_tool_progress()).await;
    let input_item = events
        .iter()
        .find_map(|event| match event {
            ProviderEvent::Item {
                item_id,
                event:
                    ItemEvent::Tool {
                        event: ToolItemEvent::Input(TextUpdate::Append(input)),
                    },
                ..
            } if input.contains("pond") => Some(item_id),
            _ => None,
        })
        .expect("streamed input reached the tool item");
    for detail in ["3 seconds", "Surveyed the pond"] {
        assert!(events.iter().any(|event| matches!(event,
            ProviderEvent::Item { item_id, event: ItemEvent::Tool {
                event: ToolItemEvent::Output(TextUpdate::Append(text)),
            }, .. } if item_id == input_item && text.contains(detail)
        )));
    }
}

async fn record_pond_turn_events(script: Vec<Reply>) -> Vec<forge_provider_api::ProviderEvent> {
    let directory = tempfile::tempdir().unwrap();
    let launcher = PeerLauncher::new(move || {
        let script = script.clone();
        Box::new(move |frame| {
            let uuid = user_uuid(frame)?;
            let mut replies = vec![lifecycle(&uuid, "queued"), lifecycle(&uuid, "started")];
            replies.extend(script.clone());
            replies.extend(text_message("pond-answer", &["Survey complete"]));
            replies.extend([lifecycle(&uuid, "completed"), result_success()]);
            Some(replies)
        })
    });
    let provider = ClaudeProvider::with_launcher(launcher, directory.path().join("runtime"));
    let mut opened = provider
        .thread_open(operation_context(), session_request(directory.path()))
        .await
        .unwrap();
    let request = prompt_request(
        &opened.binding.id,
        "Survey the pond",
        receipt("survey"),
        forge_provider_api::permissions::PermissionResponse::Allow,
    );
    provider
        .turn_start(operation_context(), &opened.binding.id, request)
        .await
        .unwrap();
    let (events, _) = until_completed(&mut opened.events).await;
    provider.shutdown(operation_context()).await.unwrap();
    events
}

/// Drive the native Agent hook and inspect the reply before any tool can execute.
async fn palette_hook(
    preference: forge_provider_api::AgentOverride,
    effort: Option<&'static str>,
) -> Option<peer::HookOutput> {
    let directory = tempfile::tempdir().unwrap();
    let launcher = PeerLauncher::new(move || {
        let mut prompt = None;
        Box::new(move |frame| {
            if frame.request.subtype == "initialize" {
                return Some(vec![success(
                    frame.request_id.clone(),
                    ControlResult::Agents {
                        models: peer::catalog_models(),
                        agents: vec![peer::Agent {
                            name: "painter",
                            description: "Choose a palette",
                            model: "opus",
                        }],
                        claude_code_version: "2.1.317",
                    },
                )]);
            }
            if let Some(uuid) = user_uuid(frame) {
                let mut replies = vec![lifecycle(&uuid, "queued"), lifecycle(&uuid, "started")];
                prompt = Some(uuid);
                replies.extend(Reply::agent_start(effort));
                return Some(replies);
            }
            if frame.response.request_id == "palette-hook" {
                let uuid = prompt.take()?;
                let mut replies = vec![Reply::tool_interrupted()];
                replies.extend(text_message("answer", &["done"]));
                replies.push(lifecycle(&uuid, "completed"));
                replies.push(result_success());
                return Some(replies);
            }
            None
        })
    });
    let provider =
        ClaudeProvider::with_launcher(launcher.clone(), directory.path().join("runtime"));
    let mut session = session_request(directory.path());
    session.configuration.resources.native_agents = true;
    let mut opened = provider
        .thread_open(operation_context(), session)
        .await
        .unwrap();
    let mut request = prompt_request(
        &opened.binding.id,
        "palette",
        receipt("first"),
        forge_provider_api::permissions::PermissionResponse::Allow,
    );
    request
        .configuration
        .agent_overrides
        .insert("painter".into(), preference);
    provider
        .turn_start(operation_context(), &opened.binding.id, request)
        .await
        .unwrap();
    until_completed(&mut opened.events).await;
    provider.shutdown(operation_context()).await.unwrap();
    launcher
        .frames("control_response")
        .into_iter()
        .find(|frame| frame.response.request_id == "palette-hook")
        .unwrap()
        .response
        .response
        .hook
}

#[tokio::test]
async fn agent_override_preserves_native_arguments_and_never_grants_permission() {
    for (requested, expected) in [(None, "low"), (Some("high"), "high")] {
        let reply = palette_hook(
            forge_provider_api::AgentOverride {
                model: Some("haiku".into()),
                effort: Some("low".into()),
                ..Default::default()
            },
            requested,
        )
        .await
        .unwrap();
        assert_eq!(reply.permission_decision, None);
        let call = reply.updated_input.unwrap();
        assert_eq!(call.subagent_type, "painter");
        assert_eq!(call.prompt, "Pick two colors");
        assert_eq!(call.description, "Palette");
        assert_eq!(call.model.as_deref(), Some("haiku"));
        assert_eq!(call.effort.as_deref(), Some(expected));
    }
}

#[tokio::test]
async fn agent_override_denies_disabled_role_but_reset_preserves_native_policy() {
    let reply = palette_hook(
        forge_provider_api::AgentOverride {
            enabled: Some(false),
            ..Default::default()
        },
        None,
    )
    .await
    .unwrap();
    assert_eq!(reply.permission_decision.as_deref(), Some("deny"));
    assert!(reply.updated_input.is_none());
    assert!(palette_hook(Default::default(), None).await.is_none());
}

/// Read the child stream through Main completion so the test detects misplaced text.
async fn palette_reply(
    forwarded: Option<&'static str>,
    parents: &'static [&'static str],
) -> (String, String) {
    use forge_provider_api::{ProviderEvent, TurnEvent};
    let directory = tempfile::tempdir().unwrap();
    let launcher = PeerLauncher::new(move || {
        Box::new(move |frame| {
            let uuid = user_uuid(frame)?;
            let mut replies = vec![lifecycle(&uuid, "queued"), lifecycle(&uuid, "started")];
            replies.extend(Reply::agent_reply(forwarded, parents));
            replies.extend(text_message("answer", &["done"]));
            replies.push(lifecycle(&uuid, "completed"));
            replies.push(result_success());
            Some(replies)
        })
    });
    let provider = ClaudeProvider::with_launcher(launcher, directory.path().join("runtime"));
    let mut session = session_request(directory.path());
    session.configuration.resources.native_agents = true;
    let root = session.thread_id.clone();
    let mut opened = provider
        .thread_open(operation_context(), session)
        .await
        .unwrap();
    let request = prompt_request(
        &opened.binding.id,
        "palette",
        receipt("first"),
        forge_provider_api::permissions::PermissionResponse::Allow,
    );
    provider
        .turn_start(operation_context(), &opened.binding.id, request)
        .await
        .unwrap();
    let mut main = Vec::new();
    let mut child = Vec::new();
    let mut conflict = false;
    let mut child_progress = false;
    loop {
        let event = opened.events.recv().await.unwrap().unwrap().event;
        match &event {
            ProviderEvent::Agent {
                event:
                    forge_provider_api::AgentEvent::Lifecycle {
                        event: forge_provider_api::AgentLifecycleEvent::Updated { agent, .. },
                    },
                ..
            } if agent.task.as_deref() == Some("Mixing the palette") => child_progress = true,
            ProviderEvent::Provider {
                event: forge_provider_api::ProviderConnectionEvent::Warning(warning),
            } if warning.message.as_str().contains("different agent ID") => conflict = true,
            ProviderEvent::Turn {
                thread_id,
                event: TurnEvent::Completed(_),
                ..
            } if thread_id == &root => break,
            ProviderEvent::Item { thread_id, .. } if thread_id == &root => main.push(event),
            ProviderEvent::Item { .. } => child.push(event),
            _ => {}
        }
    }
    provider.shutdown(operation_context()).await.unwrap();
    assert_eq!(conflict, forwarded.is_some());
    assert_eq!(child_progress, forwarded.is_some());
    if let Some(text) = forwarded {
        use forge_provider_api::{ItemEvent, ItemStart};
        let first = child.iter().find_map(|event| match event {
            ProviderEvent::Item {
                event: ItemEvent::Started(ItemStart::AgentMessage(start)),
                ..
            } => Some(start.text.as_str()),
            _ => None,
        });
        assert_eq!(
            first.and_then(|text| text.chars().next()),
            text.chars().next()
        );
        assert_eq!(first.map(str::len), text.chars().next().map(char::len_utf8));
    }
    (streamed_text(&main), streamed_text(&child))
}

#[tokio::test]
async fn native_child_recovers_only_public_agent_result_text() {
    assert_eq!(
        palette_reply(None, &["toolu_1"]).await,
        ("done".into(), "Blue".into())
    );
}

#[tokio::test]
async fn native_child_prefers_forwarded_reply_over_result_summary() {
    assert_eq!(
        palette_reply(Some("Azure"), &["toolu_1"]).await,
        ("done".into(), "Azure".into())
    );
}

#[tokio::test]
async fn native_child_rejects_ambiguous_result_metadata() {
    assert_eq!(
        palette_reply(None, &["toolu_1", "other"]).await,
        ("done".into(), String::new())
    );
}

/// Foreground delegation exposes Agent and preserves ordinary prompt delivery.
#[tokio::test]
async fn native_agents_allow_the_parent_prompt() {
    let directory = tempfile::tempdir().unwrap();
    let launcher = PeerLauncher::new(|| answering_peer(&["ready"]));
    let provider =
        ClaudeProvider::with_launcher(launcher.clone(), directory.path().join("runtime"));
    let mut session = session_request(directory.path());
    session.configuration.resources.native_agents = true;
    let mut opened = provider
        .thread_open(operation_context(), session)
        .await
        .unwrap();
    let request = prompt_request(
        &opened.binding.id,
        "turn-1",
        receipt("first"),
        forge_provider_api::permissions::PermissionResponse::Allow,
    );
    provider
        .turn_start(operation_context(), &opened.binding.id, request)
        .await
        .unwrap();
    let (events, _) = until_completed(&mut opened.events).await;
    assert_eq!(streamed_text(&events), "ready");
    assert_eq!(launcher.frames("user").len(), 1);
    let arguments = launcher.record.lock().unwrap().launches[0].clone();
    assert!(
        arguments
            .iter()
            .any(|argument| argument == "--forward-subagent-text")
    );
    let disabled = arguments
        .iter()
        .find_map(|arg| arg.strip_prefix("--disallowedTools="))
        .unwrap();
    assert!(!disabled.split(',').any(|name| name == "Agent"));
    assert!(!disabled.split(',').any(|name| name == "Task"));
    assert!(disabled.split(',').any(|name| name == "SendMessage"));
    provider.shutdown(operation_context()).await.unwrap();
}

/// A retained background process must not acquire the primary session's assignment tools.
#[tokio::test]
async fn background_rejects_inherited_native_delegation() {
    let directory = tempfile::tempdir().unwrap();
    let launcher = PeerLauncher::new(|| answering_peer(&["ready"]));
    let provider =
        ClaudeProvider::with_launcher(launcher.clone(), directory.path().join("runtime"));
    let mut session = session_request(directory.path());
    session.mode = forge_provider_api::SessionMode::Background;
    session.configuration.resources.native_agents = true;
    let _opened = provider
        .thread_open(operation_context(), session)
        .await
        .unwrap();
    let arguments = launcher.record.lock().unwrap().launches[0].clone();
    assert!(
        !arguments
            .iter()
            .any(|argument| argument == "--forward-subagent-text")
    );
    let disabled = arguments
        .iter()
        .find_map(|arg| arg.strip_prefix("--disallowedTools="))
        .unwrap();
    assert!(disabled.split(',').any(|name| name == "Agent"));
    assert!(disabled.split(',').any(|name| name == "Task"));
    provider.shutdown(operation_context()).await.unwrap();
}

#[tokio::test]
async fn plan_discussion_places_the_image_before_instructions_and_user_text() {
    use forge_provider_api::forge::{GoalTask, Task, TurnInput, TurnKind};

    let directory = tempfile::tempdir().unwrap();
    let launcher = PeerLauncher::new(|| answering_peer(&["hel", "lo"]));
    let (provider, mut opened) = open(launcher.clone(), directory.path()).await;
    let mut request = prompt_request(
        &opened.binding.id,
        "turn-1",
        receipt("first"),
        forge_provider_api::permissions::PermissionResponse::Allow,
    );
    request.context.record = "k3f9".into();
    request.context.task = Some(Task::Goal(GoalTask {
        objective: "Ship.".into(),
    }));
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
    until_completed(&mut opened.events).await;

    let prompt = &launcher.frames("user")[0];
    assert_eq!(prompt.client_composed, Some(true));
    assert!(!prompt.uuid.is_empty());
    assert_eq!(prompt.origin.kind, "human");
    let content = &prompt.message.content;
    assert_eq!(content.len(), 4);
    assert_eq!(content[0].text(), "image context");
    let instructions = content[2].text();
    assert!(
        instructions.starts_with("<forge>\n<instructions>\nContinue discussing the active plan")
    );
    assert!(instructions.ends_with("</task>\n</forge>"));
    assert_eq!(content[3].text(), "why?");
    let peer::PromptBlock::Image { source } = &content[1] else {
        panic!("expected image")
    };
    assert_eq!(source.kind, "base64");
    assert_eq!(source.media_type, "image/png");
    assert_eq!(source.data, "AQID");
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
            (frame.request.subtype == "get_context_usage").then(|| {
                vec![success(
                    frame.request_id.clone(),
                    ControlResult::context_breakdown(),
                )]
            })
        })
    });
    let (provider, opened) = open(launcher.clone(), directory.path()).await;
    let report = provider
        .context_breakdown(operation_context(), &opened.binding.id)
        .await
        .unwrap()
        .unwrap();
    assert_eq!((report.usage.used, report.usage.size), (174, 1000));
    assert_eq!(report.categories[0].section, ContextSection::ThreadMessages);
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

fn instruction_peer(workspace: &std::path::Path) -> Arc<PeerLauncher> {
    PeerLauncher::new({
        let initial = workspace.join("CLAUDE.md");
        let nested = workspace.join("nested/CLAUDE.md");
        let workspace = workspace.to_string_lossy().into_owned();
        move || {
            let initial = initial.clone();
            let nested = nested.clone();
            let workspace = workspace.clone();
            let mut prompt = None;
            let mut previous_prompt = None;
            Box::new(move |frame| {
                if frame.request.subtype == "get_context_usage" {
                    return Some(vec![success(
                        frame.request_id.clone(),
                        ControlResult::Context {
                            total_tokens: 100,
                            max_tokens: 200000,
                            memory_files: vec![peer::MemoryFile {
                                path: initial.clone(),
                                kind: "Project",
                                tokens: 20,
                            }],
                        },
                    )]);
                }
                if let Some(uuid) = user_uuid(frame) {
                    prompt = Some(uuid.clone());
                    return Some(vec![
                        lifecycle(&uuid, "queued"),
                        lifecycle(&uuid, "started"),
                        instructions(
                            "stale-instruction-load",
                            format!("{workspace}/stale.md").into(),
                            previous_prompt.clone(),
                            None,
                        ),
                        instructions(
                            "instruction-load",
                            nested.clone(),
                            Some(uuid),
                            Some(workspace.clone()),
                        ),
                    ]);
                }
                if frame.kind == "control_response"
                    && frame.response.request_id == "instruction-load"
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
    })
}

/// Startup discovery runs once. A hook from the previous turn must be ignored.
#[tokio::test]
async fn initial_and_lazy_instruction_reads_keep_their_original_turn() {
    let directory = tempfile::tempdir().unwrap();
    let workspace = directory.path();
    let initial = workspace.join("CLAUDE.md");
    let nested = workspace.join("nested/CLAUDE.md");
    let launcher = instruction_peer(workspace);
    let (provider, mut opened) = open(launcher.clone(), workspace).await;
    for (turn, expected) in [
        ("first", vec![initial, nested.clone()]),
        ("second", vec![nested]),
    ] {
        start_prompt(&provider, &opened.binding.id, turn).await;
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
        assert_eq!(reads, expected, "{turn}");
    }
    // One startup query and one accounting query per completed turn.
    assert_eq!(context_queries(&launcher), 3);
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
            .find(|frame| frame.request.subtype == "initialize")
            .unwrap();
        assert!(initialize.request.sdk_mcp_servers.is_none());
        assert_eq!(initialize.request.system_prompt, "fixture system");
    }
    provider.shutdown(operation_context()).await.unwrap();
}

/// Keep the failure text from the effective terminal result only.
#[tokio::test]
async fn provider_error_message_claude_results() {
    let directory = tempfile::tempdir().unwrap();
    let launcher = PeerLauncher::new(|| {
        let mut answer = answering_peer(&["assistant response"]);
        let marker = peer::Diagnostic::Structured { data: "marker" };
        let mut results = [
            (
                "success",
                true,
                vec![
                    " first Ω ".into(),
                    " ".into(),
                    marker.clone(),
                    "second".into(),
                ],
                "result text".into(),
            ),
            ("success", true, vec!["\t".into()], "result text".into()),
            ("success", true, vec![], marker),
            (
                "error_during_execution",
                false,
                vec![],
                "result text".into(),
            ),
            (
                "error_max_turns",
                true,
                vec!["limit".into()],
                "result text".into(),
            ),
            ("success", false, vec![], "result text".into()),
        ]
        .into_iter();
        Box::new(move |frame| {
            let mut frames = answer(frame)?;
            let (subtype, is_error, errors, text) = results.next().unwrap();
            let result = frames.last_mut().unwrap().turn_result();
            result.subtype = subtype;
            result.is_error = is_error;
            result.errors = errors;
            result.result = Some(text);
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
        let mut prompt: Option<String> = None;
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
    steer(
        &provider,
        &binding,
        steering_request(scope, "more", "steer"),
    )
    .await;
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
        let mut prompt: Option<String> = None;
        Box::new(move |frame| {
            if let Some(uuid) = user_uuid(frame) {
                prompt = Some(uuid.clone());
                return Some(vec![
                    lifecycle(&uuid, "queued"),
                    lifecycle(&uuid, "started"),
                    Reply::permission(),
                ]);
            }
            if frame.kind == "control_response" {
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
    assert_eq!(answer.response.request_id, "cli-1");
    assert_eq!(answer.response.response.behavior, "deny");
    provider.shutdown(operation_context()).await.unwrap();
}

fn instructions(
    request_id: &'static str,
    file_path: std::path::PathBuf,
    prompt_id: Option<String>,
    cwd: Option<String>,
) -> Reply {
    Reply::ControlRequest {
        request_id,
        request: peer::Hook::HookCallback {
            callback_id: "forge-instructions",
            input: peer::Instructions {
                hook_event_name: "InstructionsLoaded",
                file_path,
                prompt_id,
                load_reason: cwd.as_ref().map(|_| "nested_traversal"),
                cwd,
            },
        },
    }
}
