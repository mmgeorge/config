use super::*;

/// Run one native subagent in the order and scoping Copilot reports a built-in subagent.
///
/// The delegating turn starts a tool call for the subagent, and the subagent's start follows
/// that call. The child opens its own turn, reads a file behind a permission request made under
/// its own authority, and reports its completion from inside its own scope before its turn
/// terminal. The delegating call completes last.
///
/// With `cancellation`, the child waits after its read until the delegating turn is cancelled,
/// so its response and finish reach the host only after the cancel request.
pub(super) async fn run_native_subagent(
    session: &MockSession,
    sink: &AdapterActivityWriter,
    turn: &TurnAddress,
    name: String,
    text: String,
    cancellation: Option<&mut watch::Receiver<bool>>,
) -> Result<(), ProviderError> {
    ensure_open(session, ProviderOperation::TurnStart)?;
    let protocol = || failure(ProviderOperation::TurnStart, ProviderFailureKind::Protocol);
    let delegation_item =
        ItemId::new(uuid::Uuid::new_v4().to_string()).expect("allocated item ID is nonempty");
    let delegation = ToolDescriptor {
        semantics: Default::default(),
        name: "search_code_subagent".into(),
        title: format!("Delegate to {name}"),
        arguments: InspectableArguments::capture(SearchArguments { query: &text })
            .expect("search arguments serialize"),
    };
    sink.send_wait(AdapterActivity::Item {
        thread_id: turn.thread_id.clone(),
        turn_id: turn.turn_id.clone(),
        item_id: delegation_item.clone(),
        event: ItemEvent::Started(ItemStart::ToolCall(delegation)),
    })
    .await?;
    sink.send_wait(AdapterActivity::Item {
        thread_id: turn.thread_id.clone(),
        turn_id: turn.turn_id.clone(),
        item_id: delegation_item.clone(),
        event: ItemEvent::Tool {
            event: ToolItemEvent::ExecutionStarted,
        },
    })
    .await?;
    let agent_id = AgentId::new(uuid::Uuid::new_v4().to_string()).map_err(|_| protocol())?;
    let child_scope = InvocationScope::new(
        turn.scope
            .thread_id
            .child(&agent_id)
            .map_err(|_| protocol())?,
        turn.scope.exchange_id.clone(),
    );
    let child = TurnAddress {
        thread_id: child_scope.thread_id.clone(),
        turn_id: child_scope.turn_id().map_err(|_| protocol())?,
        scope: child_scope,
    };
    let agent = Arc::new(AgentDescription {
        model: Some("atlas".into()),
        reasoning_effort: Some("high".into()),
        parent_agent_id: None,
        delegation: Some(AgentDelegation {
            parent_thread_id: turn.thread_id.clone(),
            parent_turn_id: turn.turn_id.clone(),
            parent_item_id: None,
        }),
        thread_id: Some(child.thread_id.clone()),
        definition: forge_provider_api::AgentProfile::Known(name.clone()),
        nickname: Some(name),
        task: None,
    });
    sink.send_wait(AdapterActivity::Agent {
        agent_id: agent_id.clone(),
        event: AgentEvent::Lifecycle {
            event: AgentLifecycleEvent::Started {
                agent: agent.clone(),
                state: AgentActiveState::Starting,
            },
        },
    })
    .await?;
    let parent = session.sink.invocation_sink(&turn.scope)?;
    let publisher = parent.observed_turn_publisher(child.clone())?;
    publisher.start_handle().observed(now_ms()).await?;
    let writer = parent
        .activity_writer()
        .register_observed_turn(child.clone())?;
    let path = "README.md".to_owned();
    let read_item =
        ItemId::new(uuid::Uuid::new_v4().to_string()).expect("allocated item ID is nonempty");
    let read_tool = ToolDescriptor {
        semantics: Default::default(),
        name: "view".into(),
        title: format!("Read {path}"),
        arguments: InspectableArguments::capture(FileArguments { path: &path })
            .expect("file arguments serialize"),
    };
    writer
        .send_wait(AdapterActivity::Item {
            thread_id: child.thread_id.clone(),
            turn_id: child.turn_id.clone(),
            item_id: read_item.clone(),
            event: ItemEvent::Started(ItemStart::ToolCall(read_tool)),
        })
        .await?;
    writer
        .send_wait(AdapterActivity::Item {
            thread_id: child.thread_id.clone(),
            turn_id: child.turn_id.clone(),
            item_id: read_item.clone(),
            event: ItemEvent::Tool {
                event: ToolItemEvent::ExecutionStarted,
            },
        })
        .await?;
    writer
        .send_wait(AdapterActivity::Item {
            thread_id: child.thread_id.clone(),
            turn_id: child.turn_id.clone(),
            item_id: read_item,
            event: ItemEvent::Completed(ItemCompletion::ToolCall(ToolCompletion {
                outcome: ToolOutcome::Succeeded,
                descriptor: None,
                output: None,
                changes: Default::default(),
            })),
        })
        .await?;
    if let Some(cancelled) = cancellation {
        // A closed channel means the invocation ended; the child reports its output either way.
        let _ = cancelled.wait_for(|value| *value).await;
    }
    let item_id =
        ItemId::new(uuid::Uuid::new_v4().to_string()).expect("allocated item ID is nonempty");
    let text = Arc::new(text);
    for activity in AdapterActivity::complete_agent_message(
        &child.thread_id,
        &child.turn_id,
        &item_id,
        AgentMessageStart {
            text: Arc::clone(&text),
            classification: MessageClassification::Known(AgentMessageRole::Response),
        },
        MessageCompletion {
            text,
            outcome: MessageOutcome::Completed,
        },
    ) {
        writer.send_wait(activity).await?;
    }
    writer
        .send_wait(AdapterActivity::Agent {
            agent_id,
            event: AgentEvent::Lifecycle {
                event: AgentLifecycleEvent::Finished {
                    agent,
                    outcome: AgentOutcome::Completed,
                },
            },
        })
        .await?;
    publisher.native_ended().await;
    let completed_at = now_ms();
    let result = TurnResult::new(
        TurnOutcome::Completed {
            stop_reason: forge_provider_api::turn::TurnCompletionReason::Normal,
        },
        completed_at,
        None,
        Vec::new(),
        Vec::new(),
        None,
    )
    .map_err(|_| protocol())?;
    publisher.completed(result, completed_at).await?;
    sink.send_wait(AdapterActivity::Item {
        thread_id: turn.thread_id.clone(),
        turn_id: turn.turn_id.clone(),
        item_id: delegation_item,
        event: ItemEvent::Completed(ItemCompletion::ToolCall(ToolCompletion {
            outcome: ToolOutcome::Succeeded,
            descriptor: None,
            output: None,
            changes: Default::default(),
        })),
    })
    .await?;
    Ok(())
}

/// Authorize and report a native file edit through the same provider boundary as real editors.
pub(super) async fn run_file_write(
    session: &MockSession,
    request: &PromptRequest,
    sink: &AdapterActivityWriter,
    turn: &TurnAddress,
    path: String,
    text: String,
) -> Result<(), ProviderError> {
    ensure_open(session, ProviderOperation::TurnStart)?;
    request.permissions.before_tool(&request.scope).await?;
    // The edit's item is admitted only after its write is authorized.
    let item_id =
        ItemId::new(uuid::Uuid::new_v4().to_string()).expect("allocated identity is nonempty");
    let permission = PermissionRequest {
        id: uuid::Uuid::new_v4().to_string(),
        provider: REGISTRATION.identity(),
        subject: PermissionSubject::Tool(item_id.clone()),
        reason: None,
        target_list: vec![PermissionTarget::Write { path: path.clone() }],
    };
    if !matches!(
        request
            .permissions
            .authorize(&request.scope, permission)
            .await,
        PermissionResponse::Allow
    ) {
        return Err(failure(
            ProviderOperation::TurnStart,
            ProviderFailureKind::Authorization,
        ));
    }
    let descriptor = ToolDescriptor {
        semantics: Default::default(),
        name: "write_file".into(),
        title: format!("Write {path}"),
        arguments: InspectableArguments::capture(FileArguments { path: &path })
            .expect("file arguments serialize"),
    };
    sink.send_wait(AdapterActivity::Item {
        thread_id: turn.thread_id.clone(),
        turn_id: turn.turn_id.clone(),
        item_id: item_id.clone(),
        event: ItemEvent::Started(ItemStart::FileChange(descriptor)),
    })
    .await?;
    let destination = std::path::Path::new(&path);
    let (kind, original) = match std::fs::read_to_string(destination) {
        Ok(original) => (ProviderChangeKind::Update, original),
        Err(error) if error.kind() == std::io::ErrorKind::NotFound => {
            (ProviderChangeKind::Add, String::new())
        }
        Err(_) => return Err(failure(ProviderOperation::TurnStart, ProviderFailureKind::Runtime)),
    };
    let diff = write_patch(&path, kind, &original, &text);
    if let Some(parent) = destination.parent() {
        std::fs::create_dir_all(parent)
            .map_err(|_| failure(ProviderOperation::TurnStart, ProviderFailureKind::Runtime))?;
    }
    std::fs::write(destination, text)
        .map_err(|_| failure(ProviderOperation::TurnStart, ProviderFailureKind::Runtime))?;
    sink.send_wait(AdapterActivity::Item {
        thread_id: turn.thread_id.clone(),
        turn_id: turn.turn_id.clone(),
        item_id,
        event: ItemEvent::Completed(ItemCompletion::FileChange(ToolCompletion {
            outcome: ToolOutcome::Succeeded,
            descriptor: None,
            output: None,
            changes: ProviderChangeSet::from(vec![ProviderFileChange {
                path,
                move_path: None,
                kind,
                diff,
            }]),
        })),
    })
    .await?;
    Ok(())
}

fn write_patch(path: &str, kind: ProviderChangeKind, original: &str, text: &str) -> String {
    if kind == ProviderChangeKind::Add && text.is_empty() {
        return format!("diff --git a/{path} b/{path}\nnew file mode 100644\n");
    }
    let old_path = if kind == ProviderChangeKind::Add { "/dev/null" } else { path };
    similar::TextDiff::from_lines(original, text)
        .unified_diff()
        .header(old_path, path)
        .to_string()
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn writes_distinguish_empty_creation_from_missing_evidence() {
        let empty = write_patch("notes", ProviderChangeKind::Add, "", "");
        assert_eq!(empty, "diff --git a/notes b/notes\nnew file mode 100644\n");
        let update = write_patch("notes", ProviderChangeKind::Update, "red\n", "green");
        assert!(update.contains("-red\n+green\n\\ No newline at end of file"), "{update}");
    }
}

#[derive(serde::Serialize)]
pub(super) struct FileArguments<'a> {
    pub(super) path: &'a str,
}

#[derive(serde::Serialize)]
struct SearchArguments<'a> {
    query: &'a str,
}

pub(super) fn mock_call_id() -> control::ToolCallId {
    control::ToolCallId::new(uuid::Uuid::new_v4().to_string())
        .expect("allocated tool identity is nonempty")
}

/// Execute a scripted host tool while retaining its original item ownership.
pub(super) async fn run_tool_call(
    session: &MockSession,
    request: &PromptRequest,
    sink: &AdapterActivityWriter,
    turn: &TurnAddress,
    mut call: control::ToolCall,
) -> Result<Option<String>, ProviderError> {
    let name = call.name.as_str();
    if !request.tools.iter().any(|tool| tool.name == name) {
        return Err(failure(
            ProviderOperation::TurnStart,
            ProviderFailureKind::Rejected,
        ));
    }
    let item_id = ItemId::new(call.id.as_str()).expect("allocated tool identity is nonempty");
    call.item_id = Some(item_id.clone());
    let item = |event| AdapterActivity::Item {
        thread_id: turn.thread_id.clone(),
        turn_id: turn.turn_id.clone(),
        item_id: item_id.clone(),
        event,
    };
    let descriptor = ToolDescriptor {
        semantics: Default::default(),
        name: name.into(),
        title: name.into(),
        arguments: InspectableArguments::from_call(&call),
    };
    sink.send_wait(item(ItemEvent::Started(ItemStart::ToolCall(descriptor))))
        .await?;
    let permission = PermissionRequest {
        id: uuid::Uuid::new_v4().to_string(),
        provider: REGISTRATION.identity(),
        subject: PermissionSubject::Tool(item_id.clone()),
        reason: None,
        target_list: vec![PermissionTarget::HostTool { name: name.into() }],
    };
    ensure_open(session, ProviderOperation::TurnStart)?;
    request.permissions.before_tool(&request.scope).await?;
    let (outcome, output, cancelled) = match request
        .permissions
        .authorize(&request.scope, permission)
        .await
    {
        PermissionResponse::Allow => {
            ensure_open(session, ProviderOperation::TurnStart)?;
            sink.send_wait(item(ItemEvent::Tool {
                event: ToolItemEvent::ExecutionStarted,
            }))
            .await?;
            match request.provider_tools.call(&request.scope, call).await {
                Ok(output) => (ToolOutcome::Succeeded, Some(output), false),
                Err(_) => (
                    ToolOutcome::Failed {
                        diagnostic: ToolDiagnostic {
                            kind: ProviderFailureKind::Unknown,
                            message: SanitizedMessage::new("host tool failed")
                                .expect("static tool failure is sanitized"),
                        },
                    },
                    None,
                    false,
                ),
            }
        }
        PermissionResponse::Deny { reason } => (
            ToolOutcome::Denied {
                reason: SanitizedMessage::new(
                    reason
                        .filter(|text| !text.trim().is_empty())
                        .unwrap_or_else(|| "Permission denied".into()),
                )
                .expect("denial fallback is nonempty"),
            },
            None,
            false,
        ),
        PermissionResponse::Cancelled => (ToolOutcome::Cancelled, None, true),
    };
    let result = output.clone();
    sink.send_wait(item(ItemEvent::Completed(ItemCompletion::ToolCall(
        ToolCompletion {
            outcome,
            output,
            descriptor: None,
            changes: Default::default(),
        },
    ))))
    .await?;
    if cancelled {
        return Err(ProviderError::Cancelled);
    }
    Ok(result)
}

/// Save the project's current check catalog when an unscripted planning or check-setup turn finds
/// checks unconfigured or invalid.
///
/// Planning needs a saved check configuration before it can select coverage. Harness asks for that
/// configuration in a Chat-mode turn that directs the provider to the forge-checks skill, so the
/// mock treats a Plan turn or a turn naming that skill as setup. It reads the catalog, then submits
/// its valid definitions through check_definition_edit, which follows the session's tool-approval
/// mode like any other edit. An invalid configuration lists no definitions and reports its parse
/// error, so the resubmission replaces it with an empty valid configuration.
pub(super) async fn configure_unset_checks(
    session: &MockSession,
    request: &PromptRequest,
    prompt: &str,
    sink: &AdapterActivityWriter,
    turn: &TurnAddress,
) -> Result<(), ProviderError> {
    let has_check_tools = [
        "check_definition_list",
        "check_definition_details",
        "check_definition_edit",
    ]
    .iter()
    .all(|name| request.tools.iter().any(|tool| tool.name == *name));
    let requests_setup =
        request.execution == ExecutionMode::Planning || prompt.contains("forge-checks");
    if !requests_setup || !has_check_tools {
        return Ok(());
    }
    #[derive(serde::Deserialize)]
    struct Catalog {
        configured: Option<bool>,
        error: Option<String>,
        revision: String,
        definitions: Vec<DefinitionSummary>,
    }
    #[derive(serde::Deserialize)]
    struct DefinitionSummary {
        name: String,
    }
    #[derive(serde::Serialize)]
    struct DefinitionRequest<'a> {
        check: &'a str,
    }
    #[derive(serde::Deserialize)]
    struct Details {
        definition: forge_checks::explicit::Definition,
    }
    #[derive(serde::Serialize)]
    struct Edit {
        expected_revision: String,
        config: Vec<forge_checks::explicit::Definition>,
    }

    #[derive(serde::Serialize)]
    struct Empty {}

    let protocol = || failure(ProviderOperation::TurnStart, ProviderFailureKind::Protocol);
    let output = run_tool_call(
        session,
        request,
        sink,
        turn,
        control::ToolCall::new(mock_call_id(), "check_definition_list", Empty {})
            .map_err(|_| protocol())?,
    )
    .await?
    .ok_or_else(protocol)?;
    let catalog: Catalog = serde_json::from_str(&output).map_err(|_| protocol())?;
    if catalog.configured != Some(false) && catalog.error.is_none() {
        return Ok(());
    }
    let mut config = Vec::new();
    for definition in catalog.definitions {
        let output = run_tool_call(
            session,
            request,
            sink,
            turn,
            control::ToolCall::new(
                mock_call_id(),
                "check_definition_details",
                DefinitionRequest {
                    check: &definition.name,
                },
            )
            .map_err(|_| protocol())?,
        )
        .await?
        .ok_or_else(protocol)?;
        let details: Details = serde_json::from_str(&output).map_err(|_| protocol())?;
        config.push(details.definition);
    }
    run_tool_call(
        session,
        request,
        sink,
        turn,
        control::ToolCall::new(
            mock_call_id(),
            "check_definition_edit",
            Edit {
                expected_revision: catalog.revision,
                config,
            },
        )
        .map_err(|_| protocol())?,
    )
    .await?;
    Ok(())
}
