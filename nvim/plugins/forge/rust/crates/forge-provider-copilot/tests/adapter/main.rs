//! Exercise Copilot through the public provider and native SDK frames.
#![recursion_limit = "256"]
mod catalog;
mod observability;
mod replies;
mod support;
mod test_peer;
type Result<T, E = Box<dyn std::error::Error + Send + Sync>> = std::result::Result<T, E>;
use forge_provider_api::{
    BindingId, CancelRequest, ForkSource, OpenedSession, OperationContext, ProviderError,
    ProviderEvent, ProviderEventStream, ProviderFailureKind, SessionConfiguration,
    SessionForkRequest, SessionHistory,
    provider::Provider,
    session::{ModelSelection, SessionRequest},
};
use forge_provider_copilot::{CopilotProvider, SpillDirectory};
use std::sync::{
    Arc,
    atomic::{AtomicU64, Ordering},
};
use support::{AcceptedReceipt, configuration, context, queued_request};

#[derive(serde::Deserialize)]
#[serde(rename_all = "camelCase")]
struct Fork<'a> {
    to_event_id: Option<&'a str>,
}

#[derive(serde::Deserialize)]
#[serde(rename_all = "camelCase")]
struct HistoryRead {
    agent_scope: String,
    include_ephemeral: bool,
}

#[derive(serde::Deserialize)]
#[serde(rename_all = "camelCase")]
struct TokenLimits {
    prompt_token_limit: u64,
    output_token_limit: u64,
}

/// Reject an SDK response without exposing its private payload in the diagnostic.
#[tokio::test]
async fn startup_diagnostic_copilot_sdk_rejection() {
    let root = tempfile::tempdir().unwrap();
    let message = "Unfamiliar refusal — δ\nline two";
    let (reader, writer, peer) = test_peer::streams(move |request| {
        vec![match request.method.as_str() {
            "session.create" => {
                test_peer::failure(request, -32602, message, Some("private-rpc-data"))
            }
            _ => return support::session_reply(request),
        }]
    });
    let provider = CopilotProvider::new(Vec::new(), root.path().to_owned()).unwrap();
    let request = support::session_request(root.path());
    provider
        .attach_streams(
            Some(&request.thread_id),
            reader,
            writer,
            root.path().to_owned(),
            None,
        )
        .await
        .unwrap();
    let error = provider
        .thread_open(context("rejected-open"), request)
        .await
        .err()
        .expect("session creation was refused");
    assert_eq!(error.message(), Some(message));
    assert_eq!(error.to_string().matches(message).count(), 1);
    assert!(!error.to_string().contains("private-rpc-data"));
    assert!(
        matches!(&error, ProviderError::Failure { failure, .. }
        if failure.kind() == ProviderFailureKind::Initialization),
        "{error}"
    );
    provider
        .shutdown(context("rejected-shutdown"))
        .await
        .unwrap();
    peer.collected().await;
}

/// Run one fixture turn to settlement and collect every event it published.
async fn completed_turn_events(
    provider: &CopilotProvider,
    binding: &BindingId,
    events: &mut ProviderEventStream,
    label: &str,
) -> Vec<ProviderEvent> {
    let scope = forge_provider_api::InvocationScope::new(
        forge_provider_api::testing::root_thread("lifecycle-fixture"),
        label,
    );
    let receipt = Arc::new(AcceptedReceipt {
        id: format!("{label}-input").as_str().try_into().unwrap(),
        attempt: forge_provider_api::DeliveryAttemptId::new(format!("{label}-attempt")).unwrap(),
        accepted: AtomicU64::new(0),
    });
    let request = queued_request(binding, scope, configuration(), receipt);
    provider
        .turn_start(context(&format!("{label}-submit")), binding, request)
        .await
        .unwrap();
    let mut published = Vec::new();
    loop {
        let event = events.recv().await.unwrap().expect("turn completion").event;
        if let ProviderEvent::Turn {
            event: forge_provider_api::TurnEvent::Completed(completed),
            ..
        } = &event
        {
            assert!(matches!(
                completed.result().outcome(),
                forge_provider_api::turn::TurnOutcome::Completed { .. }
            ));
            published.push(event);
            return published;
        }
        published.push(event);
    }
}

/// Attach one initial read signal to the root and query only its live binding.
#[tokio::test(start_paused = true)]
async fn todos_signal_once_and_require_a_live_binding() {
    let (provider, opened, _root, _peer) = opened_fixture(HelperBehavior::CreatedFile).await;
    let binding = opened.binding.id;
    let mut events = opened.events;
    let published = completed_turn_events(&provider, &binding, &mut events, "todos").await;
    let signals = published.iter().filter(|event| {
        matches!(
            event,
            ProviderEvent::Turn {
                event: forge_provider_api::TurnEvent::TodosChanged,
                ..
            }
        )
    });
    assert_eq!(signals.count(), 1);
    assert!(
        provider
            .get_todos(context("todos-read"), &binding)
            .await
            .unwrap()
            .is_empty()
    );
    provider
        .thread_close(context("todos-close"), &binding)
        .await
        .unwrap();
    assert!(
        provider
            .get_todos(context("todos-stale"), &binding)
            .await
            .is_err()
    );
    provider.shutdown(context("todos-shutdown")).await.unwrap();
}

/// A preview cut inside a hunk still publishes the complete native file change.
#[tokio::test(start_paused = true)]
async fn truncated_edit_reports_complete_file_change() {
    let (provider, opened, _root, _peer) =
        opened_fixture(HelperBehavior::CreatedFileWithSpill).await;
    let binding = opened.binding.id;
    let mut events = opened.events;
    let published = completed_turn_events(&provider, &binding, &mut events, "created").await;
    let changes = published.iter().find_map(|event| match event {
        ProviderEvent::Item {
            event:
                forge_provider_api::ItemEvent::Tool {
                    event: forge_provider_api::ToolItemEvent::Changes(changes),
                },
            ..
        } => Some(changes.files()),
        _ => None,
    });
    let [change] = changes.expect("publish the spill file's complete diff") else {
        panic!("expected exactly one file change");
    };
    assert_eq!(change.path, "notes/wave.txt");
    assert_eq!(
        change.kind,
        forge_provider_api::change::ProviderChangeKind::Add
    );
    assert_eq!(change.diff, "@@ -1,0 +1,1 @@\n+wave\n");
    provider
        .thread_close(context("spill-close"), &binding)
        .await
        .unwrap();
    provider.shutdown(context("spill-shutdown")).await.unwrap();
}

/// Each turn builds its own decoder, so the reported-type memory belongs to the binding.
#[tokio::test(start_paused = true)]
async fn unapplied_notification_type_warns_once_per_binding() {
    let (provider, opened, _root, _peer) = opened_fixture(HelperBehavior::CreatedFile).await;
    let binding = opened.binding.id;
    let mut events = opened.events;
    let mut warning_count = 0;
    for label in ["first", "second"] {
        warning_count += completed_turn_events(&provider, &binding, &mut events, label)
            .await
            .iter()
            .filter(|event| {
                matches!(
                    event,
                    ProviderEvent::Provider {
                        event: forge_provider_api::ProviderConnectionEvent::Warning(warning)
                    } if matches!(
                        warning.kind,
                        forge_provider_api::ProviderWarningKind::UnsupportedNativeEvent
                    )
                )
            })
            .count();
    }
    assert_eq!(warning_count, 1);
    provider
        .thread_close(context("warned-close"), &binding)
        .await
        .unwrap();
    provider.shutdown(context("warned-shutdown")).await.unwrap();
}

/// Apply a mixed model, skill, and access change to the current SDK session.
#[tokio::test]
async fn configuration_and_turn_reuse_the_startup_model_list() {
    let (provider, mut opened, _root, peer) = opened_fixture(HelperBehavior::CompleteTurn).await;
    let binding = &opened.binding.id;
    let mut configured = configuration();
    configured.model.model = Some("alternate".into());
    configured.access.write_access = forge_provider_api::access::WriteScope::Off;
    configured.access.read_access = forge_provider_api::access::DirectoryScope::Full;
    configured
        .resources
        .skill_overrides
        .insert("orchard".into(), false);
    configured.approval = forge_provider_api::approval::ApprovalMode::Ask;
    configured.resources.agent_overrides.insert(
        "surveyor".into(),
        forge_provider_api::session::AgentOverride {
            enabled: Some(false),
            ..Default::default()
        },
    );
    provider
        .thread_configure(context("set-model"), binding, configured)
        .await
        .unwrap();
    completed_turn_events(&provider, binding, &mut opened.events, "reuse-model-list").await;
    let requests = peer.requests();
    assert!(
        requests
            .iter()
            .any(|request| request.method == "session.model.switchTo")
    );
    assert!(
        !requests
            .iter()
            .any(|request| request.method == "session.resume")
    );
    let settings = requests
        .iter()
        .find(|request| request.method == "session.options.update")
        .unwrap();
    assert_eq!(
        settings.session_id(),
        opened
            .binding
            .provider_session_id
            .as_ref()
            .unwrap()
            .as_str()
    );
    let patch = settings.params::<copilot_sdk::rpc::SessionUpdateOptionsParams>();
    assert_eq!(
        patch.skills.unwrap().disabled_skills.unwrap(),
        vec!["orchard".to_owned()]
    );
    assert_eq!(
        requests
            .iter()
            .filter(|request| request.method == "models.list")
            .count(),
        1
    );
    provider.shutdown(context("shutdown")).await.unwrap();
}

/// Reset the session skill exclusion while retaining the same SDK session.
#[tokio::test]
async fn removing_a_skill_override_clears_the_native_exclusions_in_place() {
    let (provider, opened, _root, peer) = opened_fixture(HelperBehavior::CompleteTurn).await;
    let binding = &opened.binding.id;
    let mut configured = configuration();
    configured
        .resources
        .skill_overrides
        .insert("orchard".into(), false);
    provider
        .thread_configure(context("exclude"), binding, configured)
        .await
        .unwrap();
    provider
        .thread_configure(context("reset"), binding, configuration())
        .await
        .unwrap();
    let requests = peer.requests();
    let native = opened.binding.provider_session_id.as_ref().unwrap();
    let patches = requests
        .iter()
        .filter(|request| request.method == "session.options.update");
    let mut exclusions = Vec::new();
    for request in patches {
        assert_eq!(request.session_id(), native.as_str());
        let patch = request.params::<copilot_sdk::rpc::SessionUpdateOptionsParams>();
        exclusions.push(patch.skills.unwrap().disabled_skills.unwrap());
    }
    assert_eq!(exclusions, [vec!["orchard".to_owned()], Vec::new()]);
    assert!(
        !requests
            .iter()
            .any(|request| request.method == "session.resume")
    );
    provider.shutdown(context("shutdown")).await.unwrap();
}

/// Fence the binding when a later resource update in a mixed change fails.
#[tokio::test]
async fn rejected_resource_update_fences_a_partly_configured_session() {
    let (provider, opened, _root, _) =
        support::open(tempfile::tempdir().unwrap(), None, |request| {
            if request.method == "session.options.update" {
                return vec![test_peer::response(
                    request,
                    copilot_sdk::rpc::SessionUpdateOptionsResult {
                        success: false,
                        ..Default::default()
                    },
                )];
            }
            support::session_reply(request)
        })
        .await;
    let mut configured = configuration();
    configured.model.model = Some("alternate".into());
    configured
        .resources
        .skill_overrides
        .insert("orchard".into(), false);
    let binding = &opened.binding.id;
    assert!(
        provider
            .thread_configure(context("configure"), binding, configured)
            .await
            .is_err()
    );
    let error = provider
        .thread_configure(context("retry"), binding, configuration())
        .await
        .unwrap_err();
    let forge_provider_api::ProviderError::Failure { failure, .. } = error else {
        panic!("expected a fenced binding, received {error:?}");
    };
    assert_eq!(
        failure.kind(),
        forge_provider_api::ProviderFailureKind::BindingClosed
    );
    provider.shutdown(context("shutdown")).await.unwrap();
}

/// A manual compaction reports the Harness thread it compacted, publishes one lifecycle
/// under the host operation identity, and returns the CLI's refusal in the CLI's words.
///
/// The result once named the native Copilot session as its thread, so the host recorded a
/// compaction Copilot had performed as failed because its authority changed; the decoder a
/// finished turn leaves retained published the notifications a second time under the
/// native identity; and "Nothing to compact." arrived as a transport failure.
#[tokio::test(start_paused = true)]
async fn manual_compaction_reports_its_owner_once_and_the_refusal_in_the_cli_words() {
    let (provider, opened, _root, _peer) = opened_fixture(HelperBehavior::CompleteTurn).await;
    let binding = opened.binding.id;
    let mut events = opened.events;
    completed_turn_events(&provider, &binding, &mut events, "before-compaction").await;
    let owner = opened.binding.thread_id;
    let compact = |operation: &str| {
        let request = forge_provider_api::CompactionRequest {
            scope: forge_provider_api::EventScope::SessionOperation {
                thread_id: owner.clone(),
                operation_id: forge_provider_api::OperationId::new(operation).unwrap(),
            },
        };
        provider.thread_compact(context(operation), &binding, request)
    };
    let compacted = compact("first-compaction").await.unwrap().compaction;
    assert_eq!(compacted.id, "first-compaction");
    assert_eq!(compacted.thread_id, owner.as_str());
    assert_eq!(
        compacted.state,
        forge_provider_api::CompactionState::Completed
    );
    assert_eq!(compacted.result.tokens_removed, Some(25));
    assert_eq!(
        compacted
            .result
            .context_window
            .and_then(|context| context.current_tokens),
        Some(52024)
    );
    let mut observed = Vec::new();
    while let Some(envelope) = events.try_next().unwrap() {
        if let ProviderEvent::Thread {
            event: forge_provider_api::ThreadEvent::CompactionUpdated { compaction, .. },
            ..
        } = envelope.event
        {
            observed.push((compaction.id.clone(), compaction.state));
        }
    }
    assert_eq!(
        observed,
        [
            (
                "first-compaction".to_owned(),
                forge_provider_api::CompactionState::Running
            ),
            (
                "first-compaction".to_owned(),
                forge_provider_api::CompactionState::Completed
            ),
        ]
    );
    let declined = compact("second-compaction").await.unwrap().compaction;
    assert_eq!(declined.state, forge_provider_api::CompactionState::Failed);
    assert_eq!(
        declined
            .result
            .provider_explanation
            .as_ref()
            .map(forge_provider_api::SanitizedMessage::as_str),
        Some("Nothing to compact.")
    );
    provider
        .thread_close(context("compaction-close"), &binding)
        .await
        .unwrap();
    provider
        .shutdown(context("compaction-shutdown"))
        .await
        .unwrap();
}

#[derive(Clone)]
enum HelperBehavior {
    CompleteTurn,
    NullAttribution,
    UnsupportedAttribution,
    StalledTurn,
    InheritedCheckpoint,
    /// Create `notes/wave.txt` in the binding's workspace and report a notification type the
    /// adapter does not apply, then complete.
    CreatedFile,
    /// Report the same edit through a truncated preview and a saved full diff.
    CreatedFileWithSpill,
    /// Accept the sent message without starting its turn; the test publishes the start once
    /// it sets the flag. An abort before the start leaves the message queued, so the peer
    /// reports the abort and then runs the turn anyway, as Copilot does; an abort after the
    /// start ends the running turn as aborted.
    DeferredStart(Arc<std::sync::atomic::AtomicBool>),
    DequeuedSteer,
}

/// Rename the exact SDK session without sending a prompt.
#[tokio::test]
async fn thread_rename_uses_copilot_session_name() -> Result<()> {
    let (provider, opened, _root, peer) = opened_fixture(HelperBehavior::CompleteTurn).await;
    provider.thread_rename(&opened.binding.id, "Release notes");
    let request = loop {
        if let Some(request) = peer
            .requests()
            .into_iter()
            .find(|r| r.method == "session.name.set")
        {
            break request;
        }
        tokio::task::yield_now().await;
    };
    let session = opened.binding.provider_session_id.as_ref().unwrap();
    assert_eq!(request.session_id(), session.as_str());
    assert_eq!(
        request
            .params::<copilot_sdk::rpc::NameSetRequest>()
            .name,
        "Release notes"
    );
    assert!(!peer.requests().iter().any(|r| r.method == "session.send"));
    provider.shutdown(context("rename-shutdown")).await?;
    Ok(())
}

async fn inspect_context(
    behavior: HelperBehavior,
    expected_calls: &[&str],
) -> Result<forge_provider_api::context::ContextBreakdown> {
    let (provider, opened, _root, peer) = opened_fixture(behavior).await;
    let report = provider
        .context_breakdown(context("inspect-context"), &opened.binding.id)
        .await?
        .expect("context report");
    let native = opened
        .binding
        .provider_session_id
        .as_ref()
        .expect("native session");
    let requests = peer.requests();
    let mut metadata = Vec::new();
    for request in &requests {
        let method = request.method.as_str();
        assert_ne!(method, "session.send");
        if method.starts_with("session.metadata.") {
            assert_eq!(request.session_id(), native.as_str());
            metadata.push(method);
        }
    }
    assert_eq!(metadata, expected_calls);
    provider.shutdown(context("context-shutdown")).await?;
    Ok(report)
}

#[tokio::test]
async fn context_inspection_reads_copilot_attribution() -> Result<()> {
    use forge_provider_api::context::{ContextPresence, ContextSection, ContextSource};

    let report = inspect_context(
        HelperBehavior::CompleteTurn,
        &["session.metadata.getContextAttribution"],
    )
    .await?;
    assert_eq!((report.usage.used, report.usage.size), (174, 1000));
    let category = |section| {
        report
            .categories
            .iter()
            .find(|category| category.section == section)
            .unwrap()
    };
    assert_eq!(category(ContextSection::CustomInstructions).tokens, 14);
    assert_eq!(category(ContextSection::SystemTools).tokens, 9);
    let skills = category(ContextSection::Skills);
    assert_eq!(skills.entries[0].source, ContextSource::Skill);
    assert_eq!(skills.entries[0].presence, ContextPresence::Attributed);
    let server = &category(ContextSection::McpTools).entries[0];
    assert_eq!(
        server.source,
        ContextSource::McpServer {
            name: "files".into()
        }
    );
    let rollup = report
        .categories
        .iter()
        .find(|category| category.label == "Native attribution")
        .unwrap();
    assert_eq!(rollup.entries[0].label, "Tools plugin");
    assert_eq!(rollup.entries[0].entries[0].label, "Search");
    assert_eq!(rollup.entries[0].entries[0].entries[0].tokens, Some(3));
    Ok(())
}

#[tokio::test]
async fn absent_or_unsupported_attribution_uses_aggregate_context_without_inventing_entries()
-> Result<()> {
    for behavior in [
        HelperBehavior::NullAttribution,
        HelperBehavior::UnsupportedAttribution,
    ] {
        let report = inspect_context(
            behavior,
            &[
                "session.metadata.getContextAttribution",
                "session.metadata.contextInfo",
            ],
        )
        .await?;
        assert_eq!((report.usage.used, report.usage.size), (92, 800));
        assert_eq!(report.categories[0].tokens, 42);
        assert_eq!(report.categories[2].tokens, 19);
        assert_eq!(report.categories[3].tokens, 6);
        assert!(
            report
                .categories
                .iter()
                .all(|category| category.entries.is_empty())
        );
    }
    Ok(())
}

#[tokio::test]
async fn checkpoint_lookup_rejects_foreign_history_and_delegated_events() -> Result<()> {
    let (provider, opened, _root, peer) = opened_fixture(HelperBehavior::InheritedCheckpoint).await;
    let binding = &opened.binding.id;
    let history = opened
        .binding
        .provider_session_id
        .as_ref()
        .ok_or("fixture has no history")?;
    let checkpoint = forge_provider_api::CheckpointId::new("inherited-checkpoint")?;
    let foreign_history = forge_provider_api::ProviderSessionId::try_from("foreign-history")?;
    let foreign_event = forge_provider_api::CheckpointId::new("foreign-agent-checkpoint")?;
    assert!(
        !provider
            .thread_contains_checkpoint(
                context("wrong-history"),
                binding,
                &foreign_history,
                &checkpoint
            )
            .await?
    );
    assert!(
        !peer
            .requests()
            .iter()
            .any(|request| request.method == "session.eventLog.read")
    );
    assert!(
        !provider
            .thread_contains_checkpoint(context("foreign-event"), binding, history, &foreign_event)
            .await?
    );
    assert!(
        provider
            .thread_contains_checkpoint(context("checkpoint"), binding, history, &checkpoint)
            .await?
    );
    assert_eq!(
        peer.requests()
            .iter()
            .filter(|row| row.method == "session.eventLog.read")
            .count(),
        4
    );
    provider.shutdown(context("lookup-shutdown")).await?;
    Ok(())
}

fn inherited_target(root: &std::path::Path) -> forge_provider_api::ForkTarget {
    forge_provider_api::ForkTarget {
        thread_id: forge_provider_api::testing::root_thread("inherited-fork-target"),
        workspace: root.to_string_lossy().into_owned(),
        configuration: configuration(),
        system_instructions: String::new(),
    }
}

async fn attach_persisted_history(
    provider: &CopilotProvider,
    root: &std::path::Path,
) -> Result<test_peer::SdkPeer> {
    let (reader, writer, persisted_peer) = test_peer::streams(|request| {
        let reply = match request.method.as_str() {
            "status.get" => test_peer::response(request, test_peer::status()),
            "sessions.readPersistedEvents" => {
                test_peer::response(request, fork_history_page(request))
            }
            "sessions.fork" => {
                test_peer::response(request, test_peer::fork("retried-copilot-history"))
            }
            method => panic!("unexpected checkpoint retry request: {method}"),
        };
        vec![reply]
    });
    provider
        .attach_streams(None, reader, writer, root.to_owned(), None)
        .await?;
    Ok(persisted_peer)
}

/// Both attempts translate the selected native event to the same exclusive successor.
#[tokio::test]
async fn inherited_checkpoint_fork_and_retry_include_the_last_selected_event() -> Result<()> {
    let (provider, opened, root, peer) = opened_fixture(HelperBehavior::InheritedCheckpoint).await;
    let binding = &opened.binding.id;
    let history = opened
        .binding
        .provider_session_id
        .as_ref()
        .ok_or("fixture has no history")?;
    let checkpoint = forge_provider_api::CheckpointId::new("inherited-checkpoint")?;
    let target = inherited_target(root.path());
    let forked = provider
        .thread_fork(
            context("inherited-fork"),
            SessionForkRequest {
                source: ForkSource::BindingCheckpoint {
                    binding: binding.clone(),
                    provider_session_id: history.clone(),
                    checkpoint: checkpoint.clone(),
                },
                target: target.clone(),
            },
        )
        .await?;
    assert_eq!(
        forked.provider_session_id.as_str(),
        "forked-copilot-history"
    );
    let requests = peer.requests();
    assert_fork_requests(&requests, "session.eventLog.read", history.as_str(), 2);

    let persisted_peer = attach_persisted_history(&provider, root.path()).await?;
    provider
        .thread_close(context("inherited-source-close"), binding)
        .await?;

    let retry_start = persisted_peer.requests().len();
    let retry = provider
        .thread_fork(
            context("inherited-fork-retry"),
            SessionForkRequest {
                source: ForkSource::Checkpoint {
                    provider_session_id: history.clone(),
                    checkpoint,
                },
                target,
            },
        )
        .await?;
    assert_eq!(
        retry.provider_session_id.as_str(),
        "retried-copilot-history"
    );
    assert_fork_requests(
        &persisted_peer.requests()[retry_start..],
        "sessions.readPersistedEvents",
        history.as_str(),
        2,
    );
    provider
        .shutdown(context("inherited-fork-shutdown"))
        .await?;
    Ok(())
}

#[tokio::test]
async fn tip_fork_requires_a_live_binding_to_guard_the_source() -> Result<()> {
    let (provider, opened, root, peer) = opened_fixture(HelperBehavior::InheritedCheckpoint).await;
    let binding = &opened.binding.id;
    let history = opened
        .binding
        .provider_session_id
        .as_ref()
        .ok_or("fixture has no history")?;
    let persisted_peer = attach_persisted_history(&provider, root.path()).await?;
    let tip = SessionForkRequest {
        source: ForkSource::Checkpoint {
            provider_session_id: history.clone(),
            checkpoint: forge_provider_api::CheckpointId::new("later-prompt")?,
        },
        target: inherited_target(root.path()),
    };
    provider
        .thread_fork(context("guarded-tip"), tip.clone())
        .await?;
    let tip_requests = peer.requests();
    let tip_fork = tip_requests
        .iter()
        .find(|row| row.method == "sessions.fork")
        .ok_or("the ready tip was forked through the live binding")?;
    assert_eq!(tip_fork.session_id(), history.as_str());
    assert!(tip_fork.params::<Fork>().to_event_id.is_none());
    provider
        .thread_close(context("inherited-source-close"), binding)
        .await?;
    let unreserved_tip = provider.thread_fork(context("unreserved-tip"), tip).await;
    assert!(
        matches!(unreserved_tip, Err(ProviderError::Failure { failure: error, .. })
        if error.kind() == ProviderFailureKind::Rejected)
    );
    assert_eq!(
        persisted_peer
            .requests()
            .iter()
            .filter(|row| row.method == "sessions.fork")
            .count(),
        0
    );
    provider.shutdown(context("tip-shutdown")).await?;
    Ok(())
}

#[tokio::test(start_paused = true)]
async fn live_fork_copies_before_the_source_turn_completes() -> Result<()> {
    let (provider, mut opened, root, peer) = opened_fixture(HelperBehavior::StalledTurn).await;
    start_stalled_turn(&provider, &mut opened).await;
    let fork = SessionForkRequest {
        source: ForkSource::Binding(opened.binding.id.clone()),
        target: inherited_target(root.path()),
    };
    provider.thread_fork(context("fork-survey"), fork).await?;
    let requests = peer.requests();
    let copied = requests
        .iter()
        .find(|row| row.method == "sessions.fork")
        .expect("the live fork reached the native session before settlement");
    let history = opened.binding.provider_session_id.as_ref().unwrap();
    assert_eq!(copied.session_id(), history.as_str());
    assert!(copied.params::<Fork>().to_event_id.is_none());
    provider
        .terminate(context("terminate"))
        .await?;
    provider.shutdown(context("shutdown")).await?;
    Ok(())
}

fn assert_fork_requests(
    requests: &[test_peer::Request],
    read: &str,
    history: &str,
    read_count: usize,
) {
    let fork_index = requests
        .iter()
        .position(|request| request.method == "sessions.fork")
        .expect("the selected provider checkpoint was forked");
    assert_eq!(requests[fork_index].session_id(), history);
    assert_eq!(
        requests[fork_index].params::<Fork>().to_event_id,
        Some("first-excluded-event")
    );
    let history_reads: Vec<_> = requests[..fork_index]
        .iter()
        .filter(|request| request.method == read)
        .collect();
    assert_eq!(history_reads.len(), read_count);
    assert!(
        history_reads
            .iter()
            .all(|request| request.session_id() == history)
    );
}

fn fork_history_page(request: &test_peer::Request) -> copilot_sdk::rpc::EventsReadResult {
    #[derive(serde::Deserialize)]
    struct Page<'a> {
        cursor: Option<&'a str>,
    }
    replies::history(request.params::<Page>().cursor)
}

async fn start_stalled_turn(
    provider: &CopilotProvider,
    opened: &mut OpenedSession,
) -> forge_provider_api::InvocationScope {
    let binding = &opened.binding.id;
    let scope =
        forge_provider_api::InvocationScope::new(opened.binding.thread_id.clone(), "stalled-root");
    let receipt = Arc::new(AcceptedReceipt {
        id: "stalled-input".try_into().unwrap(),
        attempt: forge_provider_api::DeliveryAttemptId::new("stalled-attempt").unwrap(),
        accepted: AtomicU64::new(0),
    });
    let request = queued_request(binding, scope.clone(), configuration(), receipt);
    provider
        .turn_start(context("stalled-submit"), binding, request)
        .await
        .unwrap();
    loop {
        let event = opened.events.recv().await.unwrap().unwrap();
        if matches!(
            &event.event,
            ProviderEvent::Turn {
                event: forge_provider_api::TurnEvent::Started(_),
                ..
            }
        ) {
            break;
        }
    }
    scope
}

#[tokio::test(start_paused = true)]
async fn terminating_an_active_turn_allows_adapter_shutdown() {
    let (provider, mut opened, _root, _peer) = opened_fixture(HelperBehavior::StalledTurn).await;
    start_stalled_turn(&provider, &mut opened).await;
    provider
        .terminate(context("terminate"))
        .await
        .unwrap();
    provider.shutdown(context("shutdown")).await.unwrap();
}

/// An acknowledged abort without terminal evidence must fence the runtime rather than hang
/// collection, and closing its binding must collect the failed client so the same
/// thread opens again on a replacement client.
#[tokio::test(start_paused = true)]
async fn acknowledged_abort_without_terminal_evidence_fences_runtime() {
    let (provider, mut opened, root, _peer) = opened_fixture(HelperBehavior::StalledTurn).await;
    let scope = start_stalled_turn(&provider, &mut opened).await;
    let binding = opened.binding.id;
    let mut events = opened.events;
    let (_, cancellation) = forge_provider_api::OperationCancellation::channel();
    let operation = OperationContext::unbounded(
        forge_provider_api::OperationId::new("stalled-interrupt").unwrap(),
        cancellation,
    );
    let result = tokio::time::timeout(
        std::time::Duration::from_secs(11),
        provider.turn_interrupt(
            operation,
            &binding,
            CancelRequest {
                scope,
                input: forge_provider_api::operations::InterruptInput::Retain,
            },
        ),
    )
    .await
    .expect("acknowledged abort left native collection waiting indefinitely");
    assert!(
        result.is_err(),
        "missing terminal evidence became successful cancellation"
    );
    assert!(
        provider
            .model_list(
                context("failed-runtime"),
                forge_provider_api::QueryContext::Binding(binding.clone())
            )
            .await
            .is_err()
    );
    loop {
        match events.try_next() {
            Ok(Some(event)) => assert!(
                !matches!(
                    &event.event,
                    ProviderEvent::Turn {
                        event: forge_provider_api::TurnEvent::Completed(_),
                        ..
                    }
                ),
                "missing terminal evidence manufactured a completion"
            ),
            Err(forge_provider_api::events::EventDeliveryError::Observation(failure))
                if failure == forge_provider_api::ObservationFailure::LifecycleUnavailable =>
            {
                break;
            }
            other => panic!("missing explicit lifecycle failure: {other:?}"),
        }
    }
    // Host restart retires the owner through `thread_close` before it opens a replacement.
    let closed = provider
        .thread_close(context("stalled-close"), &binding)
        .await;
    assert!(
        closed.is_ok(),
        "closing a binding of the failed client failed: {closed:?}"
    );
    assert!(
        provider
            .terminal_list(context("retired-runtime"), &binding)
            .await
            .is_err()
    );
    // The restarted provider opens the same thread on a replacement client.
    let (reader, writer, _replacement) = test_peer::streams(|request| {
        let result = match request.method.as_str() {
            "status.get" => test_peer::response(request, test_peer::status()),
            "models.list" => test_peer::response(request, test_peer::models()),
            "mcp.discover" | "session.mcp.listConfigured" => test_peer::response(
                request,
                copilot_sdk::rpc::McpDiscoverResult::default(),
            ),
            "session.skills.list" => test_peer::response(
                request,
                copilot_sdk::rpc::SessionSkillsListResult::default(),
            ),
            "session.create" | "session.resume" => test_peer::response(
                request,
                crate::test_peer::opened(request, Some(std::env::temp_dir())),
            ),
            "session.skills.reload"
            | "session.queue.setDrainPaused"
            | "session.tasks.refresh"
            | "session.delete" => test_peer::response(request, test_peer::Empty {}),
            "session.options.update" | "session.detach" | "session.abort" => {
                test_peer::response(request, crate::test_peer::success())
            }
            "session.tasks.list" => test_peer::response(
                request,
                copilot_sdk::rpc::SessionTasksListResult::default(),
            ),
            method => panic!("unexpected replacement method: {method}"),
        };
        vec![result]
    });
    provider
        .attach_streams(
            Some(&opened.binding.thread_id),
            reader,
            writer,
            root.path().to_owned(),
            None,
        )
        .await
        .unwrap();
    let reopened = provider
        .thread_open(
            context("reopen"),
            SessionRequest {
                thread_id: forge_provider_api::testing::root_thread("lifecycle-fixture"),
                mode: forge_provider_api::SessionMode::Interactive,
                workspace: root.path().to_string_lossy().into_owned(),
                history: SessionHistory::Durable { resume: None },
                configuration: SessionConfiguration {
                    model: ModelSelection::default(),
                    access: forge_provider_api::access::AccessPolicy {
                        sandbox: false,
                        ..Default::default()
                    },
                    approval: forge_provider_api::approval::ApprovalMode::Deny,
                    resources: forge_provider_api::ResourceOverrides::default(),
                },
                resource_lease: None,
                tools: Vec::new(),
                tool_endpoint: None,
                system_instructions: String::new(),
            },
        )
        .await;
    assert!(
        reopened.is_ok(),
        "the thread did not reopen after its failed client was collected: {:?}",
        reopened.err()
    );
    provider
        .shutdown(context("stalled-shutdown"))
        .await
        .unwrap();
}

/// Build the notifications with which Copilot starts the turn of the accepted message.
fn deferred_start_frames(session: &str) -> [test_peer::Outbound; 2] {
    [
        test_peer::notification(
            session,
            "deferred-user",
            None,
            "user.message",
            crate::test_peer::message("accepted-input", Some("0")),
        ),
        test_peer::notification(
            session,
            "deferred-start",
            Some("deferred-user"),
            "assistant.turn_start",
            crate::test_peer::turn("0"),
        ),
    ]
}

/// A stop that arrives after Copilot accepted a message but before it started the message's
/// turn waits for the start, then aborts the running turn.
///
/// Copilot reports an abort sent in that moment and then runs the message anyway. The adapter
/// had settled the message as discarded by the abort, so the turn that followed had no owner:
/// the event intake rejected it as unexpected execution, the client generation failed, the
/// pending abort failed as a cancelled request, and the host restarted the provider.
#[tokio::test(start_paused = true)]
async fn stop_before_the_native_start_waits_for_the_start_then_aborts_the_turn() {
    let started = Arc::new(std::sync::atomic::AtomicBool::new(false));
    let (provider, opened, _root, peer) =
        opened_fixture(HelperBehavior::DeferredStart(started.clone())).await;
    let binding = opened.binding.id;
    let mut events = opened.events;
    let session = opened
        .binding
        .provider_session_id
        .as_ref()
        .unwrap()
        .as_str();
    let scope =
        forge_provider_api::InvocationScope::new(opened.binding.thread_id.clone(), "deferred-root");
    let receipt = Arc::new(AcceptedReceipt {
        id: "deferred-input".try_into().unwrap(),
        attempt: forge_provider_api::DeliveryAttemptId::new("deferred-attempt").unwrap(),
        accepted: AtomicU64::new(0),
    });
    let request = queued_request(&binding, scope.clone(), configuration(), receipt.clone());
    // The turn start returns only once Copilot reports the native start, so the stop runs
    // beside it, as the host's stop does.
    let starting = provider.turn_start(context("deferred-submit"), &binding, request);
    tokio::pin!(starting);
    while receipt.accepted.load(Ordering::Acquire) == 0 {
        assert!(futures_util::poll!(starting.as_mut()).is_pending());
        tokio::task::yield_now().await;
    }
    let interrupting = provider.turn_interrupt(
        context("deferred-interrupt"),
        &binding,
        CancelRequest {
            scope: scope.clone(),
            input: forge_provider_api::operations::InterruptInput::Retain,
        },
    );
    tokio::pin!(interrupting);
    let mut start_result = None;
    let mut interrupt_result = None;
    let early = tokio::time::sleep(std::time::Duration::from_millis(500));
    tokio::pin!(early);
    loop {
        tokio::select! {
            result = &mut starting, if start_result.is_none() => start_result = Some(result),
            result = &mut interrupting, if interrupt_result.is_none() => {
                interrupt_result = Some(result);
            }
            () = &mut early => break,
        }
    }
    assert!(
        !peer
            .requests()
            .iter()
            .any(|request| request.method == "session.abort"),
        "the stop aborted Copilot before it started the accepted turn: {interrupt_result:?}"
    );
    started.store(true, Ordering::Release);
    for frame in deferred_start_frames(session) {
        peer.notify(&frame).await;
    }
    while start_result.is_none() || interrupt_result.is_none() {
        tokio::select! {
            result = &mut starting, if start_result.is_none() => start_result = Some(result),
            result = &mut interrupting, if interrupt_result.is_none() => {
                interrupt_result = Some(result);
            }
        }
    }
    assert!(
        matches!(start_result, Some(Ok(_))),
        "the accepted turn did not start: {start_result:?}"
    );
    assert!(
        matches!(interrupt_result, Some(Ok(_))),
        "the stop after the native start failed: {interrupt_result:?}"
    );
    assert!(
        provider
            .model_list(
                context("deferred-models"),
                forge_provider_api::QueryContext::Binding(binding.clone())
            )
            .await
            .is_ok(),
        "the stop failed the client generation"
    );
    let mut outcome = None;
    while let Ok(Some(envelope)) = events.try_next() {
        if let ProviderEvent::Turn {
            event: forge_provider_api::TurnEvent::Completed(completed),
            ..
        } = &envelope.event
        {
            outcome = Some(completed.result().outcome());
        }
    }
    assert!(
        matches!(
            outcome,
            Some(forge_provider_api::turn::TurnOutcome::Interrupted)
        ),
        "the stopped turn did not settle as interrupted: {outcome:?}"
    );
    provider
        .thread_close(context("deferred-close"), &binding)
        .await
        .unwrap();
    provider
        .shutdown(context("deferred-shutdown"))
        .await
        .unwrap();
}

/// Confirm an immediate steer against its own attempt on the already running turn.
#[tokio::test(start_paused = true)]
async fn tracked_steer_confirms_its_own_dispatch() {
    check_steer_interrupt(HelperBehavior::DeferredStart(Arc::new(
        std::sync::atomic::AtomicBool::new(true),
    ))).await;
}

#[tokio::test(start_paused = true)]
async fn stop_waits_for_a_dequeued_steers_own_start() {
    check_steer_interrupt(HelperBehavior::DequeuedSteer).await;
}

async fn check_steer_interrupt(behavior: HelperBehavior) {
    use forge_provider_api::session::{SteeringAcceptance, SteeringDelivery, SteeringRequest};
    use forge_provider_api::submission::DispatchReporter;

    let dequeued = matches!(behavior, HelperBehavior::DequeuedSteer);
    let (provider, opened, _root, peer) = opened_fixture(behavior).await;
    let binding = opened.binding.id;
    let session = opened
        .binding
        .provider_session_id
        .as_ref()
        .unwrap()
        .as_str();
    let scope = forge_provider_api::InvocationScope::new(opened.binding.thread_id, "steer-root");
    let initial = Arc::new(AcceptedReceipt {
        id: "initial".try_into().unwrap(),
        attempt: forge_provider_api::DeliveryAttemptId::new("initial-attempt").unwrap(),
        accepted: AtomicU64::new(0),
    });
    let request = queued_request(&binding, scope.clone(), configuration(), initial.clone());
    let starting = provider.turn_start(context("start"), &binding, request);
    tokio::pin!(starting);
    while initial.accepted.load(Ordering::Acquire) == 0 {
        assert!(futures_util::poll!(starting.as_mut()).is_pending());
        tokio::task::yield_now().await;
    }
    for frame in deferred_start_frames(session) {
        peer.notify(&frame).await;
    }
    starting.await.unwrap();

    let receipt = Arc::new(AcceptedReceipt {
        id: "steer".try_into().unwrap(),
        attempt: forge_provider_api::DeliveryAttemptId::new("steer-attempt").unwrap(),
        accepted: AtomicU64::new(0),
    });
    let (dispatch, observer) = DispatchReporter::channel(
        binding.clone(),
        scope.clone(),
        receipt.id.clone(),
        receipt.attempt.clone(),
    );
    let request = SteeringRequest {
        scope: scope.clone(),
        delivery: SteeringDelivery::Tracked {
            receipt: receipt.clone(),
        },
        dispatch: Some(dispatch),
        input: forge_provider_api::forge::TurnInput::user(forge_provider_api::PromptInput::Text(
            "change direction".into(),
        )),
        attachments: Arc::from([]),
    };
    let accepted = provider
        .turn_steer(context("steer"), &binding, request)
        .await
        .unwrap();
    assert_eq!(
        accepted,
        SteeringAcceptance::Tracked {
            submission_id: receipt.id.clone()
        }
    );
    assert_eq!(receipt.accepted.load(Ordering::Acquire), 1);
    let confirmation = observer.current().unwrap().expect("steer dispatch");
    assert_eq!(confirmation.attempt_id(), &receipt.attempt);
    assert_eq!(confirmation.scope(), &scope);
    let requests = peer.requests();
    let mut sends = requests
        .iter()
        .filter(|request| request.method == "session.send");
    let steer = sends
        .nth(1)
        .unwrap()
        .params::<copilot_sdk::rpc::SendRequest>();
    assert_eq!(steer.prompt, "change direction");
    assert_eq!(
        steer.mode,
        Some(copilot_sdk::rpc::SendMode::Immediate)
    );
    assert!(sends.next().is_none());
    let interrupt = provider.turn_interrupt(
            context("stop"),
            &binding,
            CancelRequest {
                scope,
                input: forge_provider_api::operations::InterruptInput::Retain,
            },
        );
    tokio::pin!(interrupt);
    if dequeued {
        while !peer.requests().iter().any(|r| r.method == "session.queue.withdrawMessage") {
            assert!(futures_util::poll!(interrupt.as_mut()).is_pending());
            tokio::task::yield_now().await;
        }
        tokio::select! {
            result = &mut interrupt => panic!("Stop settled before the steer started: {result:?}"),
            () = tokio::time::sleep(std::time::Duration::from_millis(100)) => {}
        }
        assert!(!peer.requests().iter().any(|r| r.method == "session.abort"));
        peer.notify(&test_peer::notification(session, "steer-start", Some("steer-user"),
            "assistant.turn_start", crate::test_peer::turn("1"))).await;
    }
    interrupt.await.unwrap();
    let requests = peer.requests();
    let withdrawal = requests.iter().position(|request| request.method == "session.queue.withdrawMessage")
        .expect("Stop must withdraw an acknowledged but unconsumed steer");
    let target = requests[withdrawal].params::<copilot_sdk::rpc::QueueWithdrawMessageRequest>();
    assert_eq!(target.message_id, "accepted-steer");
    assert_eq!(target.expected_prompt, steer.prompt);
    assert!(withdrawal < requests.iter().position(|request| request.method == "session.abort").unwrap());
    provider
        .thread_close(context("close"), &binding)
        .await
        .unwrap();
    provider.shutdown(context("shutdown")).await.unwrap();
}

/// Remove an accepted queued message without waiting for a native start or abort event.
#[tokio::test(start_paused = true)]
async fn restoring_stop_withdraws_accepted_queued_input() {
    let (provider, opened, _root, peer) = opened_fixture(HelperBehavior::DeferredStart(Arc::new(
        std::sync::atomic::AtomicBool::new(false),
    )))
    .await;
    let binding = opened.binding.id;
    let scope =
        forge_provider_api::InvocationScope::new(opened.binding.thread_id.clone(), "withdraw-root");
    let receipt = Arc::new(AcceptedReceipt {
        id: "withdraw-input".try_into().unwrap(),
        attempt: forge_provider_api::DeliveryAttemptId::new("withdraw-attempt").unwrap(),
        accepted: AtomicU64::new(0),
    });
    let request = queued_request(&binding, scope.clone(), configuration(), receipt.clone());
    let starting = provider.turn_start(context("withdraw-submit"), &binding, request);
    tokio::pin!(starting);
    while receipt.accepted.load(Ordering::Acquire) == 0 {
        let _ = futures_util::poll!(starting.as_mut());
        tokio::task::yield_now().await;
    }
    let stopped = provider
        .turn_interrupt(
            context("withdraw-stop"),
            &binding,
            CancelRequest {
                scope,
                input: forge_provider_api::operations::InterruptInput::WithdrawUnanswered,
            },
        )
        .await
        .unwrap();
    assert_eq!(stopped.withdrawn.unwrap().submission_id(), &receipt.id);
    let requests = peer.requests();
    let withdrawn = requests
        .iter()
        .find(|request| request.method == "session.queue.withdrawMessage")
        .unwrap();
    let sent = requests
        .iter()
        .find(|request| request.method == "session.send")
        .unwrap();
    let withdrawn = withdrawn.params::<copilot_sdk::rpc::QueueWithdrawMessageRequest>();
    assert_eq!(withdrawn.message_id, "accepted-input");
    assert_eq!(
        withdrawn.expected_prompt,
        sent.params::<copilot_sdk::rpc::SendRequest>().prompt
    );
    assert!(
        !requests
            .iter()
            .any(|request| request.method == "session.abort")
    );
    provider
        .thread_close(context("withdraw-close"), &binding)
        .await
        .unwrap();
    provider
        .shutdown(context("withdraw-shutdown"))
        .await
        .unwrap();
}

async fn opened_fixture(
    helper_behavior: HelperBehavior,
) -> (
    CopilotProvider,
    OpenedSession,
    tempfile::TempDir,
    test_peer::SdkPeer,
) {
    let root = tempfile::tempdir().unwrap();
    let created_file = root
        .path()
        .join("notes/wave.txt")
        .to_string_lossy()
        .replace('\\', "/");
    let mut send_count = 0_usize;
    let mut compaction_count = 0_usize;

    let spill_directory = matches!(helper_behavior, HelperBehavior::CreatedFileWithSpill)
        .then(|| SpillDirectory::new().unwrap());
    let spill_path = spill_directory.as_ref().map(|directory| {
        directory
            .path()
            .join("1796081576645-copilot-tool-output-1495a57056aa48fdb64052c7fd79f082.txt")
    });

    support::open(root,spill_directory,move |request| {
        let result = match request.method.as_str() {
            "session.metadata.getContextAttribution" => match &helper_behavior {
                HelperBehavior::NullAttribution => {
#[derive(serde::Serialize)]
#[serde(rename_all = "camelCase")]
struct Attribution { context_attribution: Option<()> }
test_peer::response(request, Attribution { context_attribution: None })
},
                HelperBehavior::UnsupportedAttribution => {
                    return vec![test_peer::failure(request,-32601,"Method not found",None)];
                }
                _ => test_peer::response(request, replies::attribution()),
            },
            "session.metadata.contextInfo" => {
                assert_eq!(request.params::<TokenLimits>().prompt_token_limit, 0);
                assert_eq!(request.params::<TokenLimits>().output_token_limit, 0);
                test_peer::response(request, replies::context_info())
            }
            "session.queue.withdrawMessage"
                if matches!(helper_behavior, HelperBehavior::DequeuedSteer) =>
            {
                #[derive(serde::Serialize)]
                #[serde(rename_all = "camelCase")]
                struct UserMessage<'a> { message_id: &'a str, turn_id: &'a str, content: &'a str }
                let session = request.session_id();
                return vec![
                    test_peer::notification(session, "first-end", Some("deferred-start"),
                        "assistant.turn_end", crate::test_peer::turn("0")),
                    test_peer::notification(session, "steer-user", Some("first-end"),
                        "user.message", UserMessage { message_id: "accepted-steer", turn_id: "1", content: "change direction" }),
                    test_peer::response(request, copilot_sdk::rpc::QueueWithdrawMessageResult {
                        removed: false, interrupted: false,
                    }),
                ];
            }
            "session.queue.withdrawMessage"
                if matches!(helper_behavior, HelperBehavior::DeferredStart(_)) =>
            {
                test_peer::response(request, copilot_sdk::rpc::QueueWithdrawMessageResult {removed:true,interrupted:false})
            }
            "session.send" if matches!(helper_behavior, HelperBehavior::DeferredStart(_) | HelperBehavior::DequeuedSteer) => {
                send_count += 1;
                let id = if send_count == 1 { "accepted-input" } else { "accepted-steer" };
                test_peer::response(request, crate::test_peer::message(id, None))
            }
            "session.send"
                if matches!(
                    helper_behavior,
                    HelperBehavior::CreatedFile | HelperBehavior::CreatedFileWithSpill
                ) =>
            {
                send_count += 1;
                let id = |name: &str| format!("{name}-{send_count}");
                // Copilot reports a created file with absolute paths and one added row per
                // newline-separated segment of its content.
                let diff = format!(
                    "\ndiff --git a/{created_file} b/{created_file}\ncreate file mode 100644\nindex 0000000..0000000\n--- a/dev/null\n+++ b/{created_file}\n@@ -1,0 +1,2 @@\n+wave\n+\n\n"
                );
                let diff = if let Some(filename) = &spill_path {
                    std::fs::write(filename, &diff).unwrap();
                    let (preview, _) = diff.split_once("+wave").unwrap();
                    format!(
                        "{preview}+wa\n\n[Truncated — full output (0.3 KB) temporarily saved to {}]",
                        filename.display()
                    )
                } else {
                    diff
                };
                return vec![
                    test_peer::response(
                        request,
                        crate::test_peer::message(&id("input"), None),
                    ),
                    test_peer::notification(request.session_id(), &id("user"), None,
                        "user.message",
                        crate::test_peer::message(&id("input"), Some("0")),
                    ),
                    test_peer::notification(request.session_id(), &id("start"), Some(&id("user")),
                        "assistant.turn_start",
                        crate::test_peer::turn("0"),
                    ),
                    test_peer::notification(request.session_id(), &id("warning"), Some(&id("start")),
                        "session.warning",
                        {
#[derive(serde::Serialize)]
#[serde(rename_all = "camelCase")]
struct Warning<'a> { warning_type: &'a str, message: &'a str }
Warning { warning_type: "fixture", message: "fixture warning" }
},
                    ),
                    test_peer::notification(request.session_id(), &id("unmapped"), Some(&id("warning")),
                        "fixture.unmapped", test_peer::Empty {},
                    ),
                    test_peer::notification(request.session_id(), &id("tool-start"), Some(&id("unmapped")),
                        "tool.execution_start",
                        {
#[derive(serde::Serialize)]
#[serde(rename_all = "camelCase")]
struct ToolStart<'a> { tool_call_id: String, tool_name: &'a str, arguments: &'a str }
ToolStart { tool_call_id: id("create"), tool_name: "apply_patch", arguments: "*** Begin Patch\n*** Add File: notes/wave.txt\n+wave\n*** End Patch\n" }
},
                    ),
                    test_peer::notification(request.session_id(), &id("tool-complete"), Some(&id("tool-start")),
                        "tool.execution_complete",
                        {
#[derive(serde::Serialize)]
#[serde(rename_all = "camelCase")]
struct Output<'a> { content: &'a str, detailed_content: String }
#[derive(serde::Serialize)]
#[serde(rename_all = "camelCase")]
struct ToolCompleted<'a> { tool_call_id: String, success: bool, result: Output<'a> }
ToolCompleted { tool_call_id: id("create"), success: true, result: Output { content: "Added 1 file(s): notes/wave.txt", detailed_content: diff } }
},
                    ),
                    test_peer::notification(request.session_id(), &id("answer"), Some(&id("tool-complete")),
                        "assistant.message",
                        test_peer::answer(&id("answer"),"Created the file"),
                    ),
                    test_peer::notification(request.session_id(), &id("end"), Some(&id("answer")),
                        "assistant.turn_end",
                        crate::test_peer::turn("0"),
                    ),
                    test_peer::notification(request.session_id(), &id("idle"), Some(&id("end")), "session.idle", test_peer::Empty {}),
                ];
            }
            "session.send" if matches!(helper_behavior, HelperBehavior::StalledTurn) => {
                let mut frames = vec![
                    test_peer::response(
                        request,
                        crate::test_peer::message("accepted-input", None),
                    ),
                    test_peer::notification(request.session_id(), "accepted-user", None,
                        "user.message",
                        crate::test_peer::message("accepted-input", Some("0")),
                    ),
                ];
                    frames.push(test_peer::notification(request.session_id(), "native-start", Some("accepted-user"),
                        "assistant.turn_start",
                        crate::test_peer::turn("0"),
                    ));
                return frames;
            }
            "session.eventLog.read"
                if matches!(helper_behavior, HelperBehavior::InheritedCheckpoint) =>
            {
                assert_eq!(request.params::<HistoryRead>().agent_scope, "all");
                assert!(!request.params::<HistoryRead>().include_ephemeral);
                test_peer::response(request, fork_history_page(request))
            }
            "sessions.fork"
                if matches!(helper_behavior, HelperBehavior::InheritedCheckpoint | HelperBehavior::StalledTurn) =>
            {
                test_peer::response(request, test_peer::fork("forked-copilot-history"))
            }
            // The first manual compaction succeeds with the CLI's notifications; the CLI
            // declines the second because nothing new remains to compact.
            "session.history.compact" => {
                compaction_count += 1;
                if compaction_count > 1 {
                    return vec![test_peer::failure(request,-32603,"Request session.history.compact failed with message: Nothing to compact.",None)];
                }
                return vec![
                    test_peer::notification(request.session_id(), "compaction-start", Some("native-idle"),
                        "session.compaction_start",
                        test_peer::compaction_start(),
                    ),
                    test_peer::notification(request.session_id(), "compaction-complete", Some("compaction-start"),
                        "session.compaction_complete",
                        test_peer::compaction_complete(),
                    ),
                    test_peer::response(
                        request,
                        replies::compaction(),
                    ),
                ];
            }
            "session.abort" => {
                if matches!(helper_behavior, HelperBehavior::DequeuedSteer) {
                    #[derive(serde::Serialize)]
                    struct Idle { aborted: bool }
                    let session = request.session_id();
                    return vec![
                        test_peer::notification(session, "steer-abort", Some("steer-start"), "abort", test_peer::Empty {}),
                        test_peer::notification(session, "steer-end", Some("steer-abort"), "assistant.turn_end", crate::test_peer::turn("1")),
                        test_peer::notification(session, "steer-idle", Some("steer-end"), "assistant.idle", Idle { aborted: true }),
                        test_peer::response(request, crate::test_peer::success()),
                    ];
                }
                if let HelperBehavior::DeferredStart(started) = &helper_behavior {
                    let session = request.session_id();
                    let response =
                        test_peer::response(request, crate::test_peer::success());
                    if !started.load(Ordering::Acquire) {
                        let mut frames = vec![
                            test_peer::notification(
                                session,
                                "deferred-abort",
                                None,
                                "abort",
                                {
#[derive(serde::Serialize)]
#[serde(rename_all = "camelCase")]
struct Abort<'a> { reason: &'a str }
Abort { reason: "user initiated" }
},
                            ),
                            response,
                        ];
                        frames.extend(deferred_start_frames(session));
                        return frames;
                    }
                    return vec![
                        test_peer::notification(
                            session,
                            "deferred-abort",
                            Some("deferred-start"),
                            "abort",
                            {
#[derive(serde::Serialize)]
#[serde(rename_all = "camelCase")]
struct Abort<'a> { reason: &'a str }
Abort { reason: "user initiated" }
},
                        ),
                        test_peer::notification(
                            session,
                            "deferred-end",
                            Some("deferred-abort"),
                            "assistant.turn_end",
                            crate::test_peer::turn("0"),
                        ),
                        test_peer::notification(
                            session,
                            "deferred-idle",
                            Some("deferred-end"),
                            "assistant.idle",
                            {
#[derive(serde::Serialize)]
#[serde(rename_all = "camelCase")]
struct Idle { aborted: bool }
Idle { aborted: true }
},
                        ),
                        response,
                    ];
                }

test_peer::response(request, crate::test_peer::success())
}
_ => return support::session_reply(request),
};
vec![result]
}).await
}
#[tokio::test]
async fn closing_a_binding_preserves_the_sibling_client_until_instance_termination() {
    let root = tempfile::tempdir().unwrap();
    let provider = CopilotProvider::new(Vec::new(), root.path().to_owned()).unwrap();
    let mut opened = Vec::new();
    let mut peers = Vec::new();
    for name in ["stopped", "sibling", "survey"] {
        let (reader, writer, peer) = test_peer::streams(|request| {
            let result = match request.method.as_str() {
                "status.get" => test_peer::response(request, test_peer::status()),
                "models.list" => test_peer::response(request, test_peer::models()),
                "mcp.discover" | "session.mcp.listConfigured" => test_peer::response(
                    request,
                    copilot_sdk::rpc::McpDiscoverResult::default(),
                ),
                "session.skills.list" => test_peer::response(
                    request,
                    copilot_sdk::rpc::SessionSkillsListResult::default(),
                ),
                "session.create" => test_peer::response(
                    request,
                    crate::test_peer::opened(request, Some(std::env::temp_dir())),
                ),
                "session.tasks.list" => test_peer::response(
                    request,
                    copilot_sdk::rpc::SessionTasksListResult::default(),
                ),
                "session.skills.reload"
                | "session.queue.setDrainPaused"
                | "session.tasks.refresh" => test_peer::response(request, test_peer::Empty {}),
                "session.detach" | "session.options.update" => {
                    test_peer::response(request, crate::test_peer::success())
                }
                method => panic!("unexpected binding request: {method}"),
            };
            vec![result]
        });
        peers.push(peer);
        let thread_id = forge_provider_api::testing::root_thread(name);
        provider
            .attach_streams(
                Some(&thread_id),
                reader,
                writer,
                root.path().to_owned(),
                None,
            )
            .await
            .unwrap();
        let binding = provider
            .thread_open(
                context(name),
                SessionRequest {
                    thread_id,
                    mode: forge_provider_api::SessionMode::Interactive,
                    workspace: root.path().to_string_lossy().into_owned(),
                    history: SessionHistory::Durable { resume: None },
                    configuration: SessionConfiguration {
                        model: ModelSelection::default(),
                        access: forge_provider_api::access::AccessPolicy {
                            sandbox: false,
                            ..Default::default()
                        },
                        approval: forge_provider_api::approval::ApprovalMode::Deny,
                        resources: Default::default(),
                    },
                    resource_lease: None,
                    tools: Vec::new(),
                    tool_endpoint: None,
                    system_instructions: String::new(),
                },
            )
            .await
            .unwrap();
        opened.push(binding);
    }
    let [stopped, siblings @ ..] = opened.as_slice() else {
        unreachable!("fixture opens three bindings");
    };
    provider
        .thread_close(context("stop-first"), &stopped.binding.id)
        .await
        .unwrap();
    assert!(
        provider
            .terminal_list(context("stopped-terminals"), &stopped.binding.id)
            .await
            .is_err()
    );
    for (index, sibling) in siblings.iter().enumerate() {
        let terminals = provider
            .terminal_list(context(&format!("sibling-{index}")), &sibling.binding.id)
            .await
            .unwrap();
        assert!(terminals.complete);
    }
    provider.terminate(context("terminate")).await.unwrap();
    for (index, sibling) in siblings.iter().enumerate() {
        assert!(
            provider
                .terminal_list(
                    context(&format!("after-terminate-{index}")),
                    &sibling.binding.id
                )
                .await
                .is_err()
        );
    }
    drop(peers);
}
