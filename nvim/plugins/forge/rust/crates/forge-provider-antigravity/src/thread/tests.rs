use super::*;
use crate::models::family_catalog;
use crate::support::peer::{Empty, Message, Request, reply};

/// Attribute an incompatible handshake to the requested operation and explain the remedy.
#[test]
fn initialization_reports_missing_http_mcp_for_model_discovery() {
    let requirement = runtime_requirement(ProviderKind::Antigravity, &["agy".into()]);
    let operation = ProviderOperation::ModelList;
    let mut initialized = Handshake::default();
    initialized.agent_info.version = Some("1.5.13".into());
    initialized.protocol_version = 1;
    initialized.agent_capabilities.session_capabilities.resume = Some(wire::Capability {});
    initialized.agent_capabilities.session_capabilities.close = Some(wire::Capability {});
    let error = validate_initialization(&requirement, operation, &initialized).unwrap_err();
    assert!(matches!(error, ProviderError::Failure { failure, .. }
        if failure.operation() == operation && failure.kind() == ProviderErrorKind::Protocol));
    assert!(
        error
            .message()
            .unwrap()
            .contains("agy acp --process-per-session")
    );

    initialized.agent_capabilities.mcp_capabilities.http = true;
    validate_initialization(&requirement, operation, &initialized).unwrap();
}

/// Reject an empty or stale `set_config_option` result before applying effort or mode.
#[tokio::test]
async fn configuration_rejects_unconfirmed_model_response() {
    for response in [None, Some(configuration_options("neon", "high"))] {
        let directory = tempfile::tempdir().unwrap();
        let peer = crate::support::InMemoryPeer::register(
            directory.path(),
            Box::new(move || {
                let response = response.clone();
                Box::new(move |request| {
                    if request.method == "session/set_config_option" {
                        vec![match &response {
                            Some(result) => reply(&request.id, result),
                            None => reply(&request.id, Empty {}),
                        }]
                    } else {
                        configuration_fixture_reply(request)
                    }
                })
            }),
        );
        let thread = configuration_fixture(&peer, directory.path()).await;
        assert!(
            thread
                .configure(Some("flash"), Some("high"), ExecutionMode::Default, None)
                .await
                .is_err()
        );
        assert_eq!(
            current_model_id(&thread.state.catalog().await),
            Some("neon")
        );
        let requests = peer.requests();
        assert_eq!(
            requests
                .iter()
                .filter(|request| request.method == "session/set_config_option")
                .count(),
            1
        );
        assert!(
            requests
                .iter()
                .all(|request| request.method != "session/set_mode")
        );
        thread.transport.shutdown().await.unwrap();
    }
}

/// Confirm an effort change against the control the new model advertised in its reply.
#[tokio::test]
async fn configuration_checks_replacement_effort_response() {
    for (reported_effort, confirmed) in [("high", true), ("low", false)] {
        let directory = tempfile::tempdir().unwrap();
        let peer = crate::support::InMemoryPeer::register(
            directory.path(),
            Box::new(move || {
                Box::new(move |request| {
                    if request.method != "session/set_config_option" {
                        return configuration_fixture_reply(request);
                    }
                    let params = &request.params;
                    let effort = match params.config_id.as_str() {
                        "model" => {
                            assert_eq!(params.value, "flash");
                            "low"
                        }
                        "replacement-effort" => {
                            assert_eq!(params.value, "high");
                            reported_effort
                        }
                        _ => panic!("stale effort control used after switching models"),
                    };
                    let mut selection = configuration_options("flash", effort);
                    selection.config_options[1].id = "replacement-effort";
                    vec![reply(&request.id, selection)]
                })
            }),
        );
        let thread = configuration_fixture(&peer, directory.path()).await;
        let result = thread
            .configure(Some("flash"), Some("high"), ExecutionMode::Default, None)
            .await;
        assert_eq!(result.is_ok(), confirmed);
        let catalog = thread.state.catalog().await;
        assert_eq!(
            effort_option(&catalog).unwrap().current_value.as_deref(),
            Some(reported_effort)
        );
        let requests = peer.requests();
        assert_eq!(
            requests
                .iter()
                .any(|request| request.method == "session/set_mode"),
            confirmed
        );
        thread.transport.shutdown().await.unwrap();
    }
}

/// Hold the first setter on the wire and prove stop fences the next setter after collection.
#[tokio::test]
async fn configuration_stop_collects_model_without_publishing_followup_setters() {
    let directory = tempfile::tempdir().unwrap();
    let model_published = Arc::new(tokio::sync::Notify::new());
    let published = Arc::clone(&model_published);
    let peer = crate::support::InMemoryPeer::register(
        directory.path(),
        Box::new(move || {
            let published = Arc::clone(&published);
            let mut model_request = None;
            Box::new(move |request| match request.method.as_str() {
                "session/set_config_option" if request.params.config_id == "model" => {
                    model_request = Some(request.id.clone());
                    published.notify_one();
                    Vec::new()
                }
                "fixture/release" => vec![
                    reply(
                        &model_request.take().unwrap(),
                        configuration_options("flash", "low"),
                    ),
                    reply(&request.id, Empty {}),
                ],
                "session/set_config_option" => {
                    vec![reply(&request.id, configuration_options("flash", "high"))]
                }
                _ => configuration_fixture_reply(request),
            })
        }),
    );
    let thread = configuration_fixture(&peer, directory.path()).await;
    let cancellation = PromptCancellation::default();
    let configuration = thread.configure(
        Some("flash"),
        Some("high"),
        ExecutionMode::Default,
        Some(&cancellation),
    );
    tokio::pin!(configuration);
    tokio::select! {
        _ = model_published.notified() => {},
        _ = &mut configuration => panic!("held model setter completed before release"),
    }
    cancellation.stop();
    assert!(futures_util::poll!(&mut configuration).is_pending());
    thread
        .transport
        .request("fixture/release", Empty {})
        .await
        .unwrap();
    assert!(matches!(
        configuration.await.unwrap(),
        ConfigurationOutcome::ModelOnly
    ));
    assert_eq!(
        current_model_id(&thread.state.catalog().await),
        Some("flash")
    );
    let requests = peer.requests();
    assert_eq!(
        requests
            .iter()
            .filter(|request| request.method == "session/set_config_option")
            .count(),
        1
    );
    assert!(
        requests
            .iter()
            .all(|request| request.method != "session/set_mode")
    );
    thread.transport.shutdown().await.unwrap();
}

/// Open ordinary ACP thread state through the deterministic native-wire fixture.
async fn configuration_fixture(
    peer: &crate::support::InMemoryPeer,
    directory: &std::path::Path,
) -> AcpThread {
    let command = [peer.program()];
    let workspace = directory.to_str().unwrap();
    let kind = ProviderKind::Antigravity;
    AcpThread::open(
        AcpLaunch {
            connector: Some(&peer.connector()),
            process_owner: None,
            command: &command,
            environment: &Default::default(),
            workspace,
            profile: None,
        },
        Arc::new(AcpCallbacks::new_native(kind, workspace.to_owned())),
        ThreadOptions {
            kind,
            resume_session: None,
            control_endpoint: None,
            mcp_servers: Vec::new(),
            native_servers: Vec::new(),
            system_instructions: String::new(),
        },
        &Default::default(),
    )
    .await
    .unwrap()
}

#[derive(Clone, serde::Serialize)]
#[serde(rename_all = "camelCase")]
struct Configuration<'a> {
    config_options: [Selector<'a>; 2],
}

#[derive(Clone, serde::Serialize)]
#[serde(rename_all = "camelCase")]
struct Selector<'a> {
    id: &'static str,
    category: &'static str,
    r#type: &'static str,
    name: &'static str,
    current_value: &'a str,
    options: [Selection; 2],
}

#[derive(Clone, serde::Serialize)]
struct Selection {
    value: &'static str,
    name: &'static str,
}

/// Supply the model and effort selectors advertised by the fixture peer.
fn configuration_options<'a>(family: &'a str, effort: &'a str) -> Configuration<'a> {
    Configuration {
        config_options: [
            Selector {
                id: "model",
                category: "model",
                r#type: "select",
                name: "Model",
                current_value: family,
                options: [
                    Selection {
                        value: "neon",
                        name: "Neon",
                    },
                    Selection {
                        value: "flash",
                        name: "Flash",
                    },
                ],
            },
            Selector {
                id: "thought_level",
                category: "thought_level",
                r#type: "select",
                name: "Thinking",
                current_value: effort,
                options: [
                    Selection {
                        value: "low",
                        name: "Low",
                    },
                    Selection {
                        value: "high",
                        name: "High",
                    },
                ],
            },
        ],
    }
}

/// Reply to setup and legacy mode requests for the configuration fixture.
fn configuration_fixture_reply(request: &Request) -> Vec<Message> {
    #[derive(serde::Serialize)]
    #[serde(rename_all = "camelCase")]
    struct Session {
        session_id: &'static str,
        modes: Modes,
        #[serde(flatten)]
        configuration: Configuration<'static>,
    }
    #[derive(serde::Serialize)]
    #[serde(rename_all = "camelCase")]
    struct Modes {
        available_modes: [Mode; 1],
    }
    #[derive(serde::Serialize)]
    struct Mode {
        id: &'static str,
    }
    vec![match request.method.as_str() {
        "initialize" => reply(&request.id, crate::support::handshake("default")),
        "session/new" => reply(
            &request.id,
            Session {
                session_id: "configuration-fixture",
                modes: Modes {
                    available_modes: [Mode { id: "default" }],
                },
                configuration: configuration_options("neon", "high"),
            },
        ),
        "session/set_mode" => reply(&request.id, Empty {}),
        _ => panic!("unexpected fixture request: {request:?}"),
    }]
}

/// Keep generic RPC errors distinct from the reported failure to read the requested history.
#[test]
fn resume_explains_only_the_reported_history_read_failure() {
    let remote_error = |message: &str| AcpConnectionError::Remote {
        method: "session/resume".into(),
        failure: Some(crate::transport::AcpRemoteFailure::Protocol),
        source: Box::new(agent_client_protocol::Error::new(-32603, message)),
    };
    let error = resume_failure(
        remote_error("Failed to read session history-id; retry, or load it with session/load"),
        "history-id",
    );
    let OpenError::Provider(error) = error else {
        panic!("resume failure lost its provider classification");
    };
    assert_eq!(
        error.primary_failure().unwrap().kind(),
        ProviderErrorKind::Initialization
    );
    assert_eq!(
        error.message(),
        Some(
            "Failed to read session history-id; retry, or load it with session/load\nAntigravity could not read the saved conversation."
        )
    );

    for message in [
        "Internal error",
        "Failed to read session other-id; retry, or load it with session/load",
    ] {
        let error = resume_failure(remote_error(message), "history-id");
        assert!(matches!(error, OpenError::Connection(_)));
    }
}

/// Bundled ACP keeps its opening model snapshot after configuration changes.
/// Publish one row per model family and expose its reasoning choices separately.
#[test]
fn bundled_catalog_keeps_reasoning_scoped_to_each_family() {
    let mut catalog = family_catalog(
        &[
            "gemini-4-neon-high",
            "gemini-4-neon-xhigh",
            "gemini-4-neon-low",
            "gemini-3.8-flash-high",
            "gemini-3.8-flash-low",
            "orchestrator",
            "orchestrator-neon",
            "retired-high",
        ],
        &[
            "gemini-4-neon",
            "gemini-3.8-flash",
            "orchestrator",
            "orchestrator-neon",
            "new-family",
        ],
        &["low", "high", "xhigh"],
    );
    catalog.config_options[1].current_value = Some("high".into());

    let models = decode_model_catalog(&catalog, false);
    assert_eq!(
        models
            .iter()
            .map(|model| model.id.as_str())
            .collect::<Vec<_>>(),
        [
            "gemini-4-neon",
            "gemini-3.8-flash",
            "orchestrator",
            "orchestrator-neon",
            "new-family"
        ]
    );
    assert!(models[0].is_default);
    assert_eq!(models[0].reasoning, ["low", "high", "xhigh"]);
    assert_eq!(models[0].default_reasoning.as_deref(), Some("high"));
    assert_eq!(models[1].reasoning, ["low", "high"]);
    assert_eq!(models[1].default_reasoning, None);
    assert!(models[2].reasoning.is_empty());

    catalog.config_options[0].current_value = Some("orchestrator".into());
    catalog.config_options.pop();
    let models = decode_model_catalog(&catalog, false);
    assert_eq!(current_model_id(&catalog), Some("orchestrator"));
    let fixed = models
        .iter()
        .find(|model| model.id == "orchestrator")
        .unwrap();
    assert!(fixed.reasoning.is_empty());
    assert!(supports_effort(&catalog));
    let neon = models
        .iter()
        .find(|model| model.id == "gemini-4-neon")
        .unwrap();
    assert_eq!(neon.reasoning, ["low", "high", "xhigh"]);
}
