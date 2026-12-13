//! Check configuration replacement and retained history ownership.
use super::*;

/// Fail a replacement after the adapter has handed off observation.
async fn invalidate(
    provider: &impl Provider,
    session: &Session,
    socket: &mut Socket,
    reply: Value,
) -> ProviderError {
    let peer = async {
        answer_native_request(
            socket,
            "thread/backgroundTerminals/list",
            json!({"result":{"data":[]}}),
        )
        .await;
        let (stream, _) = session.listener.accept().await.unwrap();
        let mut replacement = tokio_tungstenite::accept_async(stream).await.unwrap();
        answer_native_request(
            &mut replacement,
            "initialize",
            json!({"result":{"userAgent":"codex/0.167.0"}}),
        )
        .await;
        assert_eq!(receive(&mut replacement).await["method"], "initialized");
        answer_native_request(&mut replacement, "config/read", reply).await;
        replacement
    };
    let (result, _replacement) = tokio::join!(
        provider.thread_configure(context(), &session.binding.id, configuration()),
        peer
    );
    result.expect_err("replacement must fail")
}

/// Keep native configuration text independent of observer ownership and effect classification.
#[tokio::test]
async fn provider_error_message_survives_configuration_handoff() {
    use forge_provider_api::{FailureDisposition, ProviderPhase};

    for message in [None, Some("configuration refused")] {
        let (provider, session, _events, mut socket) =
            open(forge_provider_api::SessionHistory::Durable { resume: None }).await;
        let reply = json!({"error":{"code":-32602,"message":message}});
        let (result, _) = tokio::join!(
            provider.thread_configure(context(), &session.binding.id, configuration()),
            answer_native_request(
                &mut socket,
                "thread/backgroundTerminals/list",
                reply.clone()
            )
        );
        let preflight = result.expect_err("preflight must fail");
        assert_eq!(preflight.message(), message);
        let failure = preflight.primary_failure().unwrap();
        assert_eq!(failure.operation(), ProviderOperation::ThreadConfigure);
        assert_eq!(failure.phase(), ProviderPhase::Admission);
        assert_eq!(failure.disposition(), FailureDisposition::Unchanged);

        let invalidated = invalidate(&provider, &session, &mut socket, reply).await;
        assert_eq!(invalidated.message(), message);
        let failure = invalidated.primary_failure().unwrap();
        assert_eq!(failure.operation(), ProviderOperation::ThreadConfigure);
        assert_eq!(failure.phase(), ProviderPhase::Observation);
        assert_eq!(failure.disposition(), FailureDisposition::Invalidated);
        assert!(
            provider
                .terminal_list(context(), &session.binding.id)
                .await
                .is_err()
        );
        provider.shutdown(context()).await.unwrap();
    }
}

/// Concurrent resumes under different owners cannot acquire the same retained durable history.
#[tokio::test]
async fn duplicate_resume_is_excluded_until_invalidated_history_owner_is_collected() {
    let (provider, session, _events, mut socket) =
        open(forge_provider_api::SessionHistory::Durable { resume: None }).await;
    invalidate(
        &provider,
        &session,
        &mut socket,
        json!({"error":{"code":-32602,"message":"configuration refused"}}),
    )
    .await;
    let request = |owner| SessionRequest {
        thread_id: (forge_provider_api::testing::root_thread(owner)).clone(),
        mode: forge_provider_api::SessionMode::Interactive,
        workspace: "workspace".into(),
        history: forge_provider_api::SessionHistory::Durable {
            resume: session.binding.provider_session_id.clone(),
        },
        configuration: forge_provider_api::SessionConfiguration {
            model: ModelSelection::default(),
            access: AccessPolicy::default(),
            approval: ApprovalMode::Ask,
            resources: Default::default(),
        },
        resource_lease: None,
        tools: Vec::new(),
        tool_endpoint: None,
        system_instructions: String::new(),
        trace: Arc::new(FixtureAuthority),
    };
    let (first, second) = tokio::select! {
        opened = async {tokio::join!(
        provider.thread_open(context(), request("first-owner")),
        provider.thread_open(context(), request("second-owner")))} => opened,
        connection = session.listener.accept() => panic!("duplicate resume reached the native peer: {connection:?}"),
    };
    for opened in [first, second] {
        let error = match opened {
            Ok(_) => panic!("duplicate writable history binding admitted"),
            Err(error) => error,
        };
        assert!(
            matches!(error, ProviderError::Failure { failure, .. } if failure.operation() == ProviderOperation::ThreadOpen && failure.kind() == ProviderFailureKind::ResourceConflict)
        );
    }
    provider.shutdown(context()).await.unwrap();
}
