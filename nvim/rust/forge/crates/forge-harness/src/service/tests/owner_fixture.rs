use super::super::{SessionController, SessionFixture};
use super::bootstrap::{initialize, service};
use crate::protocol::input::{ApplyInput, InputIntent};
use anyhow::{Context, Result};
use forge_protocol::message::Request;
use forge_protocol::outbound::MessageSender;
use std::sync::Arc;

/// Keep real owner admission and held generic provider work under deterministic test control.
pub(super) struct OwnerTransitionFixture {
    pub(super) service: SessionFixture,
    pub(super) controller: Arc<SessionController>,
    pub(super) session: String,
    /// Holds the root execution owner so the held invocation stays admitted.
    _engine: Arc<crate::provider::session_execution::SessionExecution>,
    pub(super) sink: MessageSender,
    pub(super) reader: tokio::task::JoinHandle<Result<()>>,
    // Declared last: fields drop in order, and Windows cannot delete files still open.
    _root: tempfile::TempDir,
}

/// Hold a running root turn while admission and document requests overlap.
pub(super) async fn owner_transition_fixture() -> Result<OwnerTransitionFixture> {
    use crate::provider::mock_response::MockResponseCommand;
    let root = tempfile::tempdir()?;
    crate::checks::configure_fixture(root.path());
    let service = service();
    service.open_session(1, initialize(&root, "mock")).await?;
    let registry = service.registry().await?;
    let session = registry.initial_session_id().to_owned();
    let controller = registry.resolve(&session).await?;
    let provider = controller.provider_handle();
    let script = provider
        .mock_response_control()
        .context("fixture controls missing")?;
    let hold = script
        .dispatch(
            &session,
            MockResponseCommand::Hold {
                mode: None,
                any_session: false,
            },
        )
        .await?;
    let (sink, output) = forge_protocol::outbound::channel();
    let reader = super::bootstrap::drain_output(output);
    controller.attach_input(&sink).await?;
    service
        .dispatch(
            Some(session.clone()),
            Request {
                id: 2,
                method: "session.active.input.apply".into(),
                params: serde_json::to_value(ApplyInput::submit(
                    "original-owner-input",
                    "Keep this transcript through configuration",
                    InputIntent::Auto,
                ))?,
            },
            &sink,
        )
        .await?;
    script
        .dispatch(
            &session,
            MockResponseCommand::Wait {
                id: hold["id"].as_str().unwrap().into(),
            },
        )
        .await?;
    let execution_registry = controller.broker.lock().await.execution_registry();
    let engine = execution_registry
        .owner(crate::provider::ThreadOwner::root(&session))
        .await?;
    Ok(OwnerTransitionFixture {
        _root: root,
        service,
        controller,
        session,
        _engine: engine,
        sink,
        reader,
    })
}
