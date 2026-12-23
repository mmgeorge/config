use super::super::{SessionControl, SessionFixture};
use super::bootstrap::{initialize, service};
use crate::error::{Context, Result};
use crate::protocol::input::{ApplyInput, InputIntent};
use forge_protocol::outbound::MessageSender;
use std::sync::Arc;

/// Keep real owner admission and held generic provider work under deterministic test control.
pub(super) struct OwnerTransitionFixture {
    pub(super) service: SessionFixture,
    pub(super) controller: Arc<SessionControl>,
    pub(super) session: String,
    /// Holds the root execution owner so the held invocation stays admitted.
    _engine: Arc<crate::session::provider::session_execution::ThreadExecution>,
    pub(super) sink: MessageSender,
    pub(super) reader: tokio::task::JoinHandle<Result<()>>,
    // Declared last: fields drop in order, and Windows cannot delete files still open.
    _root: tempfile::TempDir,
}

/// Hold a running root turn while admission and document requests overlap.
pub(super) async fn owner_transition_fixture() -> Result<OwnerTransitionFixture> {
    use crate::session::provider::mock_response::MockResponseCommand;
    let root = tempfile::tempdir()?;
    crate::session::checks::configure_fixture(root.path());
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
            forge_protocol::RpcRequest::into_request(
                ApplyInput::submit(
                    "original-owner-input",
                    "Keep this transcript through configuration",
                    InputIntent::Auto,
                ),
                2,
            )?,
            &sink,
        )
        .await?;
    script
        .dispatch(
            &session,
            MockResponseCommand::Wait {
                id: match hold {
                    crate::session::provider::mock_response::MockReply::Held { id } => id,
                    _ => crate::error::bail!("missing provider hold"),
                },
            },
        )
        .await?;
    let execution_registry = controller.session_state.lock().await.execution_registry();
    let engine = execution_registry
        .owner(crate::session::provider::ThreadOwner::root(&session))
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
