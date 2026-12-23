//! A prepared steer can outlive the turn it captured while the failed owner awaits replacement.

use super::bootstrap::{drain_output, initialize, service_with};
use crate::error::{Context, Result};
use std::time::Duration;

#[tokio::test(start_paused = true)]
async fn a_failed_turn_refuses_steering_captured_while_it_ran() -> Result<()> {
    let root = tempfile::tempdir()?;
    crate::session::checks::configure_fixture(root.path());
    let failure = forge_provider_fixtures::failed_restart();
    let providers = forge_provider_fixtures::MockProvider::default();
    providers.session(failure.provider.clone());
    let service = service_with(&providers);
    service.open_session(1, initialize(&root, "mock")).await?;
    let registry = service.registry().await?;
    let session = registry.initial_session_id();
    let controller = registry.resolve(session).await?;
    let (sink, frames) = forge_protocol::outbound::channel();
    let reader = drain_output(frames);
    controller.start_provider(&sink).await;
    controller.attach_input(&sink).await?;
    super::owner_transition::submit_input(
        &service,
        &controller,
        session,
        2,
        "first",
        "Fail this turn",
        &sink,
    )
    .await?;
    failure.started.await?;
    let target = controller
        .session_state
        .lock()
        .await
        .parent_input
        .capture()
        .context("the running turn exposed no steering lane")?;
    failure.finish.send(()).unwrap();
    while controller.observer.activity.read().unwrap().phase
        != crate::session::ActivityPhase::Unavailable
    {
        tokio::time::sleep(Duration::from_secs(1)).await;
    }
    assert!(!target.is_open(), "failed turn kept accepting steering");
    assert!(
        target
            .steer("Sent after the turn failed".into())
            .await
            .is_err()
    );
    service.shutdown(Duration::from_secs(5)).await?;
    reader.abort();
    Ok(())
}
