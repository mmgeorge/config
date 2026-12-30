//! A prepared steer can outlive the turn it captured while the failed session
//! awaits replacement.

use {
  super::bootstrap::{drain_output, initialize, service_with},
  crate::error::{Context, Result},
  std::time::Duration,
};

#[tokio::test(start_paused = true)]
async fn a_failed_turn_refuses_steering_captured_while_it_ran() -> Result<()> {
  let root = tempfile::tempdir()?;
  crate::session::checks::configure_fixture(root.path());
  let failure = forge_provider_fixtures::failed_restart();
  let providers = forge_provider_fixtures::MockProvider::default();
  providers.session(failure.provider.clone());
  let service = service_with(&providers);
  service.open_session(1, initialize(&root, "mock")).await?;
  let session = service.initial_session_id();
  let handle = service.resolve(session).await?;
  let (sink, frames) = forge_protocol::outbound::channel();
  let reader = drain_output(frames);
  handle.start_provider(&sink).await;
  handle.attach_input(&sink)?;
  super::bootstrap::submit_input(&service, &handle, session, 2, "first", "Fail this turn", &sink)
    .await?;
  failure.started.await?;
  let target = handle.parent_input.capture().context("the running turn did not accept steering")?;
  let catalog = handle.inspect(|live| live.provider_session_settings()).await?;
  let text = "Sent after the turn failed";
  let submission = handle.state.submissions.prepare_input(
    &catalog,
    crate::session::provider::ProviderInput::from_user_text(text),
    None,
  )?;
  failure.finish.send(()).unwrap();
  while handle.state.activity.read().unwrap().phase
    != crate::session::ActivityPhase::Unavailable
  {
    tokio::time::sleep(Duration::from_secs(1)).await;
  }
  assert!(!target.is_open(), "failed turn kept accepting steering");
  assert!(target.steer(submission, text.into()).await.is_err());
  service.shutdown(Duration::from_secs(5)).await?;
  reader.abort();
  Ok(())
}
