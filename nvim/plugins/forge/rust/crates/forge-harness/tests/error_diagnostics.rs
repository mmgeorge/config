use {
  forge_harness::{HarnessError, error::ProviderLifecycleError},
  forge_protocol::{DeliveryError, message::ProtocolError},
  forge_provider_api::error::{ProviderError, ProviderErrorKind, ProviderOperation},
};

#[test]
fn startup_failure_keeps_private_provider_details_out_of_the_reply() {
  let cause = ProviderError::failure(ProviderOperation::ThreadOpen, ProviderErrorKind::Runtime)
    .with_source(std::io::Error::other("private transport detail"));
  let expected = format!("open workspace: {cause}");
  let error = HarnessError::from(ProviderLifecycleError::Provider(cause)).context("open workspace");

  assert_eq!(error.display_message(), expected);
  assert!(!expected.contains("private transport detail"));
}

#[test]
fn startup_context_keeps_the_unavailable_session_code() {
  let cause = ProviderLifecycleError::SessionUnavailable("connection lost".into());
  let error = HarnessError::from(cause).context("reopen workspace");

  assert_eq!(error.request_failure_code(), "session_unavailable");
}

#[test]
fn reply_encoding_failure_keeps_the_uncertain_outcome_code() {
  let cause = <serde_json::Error as serde::ser::Error>::custom("invalid report payload");
  let error = HarnessError::from(DeliveryError::from(cause)).context("publish report");
  let reply = ProtocolError::from(&error);

  assert_eq!(reply.code, "result_encoding_failed");
}

#[test]
fn alternate_format_preserves_context_and_typed_source() {
  let cause = std::io::Error::other("access failed");
  let error = HarnessError::from(cause)
    .context("open history journal")
    .context("restore session");

  assert!(matches!(error.kind(), HarnessError::Io(_)));
  assert_eq!(error.to_string(), "restore session");
  assert_eq!(format!("{error:#}"), "restore session: open history journal: access failed");
}

#[test]
fn harness_diagnostics_render_combined_provider_failures_once() {
  let cause = ProviderError::Combined {
    primary: Box::new(ProviderError::failure(
      ProviderOperation::Shutdown,
      ProviderErrorKind::Runtime,
    )),
    secondary: vec![ProviderError::failure(
      ProviderOperation::ThreadClose,
      ProviderErrorKind::Transport,
    )],
  };
  let expected = format!("collect provider: {cause}");
  let error = HarnessError::from(cause).context("collect provider");

  assert_eq!(format!("{error:#}"), expected);
  assert_eq!(error.display_message(), expected);
}
