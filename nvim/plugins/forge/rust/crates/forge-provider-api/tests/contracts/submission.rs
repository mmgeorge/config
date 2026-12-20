/// Treat a missing confirmation as uncertainty rather than permission to replay.
#[tokio::test]
async fn dispatch_reporter_loss_is_not_confirmation() {
    let (reporter, mut observer) = forge_provider_api::submission::DispatchReporter::channel(
        forge_provider_api::BindingId::new("binding").unwrap(),
        forge_provider_api::InvocationScope::new(
            forge_provider_api::testing::root_thread("session"),
            "exchange",
        ),
        forge_provider_api::SubmissionId::try_from("input").unwrap(),
        forge_provider_api::DeliveryAttemptId::new("attempt").unwrap(),
    );
    drop(reporter);
    assert_eq!(
        observer.wait().await,
        Err(forge_provider_api::submission::DispatchObservationLost)
    );
}
