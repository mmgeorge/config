use forge_provider_api::{
    BindingId, CoveredInput, EventSequence, InvocationScope, ProviderError, ProviderErrorKind,
    ProviderEvent, ProviderOperation, SendAttemptId, TurnAddress, TurnEvent, TurnResult, events,
    testing::root_thread, turn::TurnOutcome,
};
use forge_provider_runtime::settlement::Settlements;

#[tokio::test]
async fn collecting_one_prompt_keeps_a_successor_pending() {
    let records = Settlements::default();
    let thread = root_thread("orchard");
    let first = InvocationScope::new(thread.clone(), "apples");
    let second = InvocationScope::new(thread, "pears");
    let collected = records.reserve(&first, vec![]).unwrap();
    let successor = records.reserve(&second, vec![]).unwrap();
    let mut waiter = std::pin::pin!(collected.wait());
    assert!(futures_util::poll!(waiter.as_mut()).is_pending());

    let watermark = EventSequence::new(37);
    collected.complete(Err(ProviderError::Cancelled), watermark);

    assert!(matches!(waiter.await, Err(ProviderError::Cancelled)));
    let replay = records
        .record(&first, ProviderOperation::TurnInterrupt)
        .unwrap();
    assert!(matches!(replay.wait().await, Err(ProviderError::Cancelled)));
    assert_eq!(replay.watermark().unwrap(), watermark);
    assert!(successor.result().is_none());
}

#[tokio::test]
async fn late_steering_preserves_published_coverage_and_checks_the_original_attempt() {
    let records = Settlements::default();
    let scope = InvocationScope::new(root_thread("garden"), "planting");
    let initial = input("peas", "spring");
    let late = input("beans", "summer");
    let settlement = records.reserve(&scope, vec![initial.clone()]).unwrap();
    let (sink, mut stream) = events::channel(BindingId::new("plot").unwrap(), scope.clone());
    let publisher = sink
        .turn_publisher(TurnAddress {
            thread_id: scope.thread_id.clone(),
            turn_id: scope.turn_id.clone(),
            scope: scope.clone(),
        })
        .unwrap();
    publisher.start_handle().publish_started(1).await.unwrap();
    let result = TurnResult::new(
        TurnOutcome::Interrupted,
        2,
        None,
        records.coverage(&scope).unwrap(),
        vec![],
        None,
    )
    .unwrap();
    settlement.complete(publisher.completed(result, 3).await, sink.watermark());

    records.cover(&scope, late.clone()).unwrap();
    records.cover(&scope, late.clone()).unwrap();
    let conflict = records.cover(&scope, input("beans", "fall")).unwrap_err();
    assert_eq!(
        conflict.primary_failure().unwrap().kind(),
        ProviderErrorKind::Protocol
    );
    assert_eq!(records.coverage(&scope).unwrap(), [initial.clone(), late]);
    let replay = records
        .record(&scope, ProviderOperation::TurnInterrupt)
        .unwrap();
    replay.wait().await.unwrap();
    assert_eq!(replay.watermark().unwrap(), sink.watermark());
    assert!(records.reserve(&scope, vec![]).is_err());

    let _started = stream.recv().await.unwrap().unwrap();
    let ProviderEvent::Turn {
        event: TurnEvent::Completed(completed),
        ..
    } = stream.recv().await.unwrap().unwrap().event
    else {
        panic!("expected the native completion");
    };
    assert_eq!(completed.result().covered_inputs(), &[initial]);
}

fn input(submission: &str, attempt: &str) -> CoveredInput {
    CoveredInput::new(
        submission.try_into().unwrap(),
        SendAttemptId::new(attempt).unwrap(),
    )
}
