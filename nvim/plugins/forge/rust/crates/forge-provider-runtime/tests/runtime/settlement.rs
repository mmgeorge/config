use forge_provider_api::{
    EventSequence, InvocationScope, ProviderError, ProviderOperation, testing::root_thread,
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
