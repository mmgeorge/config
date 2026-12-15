use forge_check_adapters::{AdapterError, CheckWatchdog};
use std::error::Error;
use std::time::Duration;

#[tokio::test(start_paused = true)]
async fn timeout_runs_from_the_last_update_and_collects_the_operation() {
    let clock = CheckWatchdog::new();
    let (stop, mut stopped) = tokio::sync::watch::channel(false);
    let operation = async {
        drop(stopped.wait_for(|value| *value).await.unwrap());
        Ok(())
    };
    let result = clock.supervise(operation, &stop);
    tokio::pin!(result);
    assert!(futures_util::poll!(&mut result).is_pending());
    let before_expiry = Duration::from_secs(299);
    tokio::time::advance(before_expiry).await;
    clock.update();
    tokio::time::advance(before_expiry).await;
    assert!(futures_util::poll!(&mut result).is_pending());
    tokio::time::advance(Duration::from_secs(1)).await;
    clock.update();
    assert!(matches!(result.await, Err(AdapterError::InactivityTimeout)));
}

#[tokio::test(start_paused = true)]
async fn inactivity_keeps_a_failure_from_the_collected_operation() {
    let clock = CheckWatchdog::new();
    let (stop, mut stopped) = tokio::sync::watch::channel(false);
    let operation = async move {
        drop(stopped.wait_for(|value| *value).await.unwrap());
        Err::<(), _>(AdapterError::source(
            "read adapter output",
            std::io::Error::other("reader failed"),
        ))
    };
    let result = clock.supervise(operation, &stop);
    tokio::pin!(result);
    assert!(futures_util::poll!(&mut result).is_pending());
    tokio::time::advance(forge_checks::adapter::INACTIVITY_LIMIT).await;

    let error = result.await.unwrap_err();
    let AdapterError::Combined { primary, secondary } = error else {
        panic!("expected inactivity and operation failures, got {error}");
    };
    assert!(matches!(*primary, AdapterError::InactivityTimeout));
    let AdapterError::Source { source, .. } = secondary.as_ref() else {
        panic!("expected the operation's typed source");
    };
    assert!(source.downcast_ref::<std::io::Error>().is_some());
    assert!(
        Error::source(secondary.as_ref())
            .unwrap()
            .is::<std::io::Error>()
    );
}
