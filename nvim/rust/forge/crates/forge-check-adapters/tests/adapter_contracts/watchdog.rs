use forge_check_adapters::{AdapterError, CheckWatchdog};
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
