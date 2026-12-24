use forge_harness::error::Result;

#[test]
fn stop_commit_restores_the_running_clock_on_rejection() -> Result<()> {
    use forge_exchange::{ExchangeOutcome, ExchangeState};
    let mut exchange = forge_exchange::test_support::running_exchange("stop-clock");
    exchange.metrics.user_wait_resume = true;
    exchange.cancellation_requested = true;
    let clock = exchange.clock;
    let refused = exchange.commit_finish(ExchangeOutcome::Cancelled, 80, |staged| -> Result<()> {
        assert_eq!(staged.state(), ExchangeState::Cancelled);
        assert!(staged.execution_started_at_ms().is_none());
        Err(forge_harness::HarnessError::Rejected("stop refused".into()))
    });
    assert!(refused.is_err());
    assert_eq!(exchange.state(), ExchangeState::Running);
    assert_eq!(exchange.clock, clock);
    assert!(exchange.metrics.user_wait_resume);
    exchange.commit_finish(ExchangeOutcome::Cancelled, 90, |_| {
        Ok::<_, forge_harness::HarnessError>(())
    })?;
    assert_eq!(exchange.state(), ExchangeState::Cancelled);
    assert!(exchange.execution_started_at_ms().is_none());
    assert!(!exchange.metrics.user_wait_resume);
    Ok(())
}
