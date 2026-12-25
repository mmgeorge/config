use async_trait::async_trait;
use forge_provider_api::turn::TurnOutcome;
use forge_provider_api::{BindingId, InvocationScope, ProviderEvent, TurnEvent, events};
use forge_provider_api::{
    FailureDisposition, NativeTurnStart, ProviderError, ProviderOperationError, ProviderErrorKind,
    ProviderOperation, ProviderPhase, TurnAddress, TurnResult,
};
use forge_provider_runtime::turn_runner::{NativeTurnDriver, RetainedTurn, interrupt_outcome};
use std::sync::Arc;

struct Driver {
    run_error: Option<ProviderError>,
    cleanup_error: Option<ProviderError>,
    cleanup_release: tokio::sync::Notify,
}

impl Driver {
    /// Create a driver whose collection must be explicitly released by the test.
    fn new(run_error: Option<ProviderError>, cleanup_error: Option<ProviderError>) -> Self {
        Self {
            run_error,
            cleanup_error,
            cleanup_release: Default::default(),
        }
    }
}

#[async_trait]
impl NativeTurnDriver for Driver {
    /// Supply one positively observed native outcome independently of cleanup.
    async fn run(&self, start: NativeTurnStart) -> Result<TurnResult, ProviderError> {
        start.publish_started(1).await?;
        if let Some(error) = &self.run_error {
            return Err(error.clone());
        }
        Ok(TurnResult::new(TurnOutcome::Interrupted, 2, Some(1), vec![], vec![], None).unwrap())
    }
    /// Leave terminal interpretation to the native run result.
    async fn interrupt(&self) -> Result<(), ProviderError> {
        Ok(())
    }
    /// Hold cleanup open to expose dropped-waiter and publication races.
    async fn collect(&self) -> Result<(), ProviderError> {
        self.cleanup_release.notified().await;
        self.cleanup_error.clone().map_or(Ok(()), Err)
    }
}

/// Allocate an admitted host turn before any driver work starts.
fn fixture(driver: Arc<Driver>) -> (RetainedTurn, forge_provider_api::ProviderEventStream) {
    let scope = InvocationScope::new(
        forge_provider_api::testing::root_thread("session"),
        "exchange",
    );
    let address = TurnAddress {
        thread_id: scope.thread_id.clone(),
        turn_id: scope.turn_id.clone(),
        scope: scope.clone(),
    };
    let (sink, stream) = events::channel(BindingId::new("binding").unwrap(), scope);
    (RetainedTurn::spawn(driver, sink, address).unwrap(), stream)
}

/// Failed provider collection preserves the established result and never emits completion.
#[tokio::test]
async fn cleanup_failure_retains_native_result_and_fences_without_publishing_it() {
    let driver = Arc::new(Driver::new(
        None,
        Some(
            ProviderOperationError::new(ProviderOperation::TurnStart, ProviderErrorKind::Runtime)
                .at_phase(ProviderPhase::Collection, FailureDisposition::Invalidated)
                .into(),
        ),
    ));
    let (turn, stream) = fixture(driver.clone());
    driver.cleanup_release.notify_one();
    assert!(turn.join().await.is_err());
    assert_eq!(
        turn.native_result().await.unwrap().unwrap().outcome(),
        TurnOutcome::Interrupted
    );
    assert_fenced(stream).await;
}

/// Keep the run failure first when collection independently fails.
#[tokio::test]
async fn provider_error_message_survives_collection_and_fencing() {
    let failure = ProviderOperationError::new(ProviderOperation::TurnStart, ProviderErrorKind::Unknown)
        .at_phase(ProviderPhase::ReadingResult, FailureDisposition::Uncertain);
    let cleanup =
        ProviderOperationError::new(ProviderOperation::ThreadClose, ProviderErrorKind::Runtime)
            .at_phase(ProviderPhase::Collection, FailureDisposition::Invalidated);
    let driver = Arc::new(Driver::new(
        Some(ProviderError::from_failure(
            failure,
            Some("original Ω".into()),
        )),
        Some(ProviderError::from_failure(cleanup, Some("cleanup".into()))),
    ));
    let (turn, stream) = fixture(driver.clone());
    driver.cleanup_release.notify_one();
    let Err(ProviderError::Combined { primary, secondary }) = turn.join().await else {
        panic!("expected run and collection failures");
    };
    assert_eq!(primary.primary_failure(), Some(&failure));
    assert_eq!(primary.message(), Some("original Ω"));
    assert_eq!(secondary.len(), 1);
    assert_eq!(secondary[0].primary_failure(), Some(&cleanup));
    assert_eq!(secondary[0].message(), Some("cleanup"));
    let notice = assert_fenced(stream).await;
    assert_eq!(notice.failure, failure);
    assert_eq!(notice.message.as_str(), "original Ω");
    let Some(ProviderError::Combined { primary, secondary }) = notice.cause.as_deref() else {
        panic!("live owner did not receive both failures");
    };
    assert_eq!(primary.primary_failure(), Some(&failure));
    assert_eq!(secondary.len(), 1);
    assert_eq!(secondary[0].primary_failure(), Some(&cleanup));
}

#[tokio::test]
async fn observation_notice_retains_private_source_only_for_the_live_owner() {
    use std::error::Error;

    let failure = forge_provider_api::ExecutionError::InvalidRequiredEvent.with_cause(
        "invalid event identity",
        std::io::Error::other("private payload"),
    );
    let driver = Arc::new(Driver::new(Some(ProviderError::Execution(failure)), None));
    let (turn, stream) = fixture(driver.clone());
    driver.cleanup_release.notify_one();
    assert!(turn.join().await.is_err());
    let notice = assert_fenced(stream).await;
    assert!(notice.message.as_str().contains("invalid event identity"));
    assert!(!notice.message.as_str().contains("private payload"));
    let Some(ProviderError::Execution(failure)) = notice.cause.as_deref() else {
        panic!("expected the original observation error");
    };
    assert!(failure.source().unwrap().is::<std::io::Error>());
}

async fn assert_fenced(
    mut stream: forge_provider_api::ProviderEventStream,
) -> forge_provider_api::ProviderUnavailable {
    assert!(matches!(
        stream.recv().await.unwrap().unwrap().event,
        ProviderEvent::Turn {
            event: TurnEvent::Started(_),
            ..
        }
    ));
    let ProviderEvent::Provider {
        event: forge_provider_api::ProviderConnectionEvent::Unavailable(notice),
    } = stream.recv().await.unwrap().unwrap().event
    else {
        panic!("expected an unavailable notice");
    };
    assert!(stream.recv().await.is_err());
    notice
}

/// An interrupt reports a turn collected when it stopped cleanly or never reached the provider.
///
/// A cancellation before dispatch settles as a preparation failure, and as a preparation
/// cleanup failure once the host has retired the journal entry that the adapter then tries
/// to reject. Neither left native work behind. A cleanup failure that invalidates the
/// binding, a preparation that failed for another reason, and a native failure all remain
/// interrupt failures.
#[test]
fn interrupt_outcome_accepts_only_turns_that_left_no_native_work() {
    let journal_refusal: ProviderError = ProviderOperationError::new(
        ProviderOperation::TurnStart,
        ProviderErrorKind::Persistence,
    )
    .at_phase(ProviderPhase::Persistence, FailureDisposition::Unchanged)
    .into();
    let invalidation: ProviderError =
        ProviderOperationError::new(ProviderOperation::TurnStart, ProviderErrorKind::Transport)
            .at_phase(ProviderPhase::Collection, FailureDisposition::Invalidated)
            .into();
    let cancelled_before_dispatch =
        || ProviderError::InputNotConsumed(Some(Box::new(ProviderError::Cancelled)));
    let collected = [
        ProviderError::Cancelled,
        cancelled_before_dispatch(),
        ProviderError::OperationAndCleanupFailed {
            cause: Box::new(ProviderError::Cancelled),
            cleanup: Box::new(journal_refusal.clone()),
        },
    ];
    for settlement in collected {
        assert!(
            interrupt_outcome::<()>(Err(settlement.clone())).is_ok(),
            "{settlement:?} left native work to stop"
        );
    }
    assert!(interrupt_outcome(Ok(())).is_ok());

    let uncollected = [
        ProviderError::OperationAndCleanupFailed {
            cause: Box::new(ProviderError::Cancelled),
            cleanup: Box::new(invalidation.clone()),
        },
        ProviderError::InputNotConsumed(Some(Box::new(journal_refusal.clone()))),
        ProviderError::OperationAndCleanupFailed {
            cause: Box::new(journal_refusal),
            cleanup: Box::new(ProviderError::Cancelled),
        },
        ProviderError::InputNotConsumed(None),
        invalidation,
    ];
    for settlement in uncollected {
        assert!(
            interrupt_outcome::<()>(Err(settlement.clone())).is_err(),
            "{settlement:?} was reported collected"
        );
    }
}
