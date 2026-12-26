use forge_provider_api::{
    BindingId, CapabilityManifest, EventScope, FailureDisposition, OpenedSession,
    OperationCancellation, OperationCancellationSource, OperationContext, OperationId,
    OperationInterruption, ProviderDescriptor, ProviderError, ProviderErrorKind, ProviderId,
    ProviderOperation, ProviderOperationError, ProviderPhase, ProviderSessionId, SessionBinding,
    events,
};
use forge_provider_runtime::operations::{Interruption, Operations, without_cleanup};
use std::{future::ready, sync::Arc};
use tokio::sync::oneshot;

fn context(id: &str) -> (OperationCancellationSource, OperationContext) {
    let (source, cancellation) = OperationCancellation::channel();
    let id = OperationId::new(id).unwrap();
    (source, OperationContext::unbounded(id, cancellation))
}

fn uncertain(
    operation: ProviderOperation,
) -> impl FnOnce(OperationInterruption) -> Interruption + Send + 'static {
    without_cleanup(
        operation,
        ProviderPhase::ReadingResult,
        FailureDisposition::Uncertain,
    )
}

fn opened(id: &str) -> OpenedSession {
    let thread_id = forge_provider_api::testing::root_thread("lighthouse");
    let binding = BindingId::new(id).unwrap();
    let (_, events) = events::channel(
        binding.clone(),
        EventScope::Binding {
            thread_id: thread_id.clone(),
        },
    );
    OpenedSession {
        binding: SessionBinding {
            thread_id,
            id: binding,
            provider_session_id: None,
        },
        capabilities: CapabilityManifest::from_descriptor(ProviderDescriptor {
            kind: ProviderId::new("lighthouse").unwrap(),
            label: "Lighthouse".into(),
            capability: Default::default(),
        }),
        events,
    }
}

fn kind(error: &ProviderError) -> ProviderErrorKind {
    error.primary_failure().expect("a typed failure").kind()
}

/// A cancelled fork reports at once, and a retry with its ID collects the copy it still made.
#[tokio::test]
async fn a_repeated_fork_collects_the_first_copy() {
    let operations = Operations::default();
    let (source, fork) = context("fork");
    let (started, start) = oneshot::channel();
    let (finish, finished) = oneshot::channel::<()>();
    let copying = operations.fork(
        fork.clone(),
        async move {
            started.send(()).unwrap();
            finished.await.unwrap();
            let copy = ProviderSessionId::try_from("copied-chart".to_owned()).unwrap();
            Ok(copy)
        },
        uncertain(ProviderOperation::ThreadFork),
    );
    let (interrupted, ()) = tokio::join!(copying, async {
        start.await.unwrap();
        source.cancel();
    });
    assert_eq!(
        kind(&interrupted.unwrap_err()),
        ProviderErrorKind::Cancelled
    );
    finish.send(()).unwrap();
    operations.join_all().await.unwrap();

    for _ in 0..2 {
        let copy = operations
            .fork(
                fork.clone(),
                async { panic!("a repeated fork must not run again") },
                uncertain(ProviderOperation::ThreadFork),
            )
            .await
            .unwrap();
        assert_eq!(copy.as_str(), "copied-chart");
    }
}

/// A repeated open transfers the session once and never opens a second one.
#[tokio::test]
async fn a_repeated_open_transfers_one_session() {
    let operations = Operations::default();
    let (_source, open) = context("open");
    let session = operations
        .open(
            open.clone(),
            ready(Ok(opened("first-binding"))),
            uncertain(ProviderOperation::ThreadOpen),
        )
        .await
        .unwrap();
    assert_eq!(session.binding.id.as_str(), "first-binding");

    let repeated = operations
        .open(
            open,
            async { panic!("a repeated open must not run again") },
            uncertain(ProviderOperation::ThreadOpen),
        )
        .await;
    assert_eq!(
        kind(&repeated.err().unwrap()),
        ProviderErrorKind::OperationResultTaken
    );
}

/// Joining waits for work whose caller left.
#[tokio::test]
async fn join_waits_for_abandoned_work() {
    let operations = Arc::new(Operations::default());
    let (started, start) = oneshot::channel();
    let (finish, finished) = oneshot::channel::<()>();
    let (_source, abandoned) = context("abandoned");
    let caller = tokio::spawn({
        let operations = operations.clone();
        async move {
            let work = async move {
                started.send(()).unwrap();
                finished.await.unwrap();
                Ok(())
            };
            let operation = ProviderOperation::TurnSteer;
            operations
                .run(abandoned, operation, work, uncertain(operation))
                .await
        }
    });
    start.await.unwrap();
    caller.abort();
    assert!(caller.await.unwrap_err().is_cancelled());
    joins_only_after(&operations, finish).await;
}

/// Joining waits for the cleanup of an interrupted operation after its work ended.
#[tokio::test]
async fn join_waits_for_interruption_cleanup() {
    let operations = Operations::default();
    let (source, start) = context("start");
    let (started, start_work) = oneshot::channel();
    let (finish, finished) = oneshot::channel::<()>();
    let (end_work, work_ended) = oneshot::channel::<()>();
    let operation = ProviderOperation::TurnStart;
    let starting = operations.run(
        start,
        operation,
        async move {
            started.send(()).unwrap();
            work_ended.await.unwrap();
            Ok(())
        },
        move |reason| {
            let failure = reason.failure(
                operation,
                ProviderPhase::Dispatch,
                FailureDisposition::Uncertain,
            );
            Interruption::new(failure, async move {
                finished.await.unwrap();
                Ok(())
            })
        },
    );
    let (interrupted, ()) = tokio::join!(starting, async {
        start_work.await.unwrap();
        source.cancel();
    });
    assert_eq!(
        kind(&interrupted.unwrap_err()),
        ProviderErrorKind::Cancelled
    );
    end_work.send(()).unwrap();
    joins_only_after(&operations, finish).await;
}

async fn joins_only_after(operations: &Operations, finish: oneshot::Sender<()>) {
    let joining = operations.join_all();
    tokio::pin!(joining);
    tokio::select! {
        biased;
        _ = &mut joining => panic!("shutdown left work running"),
        () = tokio::task::yield_now() => {}
    }
    finish.send(()).unwrap();
    joining.await.unwrap();
}

/// Shutdown reports each panicked worker by its operation, without the panic text.
#[tokio::test]
async fn join_reports_each_panicked_worker() {
    let operations = Operations::default();
    for operation in [ProviderOperation::ModelList, ProviderOperation::ThreadClose] {
        let (_source, context) = context("panicking");
        let result: Result<(), _> = operations
            .run(
                context,
                operation,
                async { panic!("private chart text") },
                uncertain(operation),
            )
            .await;
        assert_eq!(kind(&result.unwrap_err()), ProviderErrorKind::Runtime);
    }
    let error = operations.join_all().await.unwrap_err();
    assert!(!error.to_string().contains("private chart text"));
    let ProviderError::Combined { primary, secondary } = error else {
        panic!("shutdown lost an independent worker failure");
    };
    let failures: Vec<_> = std::iter::once(*primary)
        .chain(secondary)
        .map(|error| *error.primary_failure().unwrap())
        .collect();
    let expected =
        [ProviderOperation::ModelList, ProviderOperation::ThreadClose].map(|operation| {
            ProviderOperationError::new(operation, ProviderErrorKind::Runtime)
                .at_phase(ProviderPhase::Collection, FailureDisposition::Invalidated)
        });
    assert_eq!(failures, expected);
}
