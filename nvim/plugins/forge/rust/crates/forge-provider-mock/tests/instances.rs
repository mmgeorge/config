use forge_provider_api::{
    BindingId, CancelRequest, ConfiguredSession, ForkOpenRequest, ForkOutcome, ForkSource,
    InputAcceptance, ModelSelection, OpenedSession, OperationCancellation, OperationContext,
    OperationId, PromptRequest, ProviderError, ProviderFailureKind, ProviderLaunch,
    ProviderOperation, SessionConfiguration, SessionHistory, SessionMode, SessionRequest, ThreadId,
    TurnInterruptResult,
    approval::ApprovalMode,
    provider::Provider,
    registration::{ProviderAllocation, ProviderDefinition},
    registry::{
        ProviderCatalog, ProviderInstanceRegistry, ProviderLease, ProviderPurpose, RegisteredProvider,
    },
    testing::TestControlCommand,
};
use forge_provider_mock::REGISTRATION;
use std::{
    sync::{
        Arc,
        atomic::{AtomicBool, Ordering},
    },
    time::Duration,
};
use tokio::sync::mpsc;

#[derive(Debug, PartialEq, Eq)]
enum DisposalCall {
    Shutdown,
    Terminate,
}

enum ShutdownScenario {
    Graceful,
    Unresponsive,
    FailFirstTermination,
}

struct ShutdownProvider {
    calls: mpsc::UnboundedSender<DisposalCall>,
    shutdown_completes: bool,
    fail_first_termination: AtomicBool,
}

#[async_trait::async_trait]
impl Provider for ShutdownProvider {
    async fn shutdown(&self, _: OperationContext) -> Result<(), ProviderError> {
        self.calls.send(DisposalCall::Shutdown).unwrap();
        if self.shutdown_completes {
            return Ok(());
        }
        std::future::pending().await
    }

    async fn terminate(&self, context: OperationContext) -> Result<(), ProviderError> {
        context.check_admission(ProviderOperation::Shutdown)?;
        self.calls.send(DisposalCall::Terminate).unwrap();
        if self.fail_first_termination.swap(false, Ordering::Relaxed) {
            return Err(ProviderError::failure(
                ProviderOperation::Shutdown,
                ProviderFailureKind::Runtime,
            ));
        }
        Ok(())
    }

    async fn thread_open(
        &self,
        _: OperationContext,
        _: SessionRequest,
    ) -> Result<OpenedSession, ProviderError> {
        unreachable!("the registry is disposing an instance")
    }

    async fn thread_configure(
        &self,
        _: OperationContext,
        _: &BindingId,
        _: SessionConfiguration,
    ) -> Result<ConfiguredSession, ProviderError> {
        unreachable!("the registry is disposing an instance")
    }

    async fn thread_close(&self, _: OperationContext, _: &BindingId) -> Result<(), ProviderError> {
        unreachable!("the registry is disposing an instance")
    }

    async fn turn_interrupt(
        &self,
        _: OperationContext,
        _: &BindingId,
        _: CancelRequest,
    ) -> Result<TurnInterruptResult, ProviderError> {
        unreachable!("the registry is disposing an instance")
    }

    async fn turn_start(
        &self,
        _: OperationContext,
        _: &BindingId,
        _: PromptRequest,
    ) -> Result<InputAcceptance, ProviderError> {
        unreachable!("the registry is disposing an instance")
    }
}

#[tokio::test]
async fn new_session_replaces_a_failed_runtime_without_reopening_its_bindings() {
    let registry = ProviderInstanceRegistry::from(ProviderCatalog::new(&[REGISTRATION]).unwrap());
    let root = runtime_root();
    let acquire = |purpose| registry.acquire(launch(), root.clone(), &root, purpose).unwrap();
    let first = acquire(ProviderPurpose::Session);
    let old = first.adapter().thread_open(context("old"), session_request("orchard")).await.unwrap();
    first.adapter().shutdown(context("lost")).await.unwrap();
    assert!(!first.healthy());

    assert!(matches!(
        registry.acquire(launch(), root.clone(), &root, ProviderPurpose::Session),
        Err(ProviderError::MutationUnconfirmed)
    ));
    assert!(first.invalidated());
    first.confirm_recovery().await.unwrap();
    let next = acquire(ProviderPurpose::Session);
    assert!(next.healthy());
    assert!(next.adapter().capabilities(Some(&old.binding.id)).await.is_err());
    let opened = next.adapter().thread_open(context("new"), session_request("nursery")).await.unwrap();
    let sibling = acquire(ProviderPurpose::Generation);
    assert!(sibling.adapter().capabilities(Some(&opened.binding.id)).await.is_ok());
    registry.shutdown(context("shutdown")).await.unwrap();
}

#[tokio::test]
async fn queued_loss_reports_fence_only_the_generation_that_started_the_monitor() {
    use forge_provider_api::registry::InstanceLossReporter;
    use std::sync::OnceLock;

    static FIRST: OnceLock<InstanceLossReporter> = OnceLock::new();
    const MONITORED: &[ProviderDefinition] = &[ProviderDefinition {
        create: |launch, root, resources| {
            FIRST.get_or_init(|| resources.loss_reporter());
            (REGISTRATION.create)(launch, root, resources)
        },
        ..REGISTRATION
    }];
    let registry = ProviderInstanceRegistry::from(ProviderCatalog::new(MONITORED).unwrap());
    let root = runtime_root();
    let acquire = |purpose| {
        registry
            .acquire(launch(), root.clone(), &root, purpose)
            .unwrap()
    };
    let discovery = acquire(ProviderPurpose::Discovery);
    let generation = acquire(ProviderPurpose::Generation);
    let session = acquire(ProviderPurpose::Session);
    let monitor = FIRST.get().unwrap();
    monitor.report();
    monitor.report();
    assert!(discovery.invalidated() && generation.invalidated() && session.invalidated());
    session.confirm_recovery().await.unwrap();
    let replacement = registry
        .replacement(&session, launch(), root.clone(), &root)
        .unwrap();
    monitor.report();
    assert!(replacement.healthy());
    assert!(Arc::ptr_eq(
        replacement.adapter(),
        acquire(ProviderPurpose::Generation).adapter()
    ));
    registry.shutdown(context("shutdown")).await.unwrap();
}

#[tokio::test]
async fn graceful_shutdown_collects_the_instance_without_termination() {
    let (lease, mut calls) = shutdown_lease(ShutdownScenario::Graceful);
    lease.shutdown_instance(context("shutdown")).await.unwrap();
    assert!(lease.collected());
    assert_eq!(calls.try_recv().unwrap(), DisposalCall::Shutdown);
    assert!(matches!(
        calls.try_recv(),
        Err(mpsc::error::TryRecvError::Empty)
    ));
}

#[tokio::test(start_paused = true)]
async fn concurrent_disposal_terminates_once_after_the_grace_period() {
    let (lease, mut calls) = shutdown_lease(ShutdownScenario::Unresponsive);
    let first = lease.shutdown_instance(context("first"));
    let second = lease.shutdown_instance(context("second"));
    let observe = async {
        assert_eq!(calls.recv().await, Some(DisposalCall::Shutdown));
        assert!(lease.invalidated());
        tokio::time::advance(Duration::from_secs(9)).await;
        assert!(matches!(
            calls.try_recv(),
            Err(mpsc::error::TryRecvError::Empty)
        ));
        assert_eq!(calls.recv().await, Some(DisposalCall::Terminate));
    };
    let (first, second, ()) = tokio::join!(first, second, observe);
    first.unwrap();
    second.unwrap();
    assert!(lease.collected());
    assert!(matches!(
        calls.try_recv(),
        Err(mpsc::error::TryRecvError::Empty)
    ));
}

struct SurvivingProcess {
    running: AtomicBool,
    refuse_first_stop: AtomicBool,
}

impl forge_provider_api::registry::InstanceProcesses for SurvivingProcess {
    fn fence(&self) {}

    fn verify_empty(&self) -> Result<(), ProviderError> {
        if self.running.load(Ordering::Acquire) {
            return Err(ProviderError::MutationUnconfirmed);
        }
        Ok(())
    }

    fn stop_remaining(&self) -> Result<(), ProviderError> {
        if self.refuse_first_stop.swap(false, Ordering::AcqRel) {
            return Err(ProviderError::failure(ProviderOperation::Shutdown, ProviderFailureKind::Runtime));
        }
        self.running.store(false, Ordering::Release);
        Ok(())
    }
}

#[tokio::test]
async fn graceful_adapter_exit_cannot_leave_a_host_process_running() {
    let (lease, mut calls) = shutdown_lease(ShutdownScenario::Graceful);
    let process = Arc::new(SurvivingProcess {
        running: AtomicBool::new(true),
        refuse_first_stop: AtomicBool::new(false),
    });
    lease.register_processes(process.clone());
    lease.shutdown_instance(context("shutdown")).await.unwrap();
    assert_eq!(calls.try_recv().unwrap(), DisposalCall::Shutdown);
    assert_eq!(calls.try_recv().unwrap(), DisposalCall::Terminate);
    assert!(!process.running.load(Ordering::Acquire));
    assert!(lease.collected());
}

#[tokio::test]
async fn a_failed_descendant_stop_keeps_the_generation_fenced_until_retry() {
    let (lease, _calls) = shutdown_lease(ShutdownScenario::Graceful);
    let process = Arc::new(SurvivingProcess {
        running: AtomicBool::new(true),
        refuse_first_stop: AtomicBool::new(true),
    });
    lease.register_processes(process.clone());
    let error = lease.shutdown_instance(context("first")).await.unwrap_err();
    let ProviderError::Combined { primary, secondary } = error else {
        panic!("expected both the surviving process and the failed stop");
    };
    assert!(matches!(*primary, ProviderError::MutationUnconfirmed));
    assert_eq!(secondary[0].primary_failure().unwrap().kind(), ProviderFailureKind::Runtime);
    assert!(lease.invalidated() && !lease.collected());
    lease.shutdown_instance(context("retry")).await.unwrap();
    assert!(lease.collected() && !process.running.load(Ordering::Acquire));
}

#[tokio::test(start_paused = true)]
async fn dropping_a_shutdown_waiter_keeps_the_same_disposal_attempt() {
    let (lease, mut calls) = shutdown_lease(ShutdownScenario::Unresponsive);
    tokio::select! {
        result = lease.shutdown_instance(context("first")) => {
            panic!("graceful shutdown should still be waiting: {result:?}");
        }
        call = calls.recv() => assert_eq!(call, Some(DisposalCall::Shutdown)),
    };

    lease.shutdown_instance(context("join")).await.unwrap();
    assert_eq!(calls.try_recv().unwrap(), DisposalCall::Terminate);
    assert!(lease.collected());
}

#[tokio::test(start_paused = true)]
async fn failed_fallback_preserves_both_errors_and_allows_disposal_retry() {
    let (lease, mut calls) = shutdown_lease(ShutdownScenario::FailFirstTermination);
    let error = lease.shutdown_instance(context("first")).await.unwrap_err();
    let ProviderError::Combined { primary, secondary } = error else {
        panic!("expected the failed shutdown and termination errors");
    };
    assert_eq!(
        primary.primary_failure().unwrap().kind(),
        ProviderFailureKind::Timeout,
    );
    assert_eq!(secondary.len(), 1);
    assert_eq!(
        secondary[0].primary_failure().unwrap().kind(),
        ProviderFailureKind::Runtime,
    );
    assert!(lease.invalidated());
    assert!(!lease.collected());

    lease.shutdown_instance(context("retry")).await.unwrap();
    assert!(lease.collected());
    let termination_count = std::iter::from_fn(|| calls.try_recv().ok())
        .filter(|call| *call == DisposalCall::Terminate)
        .count();
    assert_eq!(termination_count, 2);
}

#[tokio::test]
async fn fail_close_falls_back_to_termination_and_fences_every_lease() {
    let registry = ProviderInstanceRegistry::from(ProviderCatalog::new(&[REGISTRATION]).unwrap());
    let root = runtime_root();
    let acquire = || {
        registry
            .acquire(launch(), root.clone(), &root, ProviderPurpose::Session)
            .unwrap()
    };
    let first = acquire();
    let sibling = acquire();
    let mut invalidation = sibling.invalidation();
    let a = first
        .adapter()
        .thread_open(context("a"), session_request("grove"))
        .await
        .unwrap();
    let b = sibling
        .adapter()
        .thread_open(context("b"), session_request("field"))
        .await
        .unwrap();
    first
        .registered()
        .test_control()
        .unwrap()
        .dispatch(&a.binding.thread_id, TestControlCommand::FailClose)
        .await
        .unwrap();
    first
        .shutdown_instance(context("recover"))
        .await
        .unwrap();
    assert!(*invalidation.borrow_and_update());
    assert!(sibling.collected());
    assert!(!first.healthy() && !sibling.healthy());
    assert!(
        first
            .adapter()
            .capabilities(Some(&a.binding.id))
            .await
            .is_err()
    );
    assert!(
        sibling
            .adapter()
            .capabilities(Some(&b.binding.id))
            .await
            .is_err()
    );
    let next = registry.replacement(&first, launch(), root.clone(), &root).unwrap();
    let joined = registry.replacement(&sibling, launch(), root.clone(), &root).unwrap();
    assert!(Arc::ptr_eq(next.adapter(), joined.adapter()));
    assert!(next.healthy());
    sibling
        .shutdown_instance(context("late"))
        .await
        .unwrap();
    assert!(next.healthy());
    registry.shutdown(context("shutdown")).await.unwrap();
}

#[tokio::test]
async fn failed_replacement_is_shared_until_an_explicit_new_acquisition() {
    use forge_provider_api::registry::ProviderSource;
    use std::sync::atomic::AtomicUsize;

    let attempts = Arc::new(AtomicUsize::new(0));
    let count = attempts.clone();
    let registry = ProviderInstanceRegistry::new(ProviderSource::new(
        ProviderCatalog::new(&[REGISTRATION]).unwrap(),
        move |launch, root, _| {
            if count.fetch_add(1, Ordering::Relaxed) == 1 {
                return Err(ProviderError::failure(
                    ProviderOperation::ThreadOpen,
                    ProviderFailureKind::Initialization,
                ));
            }
            (REGISTRATION.create)(launch, root, Default::default())
        },
    ));
    let root = runtime_root();
    let acquire = || registry.acquire(launch(), root.clone(), &root, ProviderPurpose::Session).unwrap();
    let first = acquire();
    let sibling = acquire();
    first.shutdown_instance(context("recover")).await.unwrap();
    for previous in [&first, &sibling] {
        assert!(registry.replacement(previous, launch(), root.clone(), &root).is_err());
    }
    assert_eq!(attempts.load(Ordering::Relaxed), 2);
    assert!(acquire().healthy());
    registry.shutdown(context("shutdown")).await.unwrap();
}

#[tokio::test]
async fn retired_session_cannot_reach_the_adapter_or_reclaim_its_binding() {
    let (lease, _) = shutdown_lease(ShutdownScenario::Graceful);
    let binding = BindingId::new("sapling").unwrap();
    assert!(lease.claim(&binding));
    let prepared = lease.session(&binding).thread_close(context("close"));
    lease.session(&binding).retire();
    let failure = prepared.await.unwrap_err();
    assert_eq!(failure.primary_failure().unwrap().kind(), ProviderFailureKind::BindingClosed);
    assert!(!lease.claim(&binding));
    assert!(lease.session(&binding).ambiguous());
}

#[tokio::test]
async fn adopted_fork_transfers_one_reader_and_closes_independently() {
    let provider =
        (REGISTRATION.create)(launch(), runtime_root(), Default::default()).unwrap();
    let provider = provider.adapter;
    let source = provider
        .thread_open(context("open"), session_request("orchard"))
        .await
        .unwrap();
    let fork = ForkOpenRequest {
        source: ForkSource::Binding(source.binding.id.clone()),
        target: session_request("nursery"),
    };
    let operation = context("fork");
    let result = provider
        .thread_fork_open(operation.clone(), fork.clone())
        .await
        .unwrap();
    let ForkOutcome::Live { history, opened } = result else {
        panic!("the mock fork must retain its native target");
    };
    assert_eq!(opened.binding.thread_id, fork.target.thread_id);
    assert_ne!(opened.binding.id, source.binding.id);
    assert_eq!(
        opened.binding.provider_session_id,
        Some(history.provider_session_id)
    );
    assert!(
        provider
            .thread_fork_open(operation.clone(), fork.clone())
            .await
            .is_err()
    );
    let mut changed = fork;
    changed.target.system_instructions = "Check the grafts.".into();
    assert!(provider.thread_fork_open(operation, changed).await.is_err());
    provider
        .thread_close(context("close"), &opened.binding.id)
        .await
        .unwrap();
    assert!(
        provider
            .capabilities(Some(&opened.binding.id))
            .await
            .is_err()
    );
    assert!(
        provider
            .capabilities(Some(&source.binding.id))
            .await
            .is_ok()
    );
    provider.shutdown(context("shutdown")).await.unwrap();
}

#[tokio::test]
async fn registry_collects_a_dedicated_instance_after_its_last_lease_is_dropped() {
    const DEDICATED: &[ProviderDefinition] = &[ProviderDefinition {
        allocation: ProviderAllocation::Dedicated,
        ..REGISTRATION
    }];
    let registry = ProviderInstanceRegistry::from(ProviderCatalog::new(DEDICATED).unwrap());
    let root = runtime_root();
    let lease = registry
        .acquire(launch(), root.clone(), &root, ProviderPurpose::Discovery)
        .unwrap();
    let provider = lease.adapter().clone();
    let opened = provider
        .thread_open(context("open"), session_request("orchard"))
        .await
        .unwrap();
    drop(lease);
    registry.shutdown(context("shutdown")).await.unwrap();
    assert!(
        provider
            .capabilities(Some(&opened.binding.id))
            .await
            .is_err()
    );
    assert!(
        registry
            .acquire(launch(), root.clone(), &root, ProviderPurpose::Session)
            .is_err()
    );
}

fn shutdown_lease(
    scenario: ShutdownScenario,
) -> (ProviderLease, mpsc::UnboundedReceiver<DisposalCall>) {
    let (calls, receiver) = mpsc::unbounded_channel();
    let adapter = Arc::new(ShutdownProvider {
        calls,
        shutdown_completes: matches!(scenario, ShutdownScenario::Graceful),
        fail_first_termination: matches!(scenario, ShutdownScenario::FailFirstTermination).into(),
    });
    let registered = RegisteredProvider::new(REGISTRATION.registration().descriptor(), adapter, None);
    (ProviderLease::dedicated(registered), receiver)
}

fn launch() -> ProviderLaunch {
    ProviderLaunch {
        kind: REGISTRATION.identity(),
        command: vec![],
    }
}

fn runtime_root() -> std::path::PathBuf {
    std::env::temp_dir().join(uuid::Uuid::new_v4().to_string())
}

fn session_request(name: &str) -> SessionRequest {
    SessionRequest {
        thread_id: ThreadId::host(name, "main").unwrap(),
        mode: SessionMode::Interactive,
        workspace: "orchard".into(),
        history: SessionHistory::Durable { resume: None },
        configuration: SessionConfiguration {
            model: ModelSelection::default(),
            access: Default::default(),
            approval: ApprovalMode::Ask,
            resources: Default::default(),
        },
        resource_lease: None,
        tools: Vec::new(),
        tool_endpoint: None,
        system_instructions: String::new(),
    }
}

fn context(name: &str) -> OperationContext {
    let (_, cancellation) = OperationCancellation::channel();
    OperationContext::unbounded(OperationId::new(name).unwrap(), cancellation)
}
