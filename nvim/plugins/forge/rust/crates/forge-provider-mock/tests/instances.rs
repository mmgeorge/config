use forge_provider_api::{
    ForkOpenRequest, ForkOutcome, ForkSource, ModelSelection, OperationCancellation,
    OperationContext, OperationId, ProviderLaunch, SessionConfiguration, SessionHistory,
    SessionMode, SessionRequest, ThreadId,
    approval::ApprovalMode,
    registration::{ProviderAllocation, ProviderDefinition},
    registry::{ProviderCatalog, ProviderInstanceRegistry, ProviderPurpose},
};
use forge_provider_mock::REGISTRATION;

#[tokio::test]
async fn new_session_replaces_a_failed_runtime_without_reopening_its_bindings() {
    let registry = ProviderInstanceRegistry::from(ProviderCatalog::new(&[REGISTRATION]).unwrap());
    let root = runtime_root();
    let acquire = |purpose| registry.acquire(launch(), root.clone(), &root, purpose).unwrap();
    let first = acquire(ProviderPurpose::Session);
    let old = first.adapter().thread_open(context("old"), session_request("orchard")).await.unwrap();
    first.adapter().shutdown(context("lost")).await.unwrap();
    assert!(!first.healthy());

    let next = acquire(ProviderPurpose::Session);
    assert!(next.healthy());
    assert!(next.adapter().capabilities(Some(&old.binding.id)).await.is_err());
    let opened = next.adapter().thread_open(context("new"), session_request("nursery")).await.unwrap();
    let sibling = acquire(ProviderPurpose::Generation);
    assert!(sibling.adapter().capabilities(Some(&opened.binding.id)).await.is_ok());
    registry.shutdown(context("shutdown")).await.unwrap();
}

#[tokio::test]
async fn recovery_fences_every_lease_and_replaces_only_the_failed_instance() {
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
    ProviderInstanceRegistry::recover(&first, context("recover"))
        .await
        .unwrap();
    assert!(*invalidation.borrow_and_update());
    assert!(sibling.terminated());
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
    let next = acquire();
    assert!(next.healthy());
    ProviderInstanceRegistry::recover(&sibling, context("late"))
        .await
        .unwrap();
    assert!(next.healthy());
    registry.shutdown(context("shutdown")).await.unwrap();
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
