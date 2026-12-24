use super::configure::resolve_native_model;
use super::turn::ActiveInvocation;
use super::usage::{
    AntigravityUsageBucket, AntigravityUsageData, AntigravityUsageGroup, normalize_usage,
    reset_time_text,
};
use forge_provider_api::{ProviderError, ProviderOperation};
use std::sync::Arc;
use std::sync::atomic::Ordering;

/// Preserve reported quota while omitting placeholders and ambiguous membership.
#[test]
fn usage_ignores_antigravity_epoch_reset_placeholder() {
    let bucket = |window: &str, reset_time| AntigravityUsageBucket {
        id: window.into(),
        name: window.into(),
        window: window.into(),
        remaining_fraction: Some(0.75),
        reset_time,
    };
    let group = |members: &str, buckets| AntigravityUsageGroup {
        name: members.into(),
        description: Some(format!("Models within this group: {members}")),
        buckets,
    };
    let non_text_reset =
        reset_time_text(serde::de::value::U64Deserializer::<serde::de::value::Error>::new(0))
            .unwrap();
    let data = || AntigravityUsageData {
        groups: vec![
            group(
                "Gemini 4 Neon, Gemini 4 Carbon",
                vec![
                    bucket("weekly", Some("1970-01-01T00:00:00Z".into())),
                    bucket("5h", Some("2026-01-01T00:00:00Z".into())),
                ],
            ),
            group(
                "Gemini 4 Neon Plus, Shared",
                vec![bucket("5h", non_text_reset.clone())],
            ),
            group("Shared", vec![]),
        ],
    };
    let usage = normalize_usage(data(), Some("Pro"), Some("Gemini 4 Neon"));
    assert_eq!(usage.plan.as_deref(), Some("Pro"));
    assert!(usage.groups[0].active);
    assert!(!usage.groups[1].active);
    assert_eq!(usage.groups[0].windows[0].remaining_fraction, Some(0.75));
    assert_eq!(usage.groups[0].windows[0].resets_at, None);
    assert_eq!(usage.groups[0].windows[1].resets_at, Some(1_767_225_600));
    assert_eq!(usage.groups[1].windows[0].resets_at, None);
    let ambiguous = normalize_usage(data(), None, Some("Shared"));
    assert!(ambiguous.groups.iter().all(|group| !group.active));
}

/// Restore the opening effort on reset and let the CLI choose effort on a model switch.
#[test]
fn bundled_effort_default_uses_the_opening_model() {
    use forge_provider_api::{ModelSelection, ReasoningSelection};

    let initial = ModelSelection {
        model: Some("neon".to_owned()),
        reasoning: ReasoningSelection::Level("xhigh".to_owned()),
        ..Default::default()
    };
    let catalog = crate::models::family_catalog(
        &["neon-xhigh", "flash-low", "flash-high", "orchestrator"],
        &["neon", "flash", "orchestrator"],
        &["xhigh"],
    );
    let models = crate::models::decode_model_catalog(&catalog, false);
    for model in ["flash", "orchestrator"] {
        let requested = ModelSelection {
            model: Some(model.to_owned()),
            ..Default::default()
        };
        assert_eq!(
            resolve_native_model(&initial, &requested, &initial, &models).unwrap(),
            requested
        );
    }
    let reset =
        resolve_native_model(&initial, &ModelSelection::default(), &initial, &models).unwrap();
    assert_eq!(reset.model, initial.model);
    assert_eq!(reset.reasoning, initial.reasoning);
}

/// Create a fresh bounded host operation whose dropped cancellation source stays inert.
fn operation_context() -> forge_provider_api::OperationContext {
    let (_, cancellation) = forge_provider_api::OperationCancellation::channel();
    forge_provider_api::OperationContext::new(
        forge_provider_api::OperationId::new(uuid::Uuid::new_v4().to_string()).unwrap(),
        std::time::Duration::from_secs(10),
        cancellation,
    )
    .unwrap()
}

/// Fence a published invocation's next send before close waits for queued preparation.
#[tokio::test]
async fn close_stops_the_active_prompt_before_waiting_for_queued_requests() {
    let (_fixture, provider, opened) = crate::support::provider_fixture("ok", "").await;
    let binding_id = &opened.binding.id;
    let binding = provider
        .binding(binding_id, ProviderOperation::ThreadClose)
        .unwrap();
    let scope = forge_provider_api::InvocationScope::new(binding.binding.thread_id.clone(), "active");
    let cancellation = Arc::new(crate::transport::PromptCancellation::default());
    let settlement = binding.settlements.reserve(&scope, Vec::new()).unwrap();
    *binding.active.lock().unwrap() =
        Some(ActiveInvocation::new(scope.clone(), cancellation.clone()));
    let queued_scope = forge_provider_api::InvocationScope::new(binding.binding.thread_id.clone(), "queued");
    let pending =
        provider
            .pending_inputs
            .register(binding_id, &queued_scope, operation_context().id());

    let mut close = Box::pin(provider.close_thread(binding_id));
    assert!(futures_util::poll!(&mut close).is_pending());
    assert!(pending.is_cancelled());
    assert!(cancellation.token.is_cancelled());
    assert!(!binding.native.callbacks().is_admitting());

    // A force-collected transport can still leave the active prompt's delivery uncertain.
    settlement.complete(
        Err(ProviderError::Execution(
            forge_provider_api::ExecutionError::new(
                forge_provider_api::lifecycle::ExecutionErrorKind::EventStreamClosed,
            ),
        )),
        Default::default(),
    );
    drop(pending);
    close.await.unwrap();
    assert!(binding.history_released.load(Ordering::Acquire));
    let error = settlement
        .wait()
        .await
        .expect_err("the disconnected binding rejects settlement");
    let ProviderError::Execution(observation) = error else {
        panic!("settlement reports observation failure");
    };
    assert_eq!(
        observation.kind(),
        forge_provider_api::lifecycle::ExecutionErrorKind::EventStreamClosed
    );
}
