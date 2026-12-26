use super::configure::resolve_native_model;
use super::usage::{
    AntigravityUsageBucket, AntigravityUsageData, AntigravityUsageGroup, normalize_usage,
    reset_time_text,
};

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
