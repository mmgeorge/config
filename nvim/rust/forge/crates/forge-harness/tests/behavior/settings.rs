use forge_harness::settings::SettingsStore;

/// Check that concurrent provider patches preserve unmodified preferences.
#[test]
fn provider_patch_preserves_other_preferences_and_rejects_stale_writers() {
    let fixture = tempfile::tempdir().unwrap();
    let mut first = SettingsStore::open(fixture.path()).unwrap();
    let mut second = SettingsStore::open(fixture.path()).unwrap();
    first
        .save_provider(
            0,
            "fixture-gamma",
            &serde_json::json!({"model":"haiku","effort":"low"}),
        )
        .unwrap();
    assert!(
        second
            .save_provider(0, "fixture-gamma", &serde_json::json!({"model":"other"}))
            .is_err()
    );
    second
        .save_provider(1, "fixture-gamma", &serde_json::json!({"effort":"high"}))
        .unwrap();
    let snapshot = first.get("workspace", "session", "fixture-gamma").unwrap();
    assert_eq!(snapshot.revision, 2);
    assert_eq!(
        snapshot.provider,
        serde_json::json!({"model":"haiku","effort":"high"})
    );
    assert!(
        first
            .get("workspace", "session", "fixture-delta")
            .unwrap()
            .provider
            .is_null()
    );
    first
        .save_provider(2, "fixture-gamma", &serde_json::json!({"effort":null}))
        .unwrap();
    assert_eq!(
        first
            .get("workspace", "session", "fixture-gamma")
            .unwrap()
            .provider,
        serde_json::json!({"model":"haiku"})
    );
}
