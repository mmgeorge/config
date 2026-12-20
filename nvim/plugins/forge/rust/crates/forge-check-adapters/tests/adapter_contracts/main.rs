mod diagnostics;
mod format;
mod run;
mod watchdog;

use forge_check_adapters::{build, catalog};
use forge_checks::{
    CheckCategory,
    adapter::{AdapterConfig, RustFormatOptions, RustNextestOptions, ScriptAdapterConfig},
};
/// Show the actual executable and fixed arguments during check review.
#[test]
fn nextest_preview_uses_the_configured_launcher() {
    let options = RustNextestOptions {
        nextest_command: Some(vec!["cargo".into(), "tasks".into(), "test".into()]),
        ..Default::default()
    };
    assert_eq!(
        AdapterConfig::RustNextest(options).display(),
        "cargo tasks test"
    );
}

/// Keep configuration validation, runtime construction, and published categories in agreement.
#[test]
fn published_categories_match_constructible_contracts() {
    let config = AdapterConfig::Script(ScriptAdapterConfig {
        command: vec!["nu".into(), "--stdin".into(), "adapter.nu".into()],
    });
    let adapters = [
        ("script", config),
        ("rust_build", AdapterConfig::RustBuild(Default::default())),
        ("rust_check", AdapterConfig::RustCheck(Default::default())),
        ("rust_clippy", AdapterConfig::RustClippy(Default::default())),
        (
            "rust_nextest",
            AdapterConfig::RustNextest(RustNextestOptions::default()),
        ),
        (
            "rust_format",
            AdapterConfig::RustFormat(RustFormatOptions::default()),
        ),
        ("vitest", AdapterConfig::Vitest),
    ];
    let entries = catalog();
    assert_eq!(entries.len(), adapters.len());
    for category in [
        CheckCategory::TypeCheck,
        CheckCategory::Test,
        CheckCategory::Format,
        CheckCategory::Lint,
        CheckCategory::Build,
        CheckCategory::Custom,
    ] {
        for (kind, config) in &adapters {
            let entry = entries.iter().find(|entry| entry.kind == *kind).unwrap();
            assert_eq!(
                build(config, category).is_ok(),
                entry.categories.contains(&category),
                "{kind} {category:?}"
            );
        }
    }
}
