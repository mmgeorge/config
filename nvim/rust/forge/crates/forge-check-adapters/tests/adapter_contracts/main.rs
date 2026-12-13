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
    let entries = catalog();
    assert_eq!(entries.len(), 4);
    let supports = |kind, category| {
        entries
            .iter()
            .find(|entry| entry.kind == kind)
            .unwrap()
            .categories
            .contains(&category)
    };
    for category in [
        CheckCategory::TypeCheck,
        CheckCategory::Test,
        CheckCategory::Format,
        CheckCategory::Lint,
        CheckCategory::Build,
        CheckCategory::Custom,
    ] {
        assert_eq!(
            build(&config, category).is_ok(),
            supports("script", category)
        );
        assert_eq!(
            build(
                &AdapterConfig::RustNextest(RustNextestOptions::default()),
                category
            )
            .is_ok(),
            supports("rust_nextest", category)
        );
        assert_eq!(
            build(
                &AdapterConfig::RustFormat(RustFormatOptions::default()),
                category
            )
            .is_ok(),
            supports("rust_format", category)
        );
        assert_eq!(
            build(&AdapterConfig::Vitest, category).is_ok(),
            supports("vitest", category)
        );
    }
}
