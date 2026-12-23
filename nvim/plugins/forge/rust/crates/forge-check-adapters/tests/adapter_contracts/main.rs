mod diagnostics;
mod format;
mod run;
mod watchdog;

use forge_checks::adapter::{AdapterConfig, RustNextestOptions};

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
