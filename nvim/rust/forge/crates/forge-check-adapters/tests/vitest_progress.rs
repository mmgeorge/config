use std::{path::Path, process::Command};

/// Exercise the bundled reporter against Vitest lifecycle callbacks without installing a package.
#[test]
fn vitest_reports_total_before_first_case_runs() -> Result<(), Box<dyn std::error::Error>> {
    let directory = tempfile::Builder::new().prefix("fv").tempdir()?;
    let fixture = Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/fixtures/vitest-progress.mjs");
    let output = Command::new("node")
        .arg(fixture)
        .arg(directory.path())
        .output()?;
    assert!(
        output.status.success(),
        "{}",
        String::from_utf8_lossy(&output.stderr)
    );
    Ok(())
}
