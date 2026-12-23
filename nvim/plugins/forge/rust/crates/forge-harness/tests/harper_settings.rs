use forge_harness::{error::Result, harper_settings::Request};

#[test]
fn disabling_a_rule_preserves_unrelated_settings_and_comments() -> Result<()> {
    let directory = tempfile::tempdir()?;
    let path = directory.path().join("config.toml");
    let source = "[workflow]\nvalue = true # Keep this setting\n\n[harper.linters]\nGardenRule = true # Keep this explanation\n";
    std::fs::write(&path, source)?;
    let request: Request = serde_json::from_value(serde_json::json!({
        "directory": directory.path(),
        "disable": "GardenRule",
    }))?;

    let linters = request.apply()?;

    assert_eq!(linters.get("GardenRule"), Some(&false));
    assert_eq!(
        std::fs::read_to_string(path)?,
        source.replace("GardenRule = true", "GardenRule = false")
    );
    Ok(())
}
