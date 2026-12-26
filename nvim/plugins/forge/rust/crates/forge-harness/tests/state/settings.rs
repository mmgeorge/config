use forge_harness::error::Result;
use forge_harness::settings::SettingsStore;

#[test]
fn incompatible_settings_report_their_cause_without_reset() -> Result<()> {
    let root = tempfile::tempdir()?;
    let store = SettingsStore::open(root.path())?;
    let path = root.path().join("config.toml");
    let invalid = "[settings]\nstatus_thoughts = 'invalid'";
    std::fs::write(&path, invalid)?;
    let error = store.get("workspace", "session", "mock").unwrap_err();
    assert!(error.to_string().contains("config.toml"), "{error}");
    assert_eq!(std::fs::read_to_string(path)?, invalid);
    Ok(())
}
