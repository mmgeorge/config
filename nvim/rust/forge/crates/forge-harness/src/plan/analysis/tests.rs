use super::*;
use crate::plan::resolution_deadline::{LIMIT, ResolutionDeadline};
use forge_plan::analysis::index;

#[tokio::test]
async fn worker_reuses_only_matching_inputs_and_reports_hits() -> Result<()> {
    let root = tempfile::tempdir()?;
    let trace = Arc::new(crate::trace::open(root.path())?);
    trace.configure(forge_trace::LogLevel::Trace)?;
    let cache = Arc::new(PlanAnalysisCache::new(
        trace.clone(),
        "session".into(),
        None,
    ));
    let path = "lib.rs";
    let text = "pub fn original();\n";
    let first = cache.clone().run(|| index(path, text))?;
    let second = cache
        .clone()
        .scope(async {
            ResolutionDeadline::new(LIMIT)
                .process(move || index(path, text))
                .await
        })
        .await?;
    assert!(Arc::ptr_eq(&first, &second));
    let changed = cache.clone().run(|| index(path, "pub fn changed();\n"))?;
    assert!(!Arc::ptr_eq(&first, &changed));
    assert_eq!(changed.symbol[0].name, "changed");
    let other = Arc::new(PlanAnalysisCache::default()).run(|| index(path, text))?;
    assert!(!Arc::ptr_eq(&first, &other));

    trace.flush()?;
    let log = std::fs::read_to_string(trace.session_status("session").path)?;
    assert!(!log.contains("pub fn original"));
    let events = log
        .lines()
        .map(serde_json::from_str::<serde_json::Value>)
        .collect::<Result<Vec<_>, _>>()?;
    let hits = events
        .iter()
        .filter(|row| row["event"] == "plan.cache.lookup")
        .map(forge_trace::inspection_record)
        .map(|row| row["payload"]["cached"].as_bool().unwrap())
        .collect::<Vec<_>>();
    assert_eq!(hits, [false, true, false]);
    Ok(())
}

#[test]
fn capture_and_status_share_draft_bytes_but_freshness_rechecks_the_file() -> Result<()> {
    use crate::plan::{PlanAuthoringScope, PlanFileStore};
    let root = tempfile::tempdir()?;
    crate::checks::configure_fixture(root.path());
    std::fs::write(root.path().join("source.rs"), "pub fn first() {}")?;
    let files = Arc::new(PlanFileStore::new(
        root.path().join("storage"),
        root.path(),
    )?);
    let id = files
        .prepare_entry("session", "Capture.".into(), None, 1)?
        .record
        .id;
    let scope = PlanAuthoringScope::new(
        files.clone(),
        "session".into(),
        id,
        crate::session::WriteScope::Workspace,
        Some(80),
    );
    files.analysis.clone().run(|| {
        let proposal = scope.prepare_capture("source.rs")?()?;
        assert!(scope.status()?.contains("files/source.rs (unchanged)"));
        let (_, snapshot) = scope.snapshot()?;
        assert_eq!(files.analysis.objects.lock().unwrap().values.len(), 1);
        std::fs::write(&proposal, "pub fn replacement();\n")?;
        assert!(
            files
                .authoring_require_current("session", &snapshot)
                .is_err()
        );
        assert!(scope.status()?.contains("files/source.rs (modified)"));
        let moved = proposal.with_file_name("added.rs");
        std::fs::rename(&proposal, &moved)?;
        let status = scope.status()?;
        assert!(status.contains("files/added.rs (addition)"));
        assert!(status.contains("files/source.rs (deletion)"));
        assert!(
            files
                .authoring_require_current("session", &snapshot)
                .is_err()
        );
        std::fs::remove_file(moved)?;
        assert!(scope.status()?.contains("files/source.rs (deletion)"));
        Ok(())
    })
}

#[test]
fn draft_read_detects_replacement_and_missing_file() -> Result<()> {
    let root = tempfile::tempdir()?;
    let path = root.path().join("source.rs");
    let cache = PlanAnalysisCache::default();
    std::fs::write(&path, "old")?;
    assert_eq!(cache.read_draft(&path)?, "old");
    assert_eq!(cache.read_draft(&path)?, "old");
    let other = root.path().join("replacement.rs");
    std::fs::write(&other, "new")?;
    std::fs::rename(other, &path)?;
    assert_eq!(cache.read_draft(&path)?, "new");
    std::fs::remove_file(&path)?;
    assert!(cache.read_draft(&path).is_err());
    Ok(())
}
