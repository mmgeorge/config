use super::*;
use crate::plan::resolution_deadline::{LIMIT, ResolutionDeadline};

#[tokio::test]
async fn worker_reuses_only_matching_inputs_and_reports_hits() -> Result<()> {
    let root = tempfile::tempdir()?;
    let trace = Arc::new(TraceStore::open(root.path())?);
    trace.configure(crate::trace::LogLevel::Trace)?;
    let cache = Arc::new(DeclarationCache::new(trace.clone(), "session".into()));
    let path = "lib.rs";
    let text = "pub fn original();\n";
    let first = cache.clone().run(|| index(path, text))?;
    let second = cache.clone().scope(async {
        ResolutionDeadline::new(LIMIT).process(move || index(path, text)).await
    }).await?;
    assert!(Arc::ptr_eq(&first, &second));
    let changed = cache.clone().run(|| index(path, "pub fn changed();\n"))?;
    assert!(!Arc::ptr_eq(&first, &changed));
    assert_eq!(changed.symbol[0].name, "changed");
    let other = Arc::new(DeclarationCache::default()).run(|| index(path, text))?;
    assert!(!Arc::ptr_eq(&first, &other));

    trace.flush()?;
    let log = std::fs::read_to_string(trace.session_status("session").path)?;
    assert!(!log.contains("pub fn original"));
    let events = log.lines().map(serde_json::from_str::<serde_json::Value>)
        .collect::<Result<Vec<_>, _>>()?;
    let hits = events.iter().filter(|row| row["event"] == "plan.cache.lookup")
        .map(crate::trace::inspection_record)
        .map(|row| row["payload"]["cached"].as_bool().unwrap())
        .collect::<Vec<_>>();
    assert_eq!(hits, [false, true, false]);
    Ok(())
}

#[test]
fn proposal_miss_retries_and_behavior_edits_reuse_declarations() -> Result<()> {
    let cache = Arc::new(DeclarationCache::default());
    cache.run(|| {
        let path = "lib.rs";
        let text = "pub fn example();\n";
        assert!(proposal(path, text, || anyhow::bail!("failed parse")).is_err());
        let first = crate::plan::calls::parse(path, text)?;
        let repeated = proposal(path, text, || anyhow::bail!("unexpected miss"))?;
        assert_eq!(first, repeated);
        let edited = crate::plan::calls::parse(path, "pub fn example();\nAlgorithm\n  return 1\n")?;
        assert_eq!(first.0, edited.0);
        assert_ne!(first.1, edited.1);
        assert!(Arc::ptr_eq(&index(path, &first.0)?, &index(path, &edited.0)?));
        Ok(())
    })
}

#[test]
fn capture_and_status_share_draft_bytes_but_freshness_rechecks_the_file() -> Result<()> {
    use crate::plan::{PlanAuthoringScope, PlanFileStore};
    let root = tempfile::tempdir()?;
    crate::checks::configure_fixture(root.path());
    std::fs::write(root.path().join("source.rs"), "pub fn first() {}")?;
    let files = Arc::new(PlanFileStore::new(root.path().join("storage"), root.path())?);
    let id = files.prepare_entry("session", "Capture.".into(), None, 1)?.record.id;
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
        assert!(files.authoring_require_current("session", &snapshot).is_err());
        assert!(scope.status()?.contains("files/source.rs (modified)"));
        std::fs::remove_file(&proposal)?;
        assert!(scope.status()?.contains("files/source.rs (deletion)"));
        Ok(())
    })
}

#[test]
fn draft_read_detects_replacement_and_missing_file() -> Result<()> {
    let root = tempfile::tempdir()?;
    let path = root.path().join("source.rs");
    let cache = DeclarationCache::default();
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

#[test]
fn same_path_and_different_formatting_widths_do_not_alias() -> Result<()> {
    let source = "pub fn example(first: String, second: String, third: String) {}";
    let narrow = formatted("src/lib.rs", source, 40)?;
    let wide = formatted("src/lib.rs", source, 120)?;
    Arc::new(DeclarationCache::default()).run(|| {
        assert_eq!(formatted("src/lib.rs", source, 40)?, narrow);
        assert_eq!(formatted("src/lib.rs", source, 120)?, wide);
        Ok(())
    })
}
