use super::*;
#[test]
fn proposal_miss_retries_and_behavior_edits_reuse_declarations() -> Result<()> {
    let cache = Arc::new(PlanAnalysisCache::default());
    cache.run(|| {
        let path = "lib.rs";
        let text = "pub fn example();\n";
        assert!(proposal(path, text, || anyhow::bail!("failed parse")).is_err());
        let first = crate::calls::parse(path, text)?;
        let repeated = proposal(path, text, || anyhow::bail!("unexpected miss"))?;
        assert_eq!(first, repeated);
        let edited = crate::calls::parse(path, "pub fn example();\nAlgorithm\n  return 1\n")?;
        assert_eq!(first.0, edited.0);
        assert_ne!(first.1, edited.1);
        assert!(Arc::ptr_eq(
            &index(path, &first.0)?,
            &index(path, &edited.0)?
        ));
        Ok(())
    })
}

#[test]
fn exposure_rechecks_missing_and_transitive_sources() -> Result<()> {
    let root = tempfile::tempdir()?;
    let cache = Arc::new(PlanAnalysisCache::default());
    let sources = std::cell::RefCell::new(BTreeMap::<String, String>::new());
    let inspect = || {
        cache.clone().run(|| {
            crate::conformance::contract_from(
                root.path(),
                "src/outer/item.rs",
                "pub fn run();\n",
                &|path| Ok(sources.borrow().get(path).cloned()),
            )
        })
    };
    let empty = inspect()?;
    sources
        .borrow_mut()
        .insert("unrelated.rs".into(), "fn other() {}".into());
    assert!(Arc::ptr_eq(&empty, &inspect()?));
    sources
        .borrow_mut()
        .insert("Cargo.toml".into(), "[package]\nname='sample'\n".into());
    sources
        .borrow_mut()
        .insert("src/lib.rs".into(), "pub mod outer;".into());
    let rooted = inspect()?;
    assert!(!Arc::ptr_eq(&empty, &rooted));
    sources
        .borrow_mut()
        .insert("src/outer.rs".into(), "pub mod item;".into());
    let exported = inspect()?;
    assert!(!Arc::ptr_eq(&rooted, &exported));
    assert!(Arc::ptr_eq(&exported, &inspect()?));
    sources
        .borrow_mut()
        .insert("src/lib.rs".into(), "mod outer;".into());
    assert!(!Arc::ptr_eq(&exported, &inspect()?));
    sources.borrow_mut().remove("src/outer.rs");
    assert!(!Arc::ptr_eq(&exported, &inspect()?));
    Ok(())
}

#[test]
fn presentation_matches_ordered_behavior_and_broker() -> Result<()> {
    use crate::calls::{parse, present};
    let path = "lib.rs";
    let (text, calls) = parse(path, "pub fn example();\nAlgorithm\n  return 1\n")?;
    let (_, changed) = parse(path, "pub fn example();\nAlgorithm\n  return 2\n")?;
    let cold = present(path, &text, &calls)?;
    let cache = Arc::new(PlanAnalysisCache::default());
    let first = cache.clone().run(|| present(path, &text, &calls))?;
    assert_eq!(first.plain, cold.plain);
    assert_eq!(first.declaration_row, cold.declaration_row);
    assert!(Arc::ptr_eq(
        &first,
        &cache.clone().run(|| present(path, &text, &calls))?
    ));
    let second = cache.clone().run(|| present(path, &text, &changed))?;
    assert_ne!(first.declaration.text, second.declaration.text);
    assert!(Arc::ptr_eq(
        &first,
        &cache.run(|| present(path, &text, &calls))?
    ));
    let other = Arc::new(PlanAnalysisCache::default()).run(|| present(path, &text, &calls))?;
    assert!(!Arc::ptr_eq(&first, &other));
    Ok(())
}

#[test]
fn same_path_and_different_formatting_widths_do_not_alias() -> Result<()> {
    let source = "pub fn example(first: String, second: String, third: String) {}";
    let narrow = formatted("src/lib.rs", source, 40)?;
    let wide = formatted("src/lib.rs", source, 120)?;
    Arc::new(PlanAnalysisCache::default()).run(|| {
        assert_eq!(formatted("src/lib.rs", source, 40)?, narrow);
        assert_eq!(formatted("src/lib.rs", source, 120)?, wide);
        Ok(())
    })
}

#[test]
fn brokers_share_only_file_local_results_across_revisions() -> Result<()> {
    let diff = forge_diff::engine::DiffEngine::new(forge_diff::cache::CacheLimits::default(), 1);
    let broker = || {
        Arc::new(PlanAnalysisCache {
            runtime: Some(diff.source_analysis()),
            ..Default::default()
        })
    };
    let first = broker();
    let second = broker();
    let text = "use crate::Thing as Alias;\npub fn café(input: Alias);\n";
    let resolve = |cache: Arc<PlanAnalysisCache>, path: &str| {
        cache.run(|| -> Result<_> {
            Ok((
                index(path, text)?,
                callables(path, text)?,
                contract(path, text)?,
            ))
        })
    };
    let baseline = resolve(first.clone(), "a.rs")?;
    let changed = first.clone().run(|| index("a.rs", "pub fn changed();"))?;
    assert!(!Arc::ptr_eq(&baseline.0, &changed));
    let other = resolve(second.clone(), "b.rs")?;
    assert!(Arc::ptr_eq(&baseline.0, &other.0));
    assert!(Arc::ptr_eq(&baseline.1, &other.1));
    assert!(Arc::ptr_eq(&baseline.2, &other.2));
    assert!(Arc::ptr_eq(&baseline.0, &resolve(first.clone(), "a.rs")?.0));
    assert!(!std::ptr::eq(&first.resolution, &second.resolution));
    assert!(!std::ptr::eq(&first.presentations, &second.presentations));
    Ok(())
}

#[test]
fn plan_repairs_never_authorize_invalid_repository_capture() -> Result<()> {
    let diff = forge_diff::engine::DiffEngine::new(forge_diff::cache::CacheLimits::default(), 1);
    let cache = Arc::new(PlanAnalysisCache {
        runtime: Some(diff.source_analysis()),
        ..Default::default()
    });
    cache.run(|| {
        let path = "layer.ts";
        let source = "export class Layer { @property({ apply(value) { return value } }) label: string = 'x'; }";
        let plan = overview(path, source)?;
        assert!(overview(path, &plan).is_err());
        let validated = validated(path, &plan)?;
        assert_eq!(validated, *plan);
        assert!(!index(path, &plan)?.incomplete);
        assert!(overview(path, &plan).is_err());
        assert!(Arc::ptr_eq(&plan, &overview(path, source)?));
        Ok(())
    })
}
