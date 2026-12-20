use std::future::Future;
use std::pin::Pin;
use std::sync::{Arc, Mutex};
use std::sync::atomic::{AtomicBool, Ordering};

use forge_diff::cache::{AnalysisStore, CacheLimits};
use forge_diff::comparison::{
    CachePolicy, Comparison, ComparisonError, Diff, DiffOptions, Location,
    MatchingMode, MatchingScope, Relationship,
};
use forge_diff::engine::DiffEngine;
use forge_diff::source::{
    Document, DocumentId, DocumentPair, DocumentProvider, LoadError, PairId, Snapshot,
};
use forge_syntax::profile::{Measurement, Outcome, ProfileSink};
use forge_syntax::source::{Representation, SourceSide, SourceVersion};
use forge_syntax::syntax::{SourceAnalysis, SyntaxLanguage};
use forge_syntax::workers::{AnalysisPool, PoolLimits, WorkPriority::Visible};

const ID: PairId = PairId(0);
const DOC: DocumentId = DocumentId(0);
const MEMBERS: (PairId, DocumentPair) = (ID, DocumentPair::Both(DOC, DOC));

#[derive(Default)]
struct Measurements {
    disabled: AtomicBool,
    events: Mutex<Vec<Measurement>>,
}

impl ProfileSink for Measurements {
    fn enabled(&self) -> bool { !self.disabled.load(Ordering::Relaxed) }
    fn record(&self, event: Measurement) { self.events.lock().unwrap().push(event); }
}

impl Measurements {
    fn drain(&self) -> Vec<Measurement> {
        std::mem::take(&mut *self.events.lock().unwrap())
    }
}

struct Reader {
    calls: Mutex<Vec<DocumentId>>,
    result: Result<SourceVersion, LoadError>,
}

impl DocumentProvider for Reader {
    fn load(&self, id: DocumentId) -> Pin<Box<dyn Future<Output = Result<SourceVersion, LoadError>> + Send + '_>> {
        self.calls.lock().unwrap().push(id);
        Box::pin(std::future::ready(self.result.clone()))
    }
}

fn service(limits: CacheLimits) -> (Arc<DiffEngine>, Arc<Measurements>) {
    let measurements = Arc::new(Measurements::default());
    let pool = Arc::new(AnalysisPool::new(PoolLimits { workers: 2, jobs: 4 }).with_profiler(measurements.clone()));
    let engine = DiffEngine::new(Arc::new(AnalysisStore::new(limits)), SourceAnalysis::new(pool.clone()), pool, 4);
    (engine, measurements)
}

fn source(text: &str) -> SourceVersion {
    SourceVersion::new(text.as_bytes().to_vec(), Representation::Raw).unwrap()
}

fn rust(text: &str) -> Document {
    Document::from_text(text, Some(SyntaxLanguage::Rust)).unwrap()
}

fn snapshot(text: &str) -> Snapshot {
    Snapshot::new(vec![(DOC, rust(text))], None).unwrap()
}

fn request(engine: &Arc<DiffEngine>, before: &str, after: &str) -> Comparison {
    engine.prepare(snapshot(before), snapshot(after), vec![MEMBERS], DiffOptions::default()).unwrap()
}

fn equivalent(a: &Diff, b: &Diff) {
    assert_eq!(a.scope(), b.scope());
    assert_eq!(a.locations(), b.locations());
    assert_eq!(a.matches(), b.matches());
    assert_eq!(a.relationships(), b.relationships());
    assert_eq!(a.spans(), b.spans());
    for &id in a.scope().keys() {
        assert_eq!(a.document(id).unwrap().hunks(), b.document(id).unwrap().hunks());
    }
}

#[tokio::test]
async fn compare_unsaved_buffers() {
    let (engine, _) = service(Default::default());
    let mut before = Document::from_text("before\ncolor = blue\nafter\n", None).unwrap();
    let mut after = Document::from_text("before\ncolor = green\nafter\n", None).unwrap();
    before.path = Some(Arc::new("a.txt".into()));
    after.path = Some(Arc::new("renamed.txt".into()));
    let diff = engine.compare_documents(before, after, Default::default()).await.unwrap();
    assert_eq!(diff.document(ID).unwrap().hunks()[0].old_lines, 1..2);
    let location = Location { side: SourceSide::Old, document: DOC, bytes: 15..19 };
    assert!(diff.counterparts(&location).any(|other| other.side == SourceSide::New && other.bytes.contains(&15)));
    assert!(diff.handle(ID).unwrap().replacement(0).is_some());
}

#[tokio::test]
async fn deferred_loading_obeys_pair_scope() {
    let (engine, _) = service(Default::default());
    let reader = Arc::new(Reader { calls: Mutex::new(Vec::new()), result: Ok(source("old")) });
    let deferred = || Document::deferred(Some(source("old").identity()), None);
    assert!(Snapshot::new(vec![(DOC, deferred())], None).is_err());
    let other = DocumentId(2);
    let before = Snapshot::new(vec![(DOC, deferred()), (other, deferred())], Some(reader.clone())).unwrap();
    let after = Snapshot::new(vec![(DOC, rust("")), (other, rust(""))], None).unwrap();
    assert!(engine.prepare(before.clone(), after.clone(), vec![MEMBERS, MEMBERS], Default::default()).is_err());
    let pairs = vec![MEMBERS, (PairId(2), DocumentPair::Deleted(other)), (PairId(3), DocumentPair::Created(other))];
    let comparison = engine.prepare(before, after, pairs, Default::default()).unwrap();
    assert_eq!(comparison.documents().len(), 3);
    assert!(comparison.analyze(&[ID, PairId(9)], Visible).await.is_err());
    assert!(reader.calls.lock().unwrap().is_empty());
    let diff = comparison.analyze(&[ID], Visible).await.unwrap();
    assert_eq!(diff.scope().len(), 1);
    assert_eq!(*reader.calls.lock().unwrap(), vec![DOC]);
    let added = comparison.analyze(&[PairId(3)], Visible).await.unwrap();
    assert!(added.document(PairId(3)).unwrap().source().side(SourceSide::Old).is_none());
    assert_eq!(*reader.calls.lock().unwrap(), vec![DOC]);
    let removed = comparison.analyze(&[PairId(2)], Visible).await.unwrap();
    assert!(removed.document(PairId(2)).unwrap().source().side(SourceSide::New).is_none());
    assert_eq!(*reader.calls.lock().unwrap(), vec![DOC, other]);
}

#[tokio::test]
async fn stale_reader_never_publishes() {
    let (engine, profile) = service(Default::default());
    for result in [Ok(source("wrong")), Err(LoadError::Stale), Err(LoadError::Unavailable("denied".into()))] {
        let reader = Arc::new(Reader { calls: Mutex::new(Vec::new()), result });
        let before = Snapshot::new(vec![(DOC, Document::deferred(Some(source("old").identity()), None))], Some(reader)).unwrap();
        let comparison = engine.prepare(before, snapshot("new"), vec![MEMBERS], Default::default()).unwrap();
        assert!(matches!(comparison.analyze(&[ID], Visible).await, Err(ComparisonError::Load(LoadError::Stale | LoadError::Unavailable(_)))));
        assert_eq!(engine.usage().cache.cached_entries, 0);
        assert!(profile.drain().iter().any(|m| m.phase == "comparison.request" && m.outcome == Outcome::Failed));
    }
    assert!(request(&engine, "old", "new").analyze(&[ID], Visible).await.is_ok());
}

#[tokio::test]
async fn shared_work_and_eviction() {
    let (engine, profile) = service(CacheLimits { entries: 1, ..Default::default() });
    let comparison = request(&engine, "fn a() {}", "fn b() {}");
    let (first, second) = tokio::join!(comparison.analyze(&[ID], Visible), comparison.analyze(&[ID], Visible));
    let first = first.unwrap();
    equivalent(&first, &second.unwrap());
    assert_eq!(profile.drain().iter().filter(|event| event.phase == "comparison.exact").count(), 1);
    let second = request(&engine, "try", "again").analyze(&[ID], Visible).await.unwrap();
    assert_eq!(engine.usage().cache.admitted_entries, 2);
    assert_eq!(engine.usage().cache.cached_entries, 0);
    assert_eq!(first.document(ID).unwrap().source().old().text(), "fn a() {}");
    drop((first, second));
    assert_eq!(engine.usage().cache.admitted_entries, 0);
}

#[tokio::test]
async fn transient_comparison_shares_without_retaining() {
    let (engine, _) = service(CacheLimits { entries: 1, ..Default::default() });
    let comparison = request(&engine, "first", "second");
    let transient = comparison.clone().with_cache_policy(CachePolicy::Transient);
    let cold = transient.analyze(&[ID], Visible).await.unwrap();
    assert_eq!(engine.usage().cache.cached_entries, 0);
    assert!(engine.usage().cache.bytes.source > 0);
    drop(cold);
    let retained = comparison.analyze(&[ID], Visible).await.unwrap();
    let shared = transient.analyze(&[ID], Visible).await.unwrap();
    assert!(std::ptr::eq(retained.document(ID).unwrap(), shared.document(ID).unwrap()));
    let other = request(&engine, "alpha", "beta").with_cache_policy(CachePolicy::Transient);
    drop(other.analyze(&[ID], Visible).await.unwrap());
    assert_eq!(engine.usage().cache.cached_entries, 1);
    assert_eq!(engine.usage().cache.admitted_entries, 1);
}

#[tokio::test]
async fn only_live_retaining_interest_publishes() {
    for cancel_retaining in [false, true] {
        let metrics = Arc::new(Measurements::default());
        let pool = Arc::new(AnalysisPool::new(PoolLimits { workers: 1, jobs: 2 }).with_profiler(metrics.clone()));
        let engine = DiffEngine::new(Arc::new(AnalysisStore::new(Default::default())),
            SourceAnalysis::new(pool.clone()), pool.clone(), 2);
        let (release, held) = std::sync::mpsc::channel();
        let (entered, started) = tokio::sync::oneshot::channel();
        let blocker = pool.submit(Visible, forge_syntax::workers::WorkBudget::new(0, None), move |_| {
            entered.send(()).unwrap();
            let _ = held.recv();
        }).unwrap();
        started.await.unwrap();
        let comparison = request(&engine, "fn a() {}", "fn b() {}");
        let transient = comparison.clone().with_cache_policy(CachePolicy::Transient);
        let mut first = Box::pin(transient.analyze(&[ID], Visible));
        let mut second = Box::pin(comparison.analyze(&[ID], Visible));
        for pending in [&mut first, &mut second] {
            tokio::select! {
                biased;
                _ = pending => panic!("the only worker is held"),
                _ = std::future::ready(()) => {}
            }
        }
        assert_eq!(engine.usage().active_jobs, 1);
        let remaining = if cancel_retaining {
            drop(second);
            first
        } else {
            drop(first);
            second
        };
        release.send(()).unwrap();
        blocker.completed().await;
        let result = remaining.await.unwrap();
        assert!(!result.document(ID).unwrap().hunks().is_empty());
        assert_eq!(engine.usage().cache.cached_entries, usize::from(!cancel_retaining));
        let events = metrics.drain();
        assert!(events.iter().any(|event| event.phase == "comparison.cache" && event.outcome == Outcome::Joined));
        assert!(events.iter().any(|event| event.phase == "comparison.wait" && event.outcome == Outcome::Cancelled));
    }
}

#[tokio::test]
async fn incremental_equals_fresh() {
    let (engine, _) = service(Default::default());
    let base = "fn f() { let x = 3; consume(x); }\n";
    let mut previous = request(&engine, base, base);
    for text in [
        "fn f() { let x = 4; consume(x); }\n",
        "fn f() { let x = 4; consume(x); }\nfn g() { let x = 4; consume(x); }\n",
        "fn f() { let x = 4; { let y = 5; consume(y); } consume(x); }\n",
        base,
    ] {
        let next = engine.update(&previous, snapshot(base), snapshot(text), vec![MEMBERS]).unwrap();
        let result = next.analyze(&[ID], Visible).await.unwrap();
        let (fresh, _) = service(Default::default());
        let reference = request(&fresh, base, text).analyze(&[ID], Visible).await.unwrap();
        equivalent(&result, &reference);
        previous = next;
    }
}

#[tokio::test]
async fn disjoint_scope_overlays() {
    let (engine, measurements) = service(Default::default());
    let body = "fn original() { work(); }\n";
    let after = Snapshot::new(vec![
        (DocumentId(1), rust("fn helper() { work(); }\n")),
        (DocumentId(2), rust("fn duplicate() { work(); }\n")),
    ], None).unwrap();
    let pairs = vec![(ID, DocumentPair::Deleted(DOC)),
        (PairId(1), DocumentPair::Created(DocumentId(1))),
        (PairId(2), DocumentPair::Created(DocumentId(2)))];
    let local = engine.prepare(snapshot(body), after.clone(), pairs.clone(), Default::default()).unwrap();
    let scope = engine.prepare(snapshot(body), after, pairs, DiffOptions {
        scope: MatchingScope::Snapshot, ..Default::default()
    }).unwrap();
    let subset = [ID, PairId(1)];
    assert!(local.analyze(&subset, Visible).await.unwrap().relationships().is_empty());
    assert!(!measurements.drain().iter().any(|event| event.phase == "relationships.cross_document"));
    let unique = scope.analyze(&subset, Visible).await.unwrap();
    assert!(measurements.drain().iter().any(|event| event.phase == "relationships.cross_document"));
    assert!(unique.relationships().iter().any(|link| matches!(link, Relationship::Move(a, b)
        if a.document == DOC && b.document == DocumentId(1))));
    assert!(unique.relationships().iter().any(|link| matches!(link, Relationship::Rename(_, _, _))));
    let full = scope.analyze(&[ID, PairId(1), PairId(2)], Visible).await.unwrap();
    assert!(full.relationships().is_empty());
    equivalent(&unique, &scope.analyze(&[PairId(1), ID], Visible).await.unwrap());
    assert!(local.analyze(&subset, Visible).await.unwrap().relationships().is_empty());
}

#[tokio::test]
async fn matching_is_independent_of_page_order() {
    let (engine, measurements) = service(Default::default());
    let diff = request(&engine, "a\nkeep\nb\n", "x\nkeep\ny\n").analyze(&[ID], Visible).await.unwrap();
    let rows = diff.handle(ID).unwrap();
    measurements.drain();
    let ordered: Vec<_> = (0..rows.hunks().len()).map(|i| rows.replacement(i)).collect();
    assert_eq!(ordered.len(), 2);
    for i in (0..ordered.len()).rev() {
        assert_eq!(rows.replacement(i), ordered[i]);
    }
    assert!(measurements.drain().is_empty());
}

#[tokio::test]
async fn single_literal_skips_stable_subtrees() {
    let (engine, measurements) = service(Default::default());
    let mut counts = Vec::new();
    let mut skipped = Vec::new();
    for count in [100, 200] {
        let before = (0..count).map(|i| format!("fn f{i}() -> i32 {{ 1 }}\n")).collect::<String>();
        let after = before.replace("f50() -> i32 { 1 }", "f50() -> i32 { 2 }");
        let result = request(&engine, &before, &after).analyze(&[ID], Visible).await.unwrap();
        assert_eq!(result.document(ID).unwrap().hunks()[0].old_lines, 50..51);
        let events = measurements.drain();
        let affected = events.iter().find(|m| m.phase == "comparison.affected").unwrap();
        assert!(affected.items > 0);
        assert_eq!(affected.bytes, 2);
        counts.push(affected.items);
        assert!(events.iter().any(|m| m.phase == "affected.dependencies" && m.items == 0));
        assert!(!events.iter().any(|m| m.phase == "affected.reference_index"));
        skipped.push(events.iter().find(|m| m.phase == "affected.skipped_units").unwrap().items);
        let stable = Location { side: SourceSide::Old, document: DOC, bytes: 0..2 };
        assert!(result.counterparts(&stable).any(|other| other.bytes.start == 0));
    }
    assert_eq!(counts[0], counts[1]);
    assert!(skipped[1] > skipped[0]);
}

#[tokio::test]
async fn dependency_expansion_reopens_only_required_scopes() {
    let (engine, measurements) = service(Default::default());
    let stable = "fn unrelated() { unrelated_call(); }\n";
    let before = format!("{stable}fn f(x: i32) {{ a(); consume(x); b(); }}\n");
    let after = format!("{stable}fn f(x: i32) {{ let x = 2; b(); consume(x); a(); }}\nfn extra() {{ consume(2); }}\n");
    let result = request(&engine, &before, &after).analyze(&[ID], Visible).await.unwrap();
    let (cold, _) = service(Default::default());
    equivalent(&result, &request(&cold, &before, &after).analyze(&[ID], Visible).await.unwrap());
    assert!(result.locations().iter().all(|location| location.bytes.start >= stable.len()));
    assert!(measurements.drain().iter().any(|m| m.phase == "comparison.affected" && m.items > 0));

    // The call stays byte-identical but a new local shadows its parameter.
    // The same spelling in the adjacent function must remain pruned.
    let other = "fn other(limit: i32) { consume(limit); }\n";
    let original = format!("{other}fn run(limit: i32) {{\n    consume(limit);\n}}\n");
    let revised = original.replace("\n    consume", "\n    let limit = 0;\n    consume");
    for (old, new) in [(&original, &revised), (&revised, &original)] {
        let compared = request(&engine, old, new).analyze(&[ID], Visible).await.unwrap();
        let events = measurements.drain();
        let direct = events.iter().find(|m| m.phase == "affected.paths").unwrap().items;
        let expanded = events.iter().find(|m| m.phase == "affected.dependencies").unwrap().items;
        assert!(expanded > 0);
        assert!(events.iter().any(|m| m.phase == "affected.reference_index" && m.items > 0));
        assert!(events.iter().any(|m| m.phase == "comparison.affected" && m.items == direct + expanded));
        assert!(compared.locations().iter().all(|location| location.bytes.start >= other.len()));
        let call = old.rfind("consume(limit)").unwrap();
        let relocated = new.rfind("consume(limit)").unwrap();
        let query = Location { document: DOC, side: SourceSide::Old, bytes: call..call + 7 };
        assert!(compared.counterparts(&query).any(|item|
            item.side == SourceSide::New && item.bytes.start == relocated));
    }

    let original = "fn fetch() {}\nfn use_global() { fetch(); }\nfn local(fetch: fn()) { fetch(); }\n";
    let revised = original.replacen("fn fetch()", "fn fetched()", 1);
    let compared = request(&engine, original, &revised).analyze(&[ID], Visible).await.unwrap();
    let unaffected = original.find("fn local").unwrap();
    let global_call = original.find("{ fetch();").unwrap() + 2;
    let baseline = compared.locations().iter().filter(|item| item.side == SourceSide::Old);
    assert!(baseline.clone().any(|item| item.bytes.start == global_call));
    assert!(baseline.into_iter().all(|item| item.bytes.start < unaffected));
}

#[tokio::test]
async fn empty_boundaries_preserve_source_anchors() {
    let (engine, _) = service(Default::default());
    let before = "fn α() {}\r\nfn β() {}\r\n";
    let after = "fn z() {}\r\nfn α() {}\r\nfn x() {}\r\nfn β() {}\r\nfn y() {}";
    for (old, new) in [(before, after), (after, before)] {
        let diff = request(&engine, old, new).analyze(&[ID], Visible).await.unwrap();
        let mut reconstructed = old.to_owned();
        let hunks = diff.document(ID).unwrap().hunks();
        assert_eq!(hunks.len(), 3);
        for edit in hunks.iter().rev() {
            assert!(edit.old_bytes.is_empty() || edit.new_bytes.is_empty());
            reconstructed.replace_range(edit.old_bytes.clone(), &new[edit.new_bytes.clone()]);
        }
        assert_eq!(reconstructed, new);
    }
}

#[tokio::test]
async fn warm_sources_share_bytes_and_syntax() {
    let (engine, measurements) = service(Default::default());
    let before = "fn before() {}";
    let after = "fn after() {}";
    let first = request(&engine, before, after);
    let cold = first.analyze(&[ID], Visible).await.unwrap();
    let events = measurements.drain();
    assert_eq!(events.iter().filter(|m| m.phase == "syntax.parse").count(), 2);
    let warm = request(&engine, before, after).analyze(&[ID], Visible).await.unwrap();
    assert!(cold.document(ID).unwrap().source().old().shares_bytes(warm.document(ID).unwrap().source().old()));
    assert!(!measurements.drain().iter().any(|m| m.phase == "syntax.parse" || m.phase == "comparison.exact"));
    let next = engine.update(&first, snapshot(before), snapshot("fn changed() {}"), vec![MEMBERS]).unwrap();
    next.analyze(&[ID], Visible).await.unwrap();
    let events = measurements.drain();
    assert!(events.iter().any(|m| m.phase == "syntax.inline" && m.outcome == Outcome::Hit));
    assert!(events.iter().any(|m| m.phase == "syntax.reparse"));
}

#[tokio::test]
async fn profile_reports_executed_passes_only() {
    let (engine, measurements) = service(Default::default());
    let request = engine.prepare(snapshot("fn secret() {}"), snapshot("fn new() {}"), vec![MEMBERS],
        DiffOptions { mode: MatchingMode::Lines, ..Default::default() }).unwrap();
    request.analyze(&[ID], Visible).await.unwrap();
    let events = measurements.drain();
    assert!(events.iter().any(|m| m.phase == "comparison.exact" && m.items == 1));
    assert!(events.iter().any(|m| m.phase == "token.refine"));
    assert!(events.iter().any(|m| m.phase.starts_with("rule.line.") && m.invocations > 0));
    assert!(events.iter().filter(|m| m.phase.starts_with("rule.")).all(|m| m.elapsed.is_zero()));
    assert!(events.iter().all(|m| !m.phase.contains("secret") && !m.phase.starts_with("syntax.")));
    request.analyze(&[ID], Visible).await.unwrap();
    let events = measurements.drain();
    assert!(events.iter().any(|m| m.phase == "comparison.cache" && m.outcome == Outcome::Hit));
    assert!(!events.iter().any(|m| m.phase.starts_with("token.")));
    measurements.disabled.store(true, Ordering::Relaxed);
    request.analyze(&[ID], Visible).await.unwrap();
    assert!(measurements.drain().is_empty());
}

#[tokio::test]
async fn identity_comparison_skips_all_matchers() {
    let (engine, measurements) = service(Default::default());
    for text in ["", "fn same() {}\n"] {
        let diff = request(&engine, text, text).analyze(&[ID], Visible).await.unwrap();
        assert!(diff.document(ID).unwrap().hunks().is_empty());
        let location = Location { side: SourceSide::Old, document: DOC, bytes: 0..text.len() };
        assert!(diff.counterparts(&location).any(|partner| partner.side == SourceSide::New && partner.bytes == location.bytes));
        assert!(!measurements.drain().iter().any(|m| ["structural.", "line.", "token.", "relationships."]
            .iter().any(|prefix| m.phase.starts_with(*prefix))));
    }
}

#[test]
fn cached_creation_is_distinct_from_editing_an_empty_document() {
    use forge_diff::{CountSource, count_changes};
    let store = AnalysisStore::new(Default::default());
    let file = source("value\n");
    for pair in [DocumentPair::Created(file.clone()), DocumentPair::Both(source(""), file)] {
        let (_, first) = count_changes(pair.clone(), Some(&store)).unwrap();
        assert!(matches!(first, CountSource::Retained(_)));
        let (_, second) = count_changes(pair.clone(), Some(&store)).unwrap();
        let CountSource::Hit(key) = second else { panic!("missing retained edits") };
        let handle = key.load(&store).unwrap();
        assert_eq!(handle.source().side(SourceSide::Old).is_some(), pair.side(SourceSide::Old).is_some());
    }
}
