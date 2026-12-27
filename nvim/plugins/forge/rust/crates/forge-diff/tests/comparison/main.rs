use std::sync::atomic::{AtomicBool, AtomicUsize, Ordering};
use std::sync::{Arc, Mutex, mpsc};

use forge_diff::cache::{AnalysisStore, CacheLimits};
use forge_diff::comparison::{
    CachePolicy, Comparison, Diff, DiffOptions, Location, MatchingMode, MatchingScope, Relationship,
};
use forge_diff::engine::DiffEngine;
use forge_diff::source::{Document, DocumentId, DocumentPair, PairId, Snapshot};
use forge_diff::test_support::{counterparts, line_pairs, scope};
use forge_syntax::profile::{Measurement, Outcome, ProfileSink};
use forge_syntax::source::{Representation, SourceSide, SourceVersion};
use forge_syntax::syntax::{SourceAnalysis, SyntaxLanguage};
use forge_syntax::workers::{AnalysisPool, PoolLimits, WorkPriority::Visible};
use tokio::sync::oneshot;

const ID: PairId = PairId(0);
const DOC: DocumentId = DocumentId(0);
const MEMBERS: (PairId, DocumentPair) = (ID, DocumentPair::Both(DOC, DOC));

#[derive(Default)]
struct Measurements {
    disabled: AtomicBool,
    events: Mutex<Vec<Measurement>>,
}

impl ProfileSink for Measurements {
    fn enabled(&self) -> bool {
        !self.disabled.load(Ordering::Relaxed)
    }
    fn record(&self, event: Measurement) {
        self.events.lock().unwrap().push(event);
    }
}

impl Measurements {
    fn drain(&self) -> Vec<Measurement> {
        std::mem::take(&mut *self.events.lock().unwrap())
    }
}

fn service(limits: CacheLimits) -> (Arc<DiffEngine>, Arc<Measurements>) {
    let (engine, measurements, _) = service_with_cache(limits);
    (engine, measurements)
}

fn service_with_cache(
    limits: CacheLimits,
) -> (Arc<DiffEngine>, Arc<Measurements>, Arc<AnalysisStore>) {
    let measurements = Arc::new(Measurements::default());
    let pool = Arc::new(
        AnalysisPool::new(PoolLimits {
            workers: 2,
            jobs: 4,
        })
        .with_profiler(measurements.clone()),
    );
    let cache = Arc::new(AnalysisStore::new(limits));
    let engine = DiffEngine::new(cache.clone(), SourceAnalysis::new(pool.clone()), pool);
    (engine, measurements, cache)
}

fn rust(text: &str) -> Document {
    Document::from_text(text, Some(SyntaxLanguage::Rust)).unwrap()
}

fn snapshot(text: &str) -> Snapshot {
    Snapshot::new(vec![(DOC, rust(text))]).unwrap()
}

fn source(text: &str) -> SourceVersion {
    SourceVersion::new(text.as_bytes().to_vec(), Representation::Raw).unwrap()
}

fn request(engine: &Arc<DiffEngine>, before: &str, after: &str) -> Comparison {
    engine
        .prepare(
            snapshot(before),
            snapshot(after),
            vec![MEMBERS],
            DiffOptions::default(),
        )
        .unwrap()
}

/// Compare every published fact, including the rows a renderer reads.
fn equivalent(a: &Diff, b: &Diff) {
    assert_eq!(scope(a), scope(b));
    assert_eq!(a.relationships(), b.relationships());
    assert_eq!(a.spans(), b.spans());
    for &id in scope(a).keys() {
        let (a, b) = (a.handle(id).unwrap(), b.handle(id).unwrap());
        assert_eq!(a.hunks(), b.hunks());
        for (index, hunk) in a.hunks().iter().enumerate() {
            for hide in [false, true] {
                assert_eq!(
                    a.structural_rows(index, hide),
                    b.structural_rows(index, hide)
                );
            }
            assert_eq!(a.structural_cost(index), b.structural_cost(index));
            assert_eq!(a.replacement(index), b.replacement(index));
            for line in hunk.new_lines.clone() {
                assert_eq!(a.moved_comment(line), b.moved_comment(line));
            }
        }
        assert_eq!(line_pairs(&a), line_pairs(&b));
    }
}

/// Count the units a comparison reopened because an affected binding could reach them.
async fn reopened(before: &str, after: &str) -> u64 {
    let (engine, measurements) = service(Default::default());
    request(&engine, before, after)
        .analyze(&[ID], Visible)
        .await
        .unwrap();
    measurements
        .drain()
        .iter()
        .find(|event| event.phase == "affected.dependencies")
        .unwrap()
        .items
}

#[tokio::test]
async fn analysis_obeys_pair_scope() {
    let (engine, _) = service(Default::default());
    let other = DocumentId(2);
    assert!(Snapshot::new(vec![(DOC, rust("old")), (DOC, rust("old"))]).is_err());
    let before = Snapshot::new(vec![(DOC, rust("old")), (other, rust("old"))]).unwrap();
    let after = Snapshot::new(vec![(DOC, rust("")), (other, rust(""))]).unwrap();
    assert!(
        engine
            .prepare(
                before.clone(),
                after.clone(),
                vec![MEMBERS, MEMBERS],
                Default::default()
            )
            .is_err()
    );
    let pairs = vec![
        MEMBERS,
        (PairId(2), DocumentPair::Deleted(other)),
        (PairId(3), DocumentPair::Created(other)),
    ];
    let comparison = engine
        .prepare(before, after, pairs, Default::default())
        .unwrap();
    assert_eq!(comparison.documents().len(), 3);
    assert!(comparison.analyze(&[ID, PairId(9)], Visible).await.is_err());
    let diff = comparison.analyze(&[ID], Visible).await.unwrap();
    assert_eq!(scope(&diff).len(), 1);
    let added = comparison.analyze(&[PairId(3)], Visible).await.unwrap();
    assert!(
        added
            .document(PairId(3))
            .unwrap()
            .source()
            .side(SourceSide::Old)
            .is_none()
    );
    let removed = comparison.analyze(&[PairId(2)], Visible).await.unwrap();
    assert!(
        removed
            .document(PairId(2))
            .unwrap()
            .source()
            .side(SourceSide::New)
            .is_none()
    );
}

#[tokio::test]
async fn loaded_pairs_preserve_missing_sides_and_scope() {
    let (engine, _) = service(Default::default());
    let empty = source("");
    let created = DocumentPair::Created(empty.clone()).prepare(&engine, [None, None]);
    let deleted = DocumentPair::Deleted(empty.clone()).prepare(&engine, [None, None]);
    let present = DocumentPair::Both(empty.clone(), empty).prepare(&engine, [None, None]);
    assert_eq!(created.documents()[&ID], DocumentPair::Created(DOC));
    assert_eq!(deleted.documents()[&ID], DocumentPair::Deleted(DOC));
    assert!(created.analyze(&[ID, ID], Visible).await.is_err());
    assert!(created.analyze(&[PairId(1)], Visible).await.is_err());
    assert!(scope(&created.analyze(&[], Visible).await.unwrap()).is_empty());
    assert!(created.analyze_one(Visible).await.unwrap().source().side(SourceSide::Old).is_none());
    assert!(deleted.analyze_one(Visible).await.unwrap().source().side(SourceSide::New).is_none());
    assert!(present.analyze_one(Visible).await.unwrap().source().side(SourceSide::Old).is_some());
}

#[tokio::test]
async fn exact_results_do_not_displace_line_decisions() {
    let (engine, _, cache) = service_with_cache(Default::default());
    let pair = DocumentPair::Both(source("height = 1\n"), source("height = 2\n"));
    let exact = engine.exact(pair.clone(), Visible).await.unwrap();
    assert_eq!(cache.usage().admitted_entries, 1);
    assert!(cache.usage().bytes.source > 0);
    assert!(cache.usage().bytes.result > 0);
    let lines = pair.clone().prepare(&engine, [None, None]).analyze_one(Visible).await.unwrap();
    assert_eq!(exact.hunks(), lines.hunks());
    assert!(lines.replacement(0).is_some());
    assert!(exact.replacement(0).is_none());
    let reused = engine.exact(pair, Visible).await.unwrap();
    assert!(std::ptr::eq(&*exact, &*reused));
    engine.close();
    assert!(matches!(
        engine.exact(exact.source().clone(), Visible).await,
        Err(forge_diff::engine::EngineError::Closed)
    ));
}

#[tokio::test]
async fn shared_work_and_eviction() {
    let (engine, profile, cache) = service_with_cache(CacheLimits {
        entries: 1,
        ..Default::default()
    });
    let comparison = request(&engine, "fn a() {}", "fn b() {}");
    let (first, second) = tokio::join!(
        comparison.analyze(&[ID], Visible),
        comparison.analyze(&[ID], Visible)
    );
    let first = first.unwrap();
    equivalent(&first, &second.unwrap());
    assert_eq!(
        profile
            .drain()
            .iter()
            .filter(|event| event.phase == "comparison.exact")
            .count(),
        1
    );
    let second = request(&engine, "try", "again")
        .analyze(&[ID], Visible)
        .await
        .unwrap();
    assert_eq!(cache.usage().admitted_entries, 2);
    assert_eq!(cache.usage().cached_entries, 0);
    assert_eq!(
        first.document(ID).unwrap().source().old().text(),
        "fn a() {}"
    );
    drop((first, second));
    assert_eq!(cache.usage().admitted_entries, 0);
}

#[tokio::test]
async fn transient_comparison_shares_without_retaining() {
    let (engine, _, cache) = service_with_cache(CacheLimits {
        entries: 1,
        ..Default::default()
    });
    let comparison = request(&engine, "first", "second");
    let transient = comparison.clone().with_cache_policy(CachePolicy::Transient);
    let cold = transient.analyze(&[ID], Visible).await.unwrap();
    assert_eq!(cache.usage().cached_entries, 0);
    assert!(cache.usage().bytes.source > 0);
    drop(cold);
    let retained = comparison.analyze(&[ID], Visible).await.unwrap();
    let shared = transient.analyze(&[ID], Visible).await.unwrap();
    assert!(std::ptr::eq(
        retained.document(ID).unwrap(),
        shared.document(ID).unwrap()
    ));
    let other = request(&engine, "alpha", "beta").with_cache_policy(CachePolicy::Transient);
    drop(other.analyze(&[ID], Visible).await.unwrap());
    assert_eq!(cache.usage().cached_entries, 1);
    assert_eq!(cache.usage().admitted_entries, 1);
}

#[tokio::test]
async fn only_live_retaining_interest_publishes() {
    for cancel_retaining in [false, true] {
        let metrics = Arc::new(Measurements::default());
        let pool = Arc::new(
            AnalysisPool::new(PoolLimits {
                workers: 1,
                jobs: 2,
            })
            .with_profiler(metrics.clone()),
        );
        let cache = Arc::new(AnalysisStore::new(Default::default()));
        let engine = DiffEngine::new(
            cache.clone(),
            SourceAnalysis::new(pool.clone()),
            pool.clone(),
        );
        let (release, held) = std::sync::mpsc::channel();
        let (entered, started) = tokio::sync::oneshot::channel();
        let blocker = pool
            .submit(
                Visible,
                forge_syntax::workers::WorkBudget::new(None),
                move |_| {
                    entered.send(()).unwrap();
                    let _ = held.recv();
                },
            )
            .unwrap();
        started.await.unwrap();
        let pair = DocumentPair::Both(source("east"), source("west"));
        let transient = pair.clone().prepare(&engine, [None, None]).with_cache_policy(CachePolicy::Transient);
        let comparison = engine.prepare(
            Snapshot::new(vec![(DOC, Document::from_source(pair.old().clone(), None))]).unwrap(),
            Snapshot::new(vec![(DOC, Document::from_source(pair.new_side().clone(), None))]).unwrap(),
            vec![MEMBERS],
            DiffOptions { mode: MatchingMode::Lines, ..Default::default() },
        ).unwrap();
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
        assert_eq!(cache.usage().cached_entries, usize::from(!cancel_retaining));
        let events = metrics.drain();
        assert!(
            events
                .iter()
                .any(|event| event.phase == "comparison.cache" && event.outcome == Outcome::Joined)
        );
        assert!(
            events.iter().any(
                |event| event.phase == "comparison.wait" && event.outcome == Outcome::Cancelled
            )
        );
    }
}

#[tokio::test]
async fn disjoint_scope_overlays() {
    let (engine, measurements) = service(Default::default());
    let body = "fn original() { work(); }\n";
    let after = Snapshot::new(vec![
        (DocumentId(1), rust("fn helper() { work(); }\n")),
        (DocumentId(2), rust("fn duplicate() { work(); }\n")),
    ])
    .unwrap();
    let pairs = vec![
        (ID, DocumentPair::Deleted(DOC)),
        (PairId(1), DocumentPair::Created(DocumentId(1))),
        (PairId(2), DocumentPair::Created(DocumentId(2))),
    ];
    let local = engine
        .prepare(
            snapshot(body),
            after.clone(),
            pairs.clone(),
            Default::default(),
        )
        .unwrap();
    let scope = engine
        .prepare(
            snapshot(body),
            after,
            pairs,
            DiffOptions {
                scope: MatchingScope::Snapshot,
                ..Default::default()
            },
        )
        .unwrap();
    let subset = [ID, PairId(1)];
    assert!(
        local
            .analyze(&subset, Visible)
            .await
            .unwrap()
            .relationships()
            .is_empty()
    );
    assert!(
        !measurements
            .drain()
            .iter()
            .any(|event| event.phase == "relationships.cross_document")
    );
    let unique = scope.analyze(&subset, Visible).await.unwrap();
    assert!(
        measurements
            .drain()
            .iter()
            .any(|event| event.phase == "relationships.cross_document")
    );
    assert!(
        unique
            .relationships()
            .iter()
            .any(|link| matches!(link, Relationship::Move(a, b)
        if a.document == DOC && b.document == DocumentId(1)))
    );
    assert!(
        unique
            .relationships()
            .iter()
            .any(|link| matches!(link, Relationship::Rename(_, _)))
    );
    let full = scope
        .analyze(&[ID, PairId(1), PairId(2)], Visible)
        .await
        .unwrap();
    assert!(full.relationships().is_empty());
    equivalent(
        &unique,
        &scope.analyze(&[PairId(1), ID], Visible).await.unwrap(),
    );
    assert!(
        local
            .analyze(&subset, Visible)
            .await
            .unwrap()
            .relationships()
            .is_empty()
    );
}

#[tokio::test]
async fn single_literal_skips_stable_subtrees() {
    let (engine, measurements) = service(Default::default());
    let mut counts = Vec::new();
    let mut skipped = Vec::new();
    for count in [100, 200] {
        let before = (0..count)
            .map(|i| format!("fn f{i}() -> i32 {{ 1 }}\n"))
            .collect::<String>();
        let after = before.replace("f50() -> i32 { 1 }", "f50() -> i32 { 2 }");
        let result = request(&engine, &before, &after)
            .analyze(&[ID], Visible)
            .await
            .unwrap();
        assert_eq!(result.document(ID).unwrap().hunks()[0].old_lines, 50..51);
        let events = measurements.drain();
        let affected = events
            .iter()
            .find(|m| m.phase == "comparison.affected")
            .unwrap();
        assert!(affected.items > 0);
        assert_eq!(affected.bytes, 2);
        counts.push(affected.items);
        assert!(
            events
                .iter()
                .any(|m| m.phase == "affected.dependencies" && m.items == 0)
        );
        assert!(!events.iter().any(|m| m.phase == "affected.reference_index"));
        skipped.push(
            events
                .iter()
                .find(|m| m.phase == "affected.skipped_units")
                .unwrap()
                .items,
        );
        let stable = Location {
            side: SourceSide::Old,
            document: DOC,
            bytes: 0..2,
        };
        assert!(
            counterparts(&result, &stable)
                .iter()
                .any(|other| other.bytes.start == 0)
        );
    }
    assert_eq!(counts[0], counts[1]);
    assert!(skipped[1] > skipped[0]);
}

#[tokio::test]
async fn dependency_expansion_reopens_only_required_scopes() {
    let (engine, measurements) = service(Default::default());
    let stable = "fn unrelated() { unrelated_call(); }\n";
    let before = format!("{stable}fn f(x: i32) {{ a(); consume(x); b(); }}\n");
    let after = format!(
        "{stable}fn f(x: i32) {{ let x = 2; b(); consume(x); a(); }}\nfn extra() {{ consume(2); }}\n"
    );
    let result = request(&engine, &before, &after)
        .analyze(&[ID], Visible)
        .await
        .unwrap();
    let (cold, _) = service(Default::default());
    equivalent(
        &result,
        &request(&cold, &before, &after)
            .analyze(&[ID], Visible)
            .await
            .unwrap(),
    );
    // The untouched function never opens, so removing it changes no affected unit.
    assert_eq!(
        reopened(&before, &after).await,
        reopened(&before[stable.len()..], &after[stable.len()..]).await
    );
    assert!(
        measurements
            .drain()
            .iter()
            .any(|m| m.phase == "comparison.affected" && m.items > 0)
    );

    // The call stays byte-identical but a new local shadows its parameter.
    // The same spelling in the adjacent function must remain pruned.
    let other = "fn other(limit: i32) { consume(limit); }\n";
    let original = format!("{other}fn run(limit: i32) {{\n    consume(limit);\n}}\n");
    let revised = original.replace("\n    consume", "\n    let limit = 0;\n    consume");
    for (old, new) in [(&original, &revised), (&revised, &original)] {
        let compared = request(&engine, old, new)
            .analyze(&[ID], Visible)
            .await
            .unwrap();
        let events = measurements.drain();
        let direct = events
            .iter()
            .find(|m| m.phase == "affected.paths")
            .unwrap()
            .items;
        let expanded = events
            .iter()
            .find(|m| m.phase == "affected.dependencies")
            .unwrap()
            .items;
        assert!(expanded > 0);
        assert!(
            events
                .iter()
                .any(|m| m.phase == "affected.reference_index" && m.items > 0)
        );
        assert!(
            events
                .iter()
                .any(|m| m.phase == "comparison.affected" && m.items == direct + expanded)
        );
        assert_eq!(
            expanded,
            reopened(&old[other.len()..], &new[other.len()..]).await
        );
        let call = old.rfind("consume(limit)").unwrap();
        let relocated = new.rfind("consume(limit)").unwrap();
        let query = Location {
            document: DOC,
            side: SourceSide::Old,
            bytes: call..call + 7,
        };
        assert!(
            counterparts(&compared, &query)
                .iter()
                .any(|item| item.side == SourceSide::New && item.bytes.start == relocated)
        );
    }

    let original =
        "fn fetch() {}\nfn use_global() { fetch(); }\nfn local(fetch: fn()) { fetch(); }\n";
    let revised = original.replacen("fn fetch()", "fn fetched()", 1);
    // The global call reopens. The parameter shadows the same spelling in the last function.
    let unaffected = original.find("fn local").unwrap();
    let suffix = revised.len() - (original.len() - unaffected);
    let global = reopened(&original[..unaffected], &revised[..suffix]).await;
    assert!(global > 0);
    assert_eq!(reopened(original, &revised).await, global);
}

#[tokio::test]
async fn empty_boundaries_preserve_source_anchors() {
    let (engine, _) = service(Default::default());
    let before = "fn α() {}\r\nfn β() {}\r\n";
    let after = "fn z() {}\r\nfn α() {}\r\nfn x() {}\r\nfn β() {}\r\nfn y() {}";
    for (old, new) in [(before, after), (after, before)] {
        let diff = request(&engine, old, new)
            .analyze(&[ID], Visible)
            .await
            .unwrap();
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
    assert_eq!(
        events.iter().filter(|m| m.phase == "syntax.parse").count(),
        2
    );
    let warm = request(&engine, before, after)
        .analyze(&[ID], Visible)
        .await
        .unwrap();
    assert!(
        cold.document(ID)
            .unwrap()
            .source()
            .old()
            .shares_bytes(warm.document(ID).unwrap().source().old())
    );
    assert!(
        !measurements
            .drain()
            .iter()
            .any(|m| m.phase == "syntax.parse" || m.phase == "comparison.exact")
    );
}

#[tokio::test]
async fn profile_reports_executed_passes_only() {
    let (engine, measurements) = service(Default::default());
    let request = engine
        .prepare(
            snapshot("fn secret() {}"),
            snapshot("fn new() {}"),
            vec![MEMBERS],
            DiffOptions {
                mode: MatchingMode::Lines,
                ..Default::default()
            },
        )
        .unwrap();
    request.analyze(&[ID], Visible).await.unwrap();
    let events = measurements.drain();
    assert!(
        events
            .iter()
            .any(|m| m.phase == "comparison.exact" && m.items == 1)
    );
    assert!(events.iter().any(|m| m.phase == "token.refine"));
    assert!(
        events
            .iter()
            .any(|m| m.phase.starts_with("rule.line.") && m.invocations > 0)
    );
    assert!(
        events
            .iter()
            .filter(|m| m.phase.starts_with("rule."))
            .all(|m| m.elapsed.is_zero())
    );
    assert!(
        events
            .iter()
            .all(|m| !m.phase.contains("secret") && !m.phase.starts_with("syntax."))
    );
    request.analyze(&[ID], Visible).await.unwrap();
    let events = measurements.drain();
    assert!(
        events
            .iter()
            .any(|m| m.phase == "comparison.cache" && m.outcome == Outcome::Hit)
    );
    assert!(!events.iter().any(|m| m.phase.starts_with("token.")));
    measurements.disabled.store(true, Ordering::Relaxed);
    request.analyze(&[ID], Visible).await.unwrap();
    assert!(measurements.drain().is_empty());
}

#[tokio::test]
async fn identity_comparison_skips_all_matchers() {
    let (engine, measurements) = service(Default::default());
    for text in ["", "fn same() {}\n"] {
        let diff = request(&engine, text, text)
            .analyze(&[ID], Visible)
            .await
            .unwrap();
        assert!(diff.document(ID).unwrap().hunks().is_empty());
        let location = Location {
            side: SourceSide::Old,
            document: DOC,
            bytes: 0..text.len(),
        };
        assert!(
            counterparts(&diff, &location)
                .iter()
                .any(|partner| partner.side == SourceSide::New && partner.bytes == location.bytes)
        );
        assert!(!measurements.drain().iter().any(|m| {
            ["structural.", "line.", "token.", "relationships."]
                .iter()
                .any(|prefix| m.phase.starts_with(*prefix))
        }));
    }
}

/// Hold the first exact comparison on its worker, after it ran and before its job publishes.
struct PauseComparison {
    pause: Mutex<Option<(oneshot::Sender<()>, mpsc::Receiver<()>)>>,
    compared: AtomicUsize,
}

impl ProfileSink for PauseComparison {
    fn enabled(&self) -> bool {
        true
    }

    fn record(&self, event: Measurement) {
        if event.phase != "comparison.exact" {
            return;
        }
        self.compared.fetch_add(1, Ordering::Relaxed);
        let pause = self.pause.lock().unwrap().take();
        if let Some((entered, resume)) = pause {
            let _ = entered.send(());
            // Dropping the sender also releases the worker if an assertion fails.
            let _ = resume.recv();
        }
    }
}

struct PausedEngine {
    engine: Arc<DiffEngine>,
    cache: Arc<AnalysisStore>,
    sink: Arc<PauseComparison>,
    entered: oneshot::Receiver<()>,
    resume: mpsc::Sender<()>,
}

fn paused_engine() -> PausedEngine {
    let (entry, entered) = oneshot::channel();
    let (resume, resumed) = mpsc::channel();
    let sink = Arc::new(PauseComparison {
        pause: Mutex::new(Some((entry, resumed))),
        compared: AtomicUsize::new(0),
    });
    let pool = Arc::new(
        AnalysisPool::new(PoolLimits {
            workers: 2,
            jobs: 4,
        })
        .with_profiler(sink.clone()),
    );
    let cache = Arc::new(AnalysisStore::new(Default::default()));
    PausedEngine {
        engine: DiffEngine::new(cache.clone(), SourceAnalysis::new(pool.clone()), pool),
        cache,
        sink,
        entered,
        resume,
    }
}

fn request_in(
    engine: &Arc<DiffEngine>,
    before: &str,
    after: &str,
    language: Option<SyntaxLanguage>,
) -> Comparison {
    let snapshot =
        |text| Snapshot::new(vec![(DOC, Document::from_text(text, language).unwrap())]).unwrap();
    engine
        .prepare(
            snapshot(before),
            snapshot(after),
            vec![MEMBERS],
            Default::default(),
        )
        .unwrap()
}

#[tokio::test]
async fn declaration_requests_coalesce_and_reuse_an_empty_partition_fallback() {
    let paused = paused_engine();
    let (before, after) = ("const old = 1;\n", "const new = 2;\n");
    let compare = |language| {
        let comparison = request_in(&paused.engine, before, after, language);
        async move { comparison.analyze_one(Visible).await }
    };
    let typescript = Some(SyntaxLanguage::Typescript);
    let mut first = Box::pin(compare(typescript));
    let mut joining = Box::pin(compare(typescript));
    for pending in [&mut first, &mut joining] {
        tokio::select! {
            biased;
            _ = pending => panic!("the admitted worker still holds its result"),
            _ = std::future::ready(()) => {}
        }
    }
    paused.entered.await.unwrap();
    paused.resume.send(()).unwrap();
    let (first, joined) = tokio::join!(first, joining);
    assert_eq!(first.unwrap().hunks()[0].id, joined.unwrap().hunks()[0].id);
    let cached = compare(typescript).await.unwrap();
    assert_eq!(paused.sink.compared.load(Ordering::Relaxed), 1);

    let lines = compare(None).await.unwrap();
    assert_eq!(cached.hunks()[0].id, lines.hunks()[0].id);
    compare(Some(SyntaxLanguage::Javascript)).await.unwrap();
    assert_eq!(paused.sink.compared.load(Ordering::Relaxed), 3);
}

#[tokio::test]
async fn cancelling_the_last_waiter_neither_publishes_nor_caches() {
    let paused = paused_engine();
    let (before, after) = ("fn a() { old(); }\n", "fn a() { new(); }\n");
    let comparison = request(&paused.engine, before, after);
    let mut pending = Box::pin(comparison.analyze_one(Visible));
    tokio::select! {
        _ = &mut pending => panic!("the admitted worker still holds its result"),
        entered = paused.entered => entered.unwrap(),
    };
    drop(pending);
    paused.resume.send(()).unwrap();
    let shutdown = paused
        .engine
        .shutdown(std::time::Duration::from_secs(10))
        .await;
    assert_eq!(shutdown, Default::default());
    let usage = paused.cache.usage();
    assert_eq!((usage.cached_entries, usage.admitted_entries), (0, 0));
}
