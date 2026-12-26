mod support;

use forge_diff::comparison::{CachePolicy, DiffOptions, MatchingMode, MatchingScope};
use forge_diff::source::{Document, DocumentId, DocumentPair, PairId, Snapshot};
use forge_syntax::syntax::ParseRequest;
use forge_syntax::workers::WorkPriority;
use std::{sync::Arc, time::Instant};
use support::{Events, Report, Settings, services};

#[tokio::main(flavor = "current_thread")]
async fn main() {
    let settings = Settings::read();
    let priority = WorkPriority::Foreground;
    for case in settings.fixtures() {
        let cross = case.name == "move_between_files";
        let snapshot = |first, second| {
            let mut docs = vec![(DocumentId(0), Document::from_source(first, case.language))];
            if cross {
                docs.push((DocumentId(1), Document::from_source(second, case.language)));
            }
            Snapshot::new(docs).unwrap()
        };
        let old = snapshot(case.before.clone(), case.after.clone());
        let new = snapshot(case.after.clone(), case.before.clone());
        let ids = if cross {
            vec![PairId(0), PairId(1)]
        } else {
            vec![PairId(0)]
        };
        let pairs = || {
            ids.iter()
                .map(|id| {
                    let key = DocumentId(id.0);
                    (*id, DocumentPair::Both(key, key))
                })
                .collect()
        };
        for path in [
            "cold",
            "disabled",
            "parser_warm",
            "warm",
            "transient",
            "reverse",
            "join",
            "lines",
        ] {
            if !path.contains(&settings.path) {
                continue;
            }
            let options = DiffOptions {
                mode: if path == "lines" {
                    MatchingMode::Lines
                } else {
                    MatchingMode::Automatic
                },
                scope: if cross {
                    MatchingScope::Snapshot
                } else {
                    MatchingScope::Document
                },
            };
            let mut report = Report::default();
            for sample in 0..settings.samples {
                let events = Arc::new(Events::default());
                let startup = Instant::now();
                let (engine, syntax, cache) =
                    services((path != "disabled").then(|| events.clone()));
                let startup_time = startup.elapsed();
                let prepare = |left, right| engine.prepare(left, right, pairs(), options).unwrap();
                let mut request = prepare(old.clone(), new.clone());
                match path {
                    "parser_warm" => {
                        if let Some(language) = case.language {
                            for source in [&case.before, &case.after] {
                                syntax
                                    .parse(ParseRequest {
                                        source: source.clone(),
                                        language,
                                        priority,
                                        deadline: None,
                                    })
                                    .await
                                    .unwrap();
                            }
                        }
                    }
                    "warm" | "reverse" => {
                        request.analyze(&ids, priority).await.unwrap();
                        if path == "reverse" {
                            request = prepare(new.clone(), old.clone());
                        }
                    }
                    "transient" => request = request.with_cache_policy(CachePolicy::Transient),
                    _ => {}
                }
                events.drain();
                let started = Instant::now();
                let result = if path == "join" {
                    let (first, second) = tokio::join!(
                        request.analyze(&ids, priority),
                        request.analyze(&ids, priority)
                    );
                    std::hint::black_box(second.unwrap());
                    first.unwrap()
                } else {
                    request.analyze(&ids, priority).await.unwrap()
                };
                events.timed("driver.compare", started, result.spans().len(), 0);
                events.duration("driver.service_setup", startup_time, 1, 0);
                for id in &ids {
                    let raw = result.document(*id).unwrap();
                    assert!(!raw.hunks().is_empty());
                }
                let bytes = cache.usage().bytes;
                events.duration(
                    "driver.retained",
                    Default::default(),
                    result.relationships().len(),
                    bytes.source + bytes.result,
                );
                report.sample(&case.name, path, sample, &events);
            }
            report.finish(&case.name, path);
        }
    }
}
