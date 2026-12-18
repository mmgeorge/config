// Standalone drivers share fixtures and a numeric collector. No logging on worker threads.
use forge_diff::{cache::AnalysisStore, engine::DiffEngine};
use forge_syntax::profile::{Measurement, Outcome, ProfileSink};
use forge_syntax::source::{Representation, SourceVersion};
use forge_syntax::syntax::{SourceAnalysis, SyntaxLanguage};
use forge_syntax::workers::{AnalysisPool, PoolLimits};
use std::collections::BTreeMap;
use std::sync::{Arc, Mutex};
use std::time::Instant;

pub struct Fixture {
    pub name: String,
    pub language: Option<SyntaxLanguage>,
    pub before: SourceVersion,
    pub after: SourceVersion,
}

impl Fixture {
    fn new(name: &str, language: Option<SyntaxLanguage>, old: String, new: String) -> Self {
        assert!(name.bytes().all(|c| c.is_ascii_alphanumeric() || c == b'_'));
        let source = |text: String| SourceVersion::new(text.into_bytes(), Representation::Raw).unwrap();
        Self { name: name.to_owned(), language, before: source(old), after: source(new) }
    }
}

pub struct Settings {
    pub samples: usize,
    pub fixture: String,
    pub path: String,
}

impl Settings {
    pub fn read() -> Self {
        let mut args = std::env::args().skip(1);
        let mut settings = Self { samples: 25, fixture: String::new(), path: String::new() };
        while let Some(arg) = args.next() {
            let value = args.next().expect("expected a value after each option");
            match arg.as_str() {
                "--samples" => settings.samples = value.parse().expect("positive sample count"),
                "--fixture" => settings.fixture = value,
                "--path" => settings.path = value,
                _ => panic!("unknown option {arg}"),
            }
        }
        assert!(settings.samples > 0);
        println!(r#"{{"event":"settings","os":"{}","arch":"{}","debug_assertions":{},"workers":2,"jobs":4,"samples":{}}}"#,
            std::env::consts::OS, std::env::consts::ARCH, cfg!(debug_assertions), settings.samples);
        settings
    }

    pub fn fixtures(&self) -> Vec<Fixture> {
        let mut cases = Vec::new();
        let rust = Some(SyntaxLanguage::Rust);
        for (name, count) in [("small_single_change", 100), ("unique_single_change", 5000)] {
            let old = (0..count).map(|i| format!("fn value_{i}() -> usize {{\n    {i}\n}}\n"))
                .collect::<String>();
            let new = old.replace(&format!("    {}\n", count / 2), "    7\n");
            cases.push(Fixture::new(name, rust, old, new));
        }
        let repeated = "same line\n".repeat(5000);
        let revised = format!("{}changed\n{}", "same line\n".repeat(2500), "same line\n".repeat(2499));
        cases.push(Fixture::new("repeated_single_change", None, repeated, revised));
        cases.push(Fixture::new("all_lines_changed", None, "old line\n".repeat(5000), "new line\n".repeat(5000)));
        let args = (0..300).map(|i| format!("item_{i}")).collect::<Vec<_>>();
        cases.push(Fixture::new("large_reflow", rust,
            format!("fn f() {{ send({}); }}", args.join(", ")),
            format!("fn f() {{\n    send(\n        {}\n    );\n}}", args.join(",\n        "))));
        cases.push(Fixture::new("damaged_unicode", rust,
            "fn f() { send(\"π\"); }".into(), "fn f() { send(\"東京\", ; }".into()));
        cases.push(Fixture::new("duplicate_binding", rust,
            "fn f() { let first = 1; send(first); }".into(),
            "fn f() { let next = 1; let other = 1; send(next); }".into()));
        cases.push(Fixture::new("move_between_files", rust,
            "fn moved() -> u8 { 42 }\n".into(), String::new()));
        let root = std::path::Path::new(env!("CARGO_MANIFEST_DIR")).join("../forge-diff/tests/fixtures");
        for (dir, ext, language) in [
            ("typescript", "ts", Some(SyntaxLanguage::Typescript)),
            ("markdown", "md", Some(SyntaxLanguage::Markdown)),
            ("rust", "rs", rust), ("text", "txt", None),
        ] {
            for entry in std::fs::read_dir(root.join(dir)).unwrap() {
                let path = entry.unwrap().path();
                if !path.is_dir() { continue; }
                let read = |side| std::fs::read_to_string(path.join(format!("{side}.{ext}"))).unwrap();
                cases.push(Fixture::new(path.file_name().unwrap().to_str().unwrap(), language,
                    read("before"), read("after")));
            }
        }
        cases.retain(|case| case.name.contains(&self.fixture));
        cases.sort_by(|a, b| a.name.cmp(&b.name));
        assert!(!cases.is_empty(), "fixture filter matched nothing");
        cases
    }
}

#[derive(Default)]
pub struct Events(Mutex<Vec<Measurement>>);

impl ProfileSink for Events {
    fn enabled(&self) -> bool { true }
    fn record(&self, event: Measurement) { self.0.lock().unwrap().push(event); }
}

impl Events {
    pub fn drain(&self) -> Vec<Measurement> {
        std::mem::take(&mut *self.0.lock().unwrap())
    }

    pub fn timed(&self, phase: &'static str, start: Instant, items: usize, bytes: usize) {
        self.duration(phase, start.elapsed(), items, bytes);
    }

    pub fn duration(&self, phase: &'static str, elapsed: std::time::Duration, items: usize, bytes: usize) {
        self.record(Measurement {
            phase, elapsed, items: items as u64, bytes: bytes as u64,
            operation: 0, parent: None, outcome: Outcome::Completed, invocations: 1,
        });
    }
}

pub fn services(events: Option<Arc<Events>>) -> (Arc<DiffEngine>, Arc<SourceAnalysis>) {
    let mut pool = AnalysisPool::new(PoolLimits { workers: 2, jobs: 4 });
    if let Some(events) = events { pool = pool.with_profiler(events); }
    let syntax = SourceAnalysis::new(Arc::new(pool));
    let cache = Arc::new(AnalysisStore::new(Default::default()));
    (DiffEngine::new(cache, syntax.clone(), syntax.pool(), 4), syntax)
}

#[derive(Default)]
pub struct Report(BTreeMap<(&'static str, String), Vec<u128>>);

impl Report {
    pub fn sample(&mut self, fixture: &str, path: &str, sample: usize, events: &Events) {
        let mut totals = BTreeMap::new();
        for e in events.drain() {
            let ns = e.elapsed.as_nanos();
            println!(r#"{{"event":"sample","fixture":"{fixture}","path":"{path}","sample":{sample},"phase":"{}","outcome":"{:?}","operation":{},"parent":{},"ns":{ns},"items":{},"bytes":{},"calls":{}}}"#,
                e.phase, e.outcome, e.operation, e.parent.unwrap_or(0), e.items, e.bytes, e.invocations);
            *totals.entry((e.phase, format!("{:?}", e.outcome))).or_insert(0u128) += ns;
        }
        for (key, ns) in totals { self.0.entry(key).or_default().push(ns); }
    }

    pub fn finish(self, fixture: &str, path: &str) {
        for ((phase, outcome), mut times) in self.0 {
            times.sort_unstable();
            let n = times.len();
            let median = times[(n - 1) / 2].midpoint(times[n / 2]);
            let p95 = times[(95 * n).div_ceil(100) - 1];
            println!(r#"{{"event":"summary","fixture":"{fixture}","path":"{path}","phase":"{phase}","outcome":"{outcome}","count":{n},"median_ns":{median},"p95_ns":{p95},"max_ns":{}}}"#, times[n - 1]);
        }
    }
}
