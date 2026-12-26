//! Cross-grammar roles and immutable successor analysis.
use forge_syntax::profile::{Measurement, Outcome, ProfileSink};
use forge_syntax::source::{Representation, SourceSide, SourceVersion};
use forge_syntax::syntax::normalized::{Kind, Role};
use forge_syntax::syntax::{ParseRequest, RenameReferences, SourceAnalysis, SyntaxLanguage};
use forge_syntax::workers::{AnalysisPool, PoolLimits, WorkBudget, WorkPriority};
use std::sync::{Arc, Mutex};

#[derive(Default)]
struct Events(Mutex<Vec<Measurement>>);

impl ProfileSink for Events {
    fn enabled(&self) -> bool {
        true
    }

    fn record(&self, measurement: Measurement) {
        self.0.lock().unwrap().push(measurement);
    }
}

fn pool() -> AnalysisPool {
    AnalysisPool::new(PoolLimits {
        workers: 1,
        jobs: 4,
    })
}

fn request(language: SyntaxLanguage, text: &str) -> ParseRequest {
    ParseRequest {
        source: SourceVersion::new(text.as_bytes().to_vec(), Representation::Raw).unwrap(),
        language,
        priority: WorkPriority::Foreground,
        deadline: None,
    }
}

#[tokio::test]
async fn forward_context_resolves_decorators_and_standalone_comments() {
    let service = SourceAnalysis::new(Arc::new(pool()));
    for (language, text) in [
        (SyntaxLanguage::Python, "@cached\ndef hue():\n    pass\n"),
        (SyntaxLanguage::Java, "@Deprecated\npublic class Tint {}\n"),
        (SyntaxLanguage::Javascript, "@cached\nclass Tint {}\n"),
        (SyntaxLanguage::Typescript, "@cached\nclass Tint {}\n"),
        (SyntaxLanguage::Tsx, "@cached\nclass Tint {}\n"),
        (
            SyntaxLanguage::Lua,
            "---@return number\nfunction hue() end\n",
        ),
        (SyntaxLanguage::Go, "// Tint\nfunc Tint() {}\n"),
        (SyntaxLanguage::Cpp, "// Tint\nvoid tint() {}\n"),
        (SyntaxLanguage::Bash, "# Tint\ntint\n"),
        (SyntaxLanguage::Kotlin, "// Tint\nfun tint() {}\n"),
        (SyntaxLanguage::Slang, "// Tint\nvoid tint() {}\n"),
    ] {
        let source = service.analyze(request(language, text)).await.unwrap();
        assert_eq!(source.forward_context(0), Some(1..2), "{language:?}");
    }
}

#[tokio::test]
async fn forward_context_stops_at_detached_or_ambiguous_comments() {
    let service = SourceAnalysis::new(Arc::new(pool()));
    for text in [
        "// isolated\n\nfn tint() {}\n",
        "// isolated\n    fn tint() {}\n",
        "fn mix() {} // trailing\nfn tint() {}\n",
        "// orphan\n",
        "// incomplete\nfn tint( {\n",
        "paint!();\nfn tint() {}\n",
    ] {
        let source = service
            .analyze(request(SyntaxLanguage::Rust, text))
            .await
            .unwrap();
        assert_eq!(source.forward_context(0), None, "{text}");
    }
}

#[tokio::test]
async fn forward_context_keeps_multiline_headers_without_entering_the_body() {
    let service = SourceAnalysis::new(Arc::new(pool()));
    let text = "#[allow(\n    unused\n)]\nfn tint(\n    red: u8,\n) {\n    paint();\n}\n";
    let source = service
        .analyze(request(SyntaxLanguage::Rust, text))
        .await
        .unwrap();
    assert_eq!(source.forward_context(1), Some(2..6));
}

#[tokio::test]
async fn normalized_roles_preserve_ranges() {
    let service = SourceAnalysis::new(Arc::new(pool()));
    let budget = WorkBudget::new(None);
    let ecma = "// café\nfunction run(x) { const y = send(x); return y; }";
    for (language, text) in [
        (
            SyntaxLanguage::Rust,
            "// café\nfn run(x: i32) { let y = send(x); return y; }",
        ),
        (SyntaxLanguage::Javascript, ecma),
        (SyntaxLanguage::Typescript, ecma),
        (SyntaxLanguage::Tsx, ecma),
        (
            SyntaxLanguage::Lua,
            "-- café\nfunction run(x) local y = send(x) return y end",
        ),
    ] {
        let root = service.parse(request(language, text)).await.unwrap();
        let units = root.units(&budget).unwrap();
        assert!(Arc::ptr_eq(&units, &root.units(&budget).unwrap()));
        assert!(units.iter().any(|unit| unit.kind == Kind::Comment
            && text[unit.bytes.clone()].contains("café")));
        for (index, unit) in units.iter().enumerate() {
            assert!(text.get(unit.bytes.clone()).is_some());
            assert!(index < unit.subtree_end && unit.subtree_end <= units.len());
            if let Some(parent) = unit.parent {
                assert!(parent < index && index < units[parent].subtree_end);
                assert!(units[parent].bytes.start <= unit.bytes.start);
                assert!(unit.bytes.end <= units[parent].bytes.end);
            }
        }
        let owner = |kind, name: &str| {
            units
                .iter()
                .position(|u| {
                    u.kind == kind && u.subject.as_ref().is_some_and(|r| &text[r.clone()] == name)
                })
                .unwrap_or_else(|| panic!("missing {kind:?} in {language:?}: {units:?}"))
        };
        let function = owner(Kind::Function, "run");
        let binding = owner(Kind::Binding, "y");
        let call = owner(Kind::Call, "send");
        assert!(binding > function && binding < units[function].subtree_end);
        assert!(call > binding && call < units[binding].subtree_end);
        for (role, name) in [
            (Role::Name, "run"),
            (Role::Target, "send"),
            (Role::Argument, "x"),
        ] {
            assert!(
                units
                    .iter()
                    .any(|u| u.role == role && &text[u.bytes.clone()] == name),
                "missing {role:?} in {language:?}"
            );
        }
    }
}

#[tokio::test]
async fn normalized_anchors_require_unique_siblings_and_complete_rows() {
    let service = SourceAnalysis::new(Arc::new(pool()));
    let budget = WorkBudget::new(None);
    let parse = |text| service.parse(request(SyntaxLanguage::Json, text));
    let before = parse(
        "{\r\n  \"北\": 1,\r\n  \"北\": 2,\r\n  \"east\": 1, \"west\": 2,\r\n  \"南\": 3\r\n}",
    )
    .await
    .unwrap();
    let after = parse("{\r\n  \"北\": 4,\r\n  \"east\": 5, \"west\": 6,\r\n  \"南\": 7\r\n}")
        .await
        .unwrap();
    let pairs = before.statement_pairs(&after, &budget).unwrap();
    assert_eq!(pairs.len(), 1);
    assert_eq!(pairs[0].old, 4..5);
    assert_eq!(pairs[0].new, 3..4);
    let damaged = parse("{\n  \"南\": 9\n").await.unwrap();
    assert!(
        before
            .statement_pairs(&damaged, &budget)
            .unwrap()
            .is_empty()
    );
}

#[tokio::test]
async fn edited_tree_matches_fresh_root() {
    let events = Arc::new(Events::default());
    let service = SourceAnalysis::new(Arc::new(pool().with_profiler(events.clone())));
    let budget = WorkBudget::new(None);
    let input = |text| request(SyntaxLanguage::Rust, text);
    let original = "fn café() {\r\n    send(\"π\");\r\n}\r\n";
    let expanded = "fn café() {\r\n    send(\"ρ\");\r\n    send(\"東京\");\r\n}\r\n";
    let reduced = "fn café() {\r\n    send(\"東\");\r\n}\r\n";
    let mut previous = service.parse(input(original)).await.unwrap();
    for text in [expanded, reduced] {
        let old = previous.units(&budget).unwrap();
        let original_units = old.to_vec();
        let next = service.update(previous.clone(), input(text)).await.unwrap();
        let actual = service.analyze(input(text)).await.unwrap();
        let fresh = SourceAnalysis::new(Arc::new(pool()))
            .analyze(input(text))
            .await
            .unwrap();
        assert_eq!(
            actual.units(&budget).unwrap(),
            fresh.units(&budget).unwrap()
        );
        assert_eq!(actual.declarations(), fresh.declarations());
        let spans = |source: &forge_syntax::syntax::HighlightedSource| {
            source
                .captures_intersecting_rows(0, usize::MAX)
                .map(|c| (c.name.clone(), c.range, c.priority))
                .collect::<Vec<_>>()
        };
        assert_eq!(spans(&actual), spans(&fresh));
        assert!(std::ptr::eq(&*next, &*actual));
        assert_eq!(
            previous.units(&budget).unwrap().as_ref(),
            original_units.as_slice()
        );
        previous = next;
    }
    let events = events.0.lock().unwrap();
    assert_eq!(
        events.iter().filter(|e| e.phase == "syntax.parse").count(),
        1
    );
    assert_eq!(
        events
            .iter()
            .filter(|e| e.phase == "syntax.reparse" && e.outcome == Outcome::Incremental)
            .count(),
        2
    );
    assert!(
        events
            .iter()
            .any(|e| e.phase == "syntax.cache.parse" && e.outcome == Outcome::Hit)
    );
}

#[tokio::test]
async fn cached_rename_scopes_respect_the_selected_owner() {
    let events = Arc::new(Events::default());
    let service = SourceAnalysis::new(Arc::new(pool().with_profiler(events.clone())));
    let mut budget = WorkBudget::new(None);
    budget.profile = service.profile();
    let before = "fn a() { let old = 1; send(old); }\nfn b() { let old = 2; send(old); }\n";
    let after = before.replace("old", "new");
    let left = service
        .parse(request(SyntaxLanguage::Rust, before))
        .await
        .unwrap();
    let right = service
        .parse(request(SyntaxLanguage::Rust, &after))
        .await
        .unwrap();
    let split = before.find("fn b").unwrap();
    for (row, owner) in [(0, 0..split), (1, split..before.len())] {
        let references = RenameReferences::between(&left, &right, &[owner], &budget).unwrap();
        for side in [SourceSide::Old, SourceSide::New] {
            let uses = references.line(side, row);
            assert_eq!(uses.len(), 1);
            assert!(references.line(side, 1 - row).is_empty());
            let text = if side == SourceSide::Old {
                before
            } else {
                &after
            };
            let line = text.lines().nth(row).unwrap();
            assert_eq!(uses[0].columns.start, line.find("send(").unwrap() + 5);
        }
    }
    let events = events.0.lock().unwrap();
    assert_eq!(
        events
            .iter()
            .filter(|e| e.phase == "syntax.symbols")
            .count(),
        2
    );
    assert_eq!(
        events
            .iter()
            .filter(|e| e.phase == "syntax.references")
            .count(),
        2
    );
}

#[tokio::test]
async fn unsupported_syntax_retains_text() {
    let service = SourceAnalysis::new(Arc::new(pool()));
    let budget = WorkBudget::new(None);
    let text = "# π\r\nunstructured text\r\n";
    let plain = service
        .parse(request(SyntaxLanguage::Vim, text))
        .await
        .unwrap();
    assert!(plain.units(&budget).unwrap().is_empty());
    assert_eq!(plain.source().text(), text);
    let damaged = "function ok() {}\nconst missing = ;\n";
    let root = service
        .parse(request(SyntaxLanguage::Typescript, damaged))
        .await
        .unwrap();
    let units = root.units(&budget).unwrap();
    assert!(units.iter().any(|u| u.kind == Kind::Unknown));
    assert!(units.iter().any(|u| u.kind == Kind::Function));
    assert_eq!(root.source().text(), damaged);
}

#[tokio::test]
async fn scoped_highlighting_matches_complete_across_window_boundaries() {
    let service = SourceAnalysis::new(Arc::new(pool()));
    let mut text = String::from("fn garden() {\n");
    for index in 0..120 {
        text.push_str(&format!("    let item_{index} = {index};\n"));
    }
    text.push_str("    /*\n");
    for index in 0..16 {
        text.push_str(&format!("     * note {index}\n"));
    }
    text.push_str("     */\n");
    for index in 120..260 {
        text.push_str(&format!("    let tail_{index} = {index};\n"));
    }
    text.push_str("}\n");

    let root = service
        .parse(request(SyntaxLanguage::Rust, &text))
        .await
        .unwrap();
    let scoped = forge_syntax::syntax::HighlightedSource::scoped(root);
    let complete = SourceAnalysis::new(Arc::new(pool()))
        .analyze(request(SyntaxLanguage::Rust, &text))
        .await
        .unwrap();

    // Query a single row inside window 1 (crossing the 128-row boundary inside the block comment)
    // and verify highlights and hunk_context match the eager complete pass.
    let row_highlights = |source: &forge_syntax::syntax::HighlightedSource, row: usize| {
        let mut spans: Vec<_> = source
            .captures_intersecting_rows(row, row + 1)
            .filter(|c| c.family == forge_syntax::syntax::SyntaxFamily::Highlight)
            .map(|c| (c.name.clone(), c.range, c.priority))
            .collect();
        spans.sort_by_key(|(name, range, priority)| {
            (range.start_byte, range.end_byte, *priority, name.clone())
        });
        spans
    };
    for row in [1, 127, 128, 130, 145] {
        assert_eq!(
            row_highlights(&scoped, row),
            row_highlights(&complete, row),
            "row {row}"
        );
    }
    assert_eq!(scoped.hunk_context(145), complete.hunk_context(145));

    // A multi-window range query must not duplicate captures that cross row 128.
    let multi: Vec<_> = scoped
        .captures_intersecting_rows(120, 140)
        .filter(|c| {
            c.family == forge_syntax::syntax::SyntaxFamily::Highlight
                && c.name.as_ref() == "comment"
        })
        .map(|c| c.range)
        .collect();
    assert_eq!(multi.len(), 1);

    // Window 2 (rows 256+) was never queried and stays uninitialized.
    let mut usage = forge_syntax::syntax::SyntaxUsage::default();
    let total_complete = complete.captures_intersecting_rows(0, usize::MAX).count();
    assert!(scoped.captures_intersecting_rows(145, 146).count() > 0);
    // Re-verifying via the fresh service's usage confirms scoped captures are a small subset of complete.
    usage.captures = service.usage().captures;
    assert!(
        usage.captures < total_complete,
        "scoped captures {} should stay below complete {}",
        usage.captures,
        total_complete
    );
}
