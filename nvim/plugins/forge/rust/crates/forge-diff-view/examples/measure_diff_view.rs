#[path = "../../forge-diff/examples/support/mod.rs"]
mod support;

use forge_diff::source::{Document, PairId};
use forge_diff::test_support::compare_documents;
use forge_diff_view::source_diff::{SourceDiffElement, SourceDiffView};
use forge_diff_view::source_filter::SourceFilters;
use forge_diff_view::view::page_limits;
use forge_syntax::syntax::ParseRequest;
use forge_syntax::workers::WorkPriority;
use std::{sync::Arc, time::Instant};
use support::{Events, Report, Settings, services};

#[tokio::main(flavor = "current_thread")]
async fn main() {
    let settings = Settings::read();
    for case in settings.fixtures() {
        let events = Arc::new(Events::default());
        let (engine, syntax, _) = services(Some(events.clone()));
        let result = compare_documents(
            &engine,
            Document::from_source(case.before.clone(), case.language),
            Document::from_source(case.after.clone(), case.language),
            Default::default(),
        )
        .await
        .unwrap();
        let analysis = result.handle(PairId(0)).unwrap();
        let highlight = |source| {
            let syntax = syntax.clone();
            let language = case.language;
            async move {
                let language = language?;
                Some(
                    syntax
                        .analyze(ParseRequest {
                            source,
                            language,
                            priority: WorkPriority::Visible,
                            deadline: None,
                        })
                        .await
                        .unwrap(),
                )
            }
        };
        let old = highlight(case.before.clone()).await;
        let new = highlight(case.after.clone()).await;
        let fresh = || {
            SourceDiffView::new(
                analysis.clone(),
                old.clone(),
                new.clone(),
                Default::default(),
            )
            .with_inline_replacements()
        };
        for path in ["cold_page", "cold_one", "warm_page", "warm_one"] {
            if !path.contains(&settings.path) {
                continue;
            }
            let mut limits = page_limits();
            if path.ends_with("_one") {
                limits.rows = 1;
            }
            let mut report = Report::default();
            for sample in 0..settings.samples {
                let warm = path.starts_with("warm");
                let mut prepared = warm.then(fresh);
                if let Some(view) = &mut prepared {
                    view.demand(limits).unwrap();
                    view.render("profile", |_, _| Ok(())).unwrap();
                }
                events.drain();
                let start = Instant::now();
                let mut view = prepared.unwrap_or_else(fresh);
                if !warm {
                    view.demand(limits).unwrap();
                }
                let first = view.render("profile", |_, _| Ok(())).unwrap();
                events.timed("view.first", start, first.len(), 0);
                let start = Instant::now();
                let mut pages = 0;
                while view.more() {
                    view.demand(limits).unwrap();
                    pages += 1;
                }
                events.timed("view.remaining", start, pages, 0);
                let start = Instant::now();
                let mut replacement = None;
                let blocks = view
                    .render("profile", |element, _| {
                        if replacement.is_none()
                            && let SourceDiffElement::Row(row) = element
                            && row.comparison.inline.is_some()
                        {
                            replacement = row.new_coordinate().map(|c| c.line);
                        }
                        Ok(())
                    })
                    .unwrap();
                events.timed("view.render", start, blocks.len(), 0);
                let start = Instant::now();
                let payload = serde_json::to_vec(&blocks).unwrap();
                events.timed("view.serialize", start, blocks.len(), payload.len());
                if let Some(line) = replacement {
                    let start = Instant::now();
                    if view.toggle_replacement(line).is_ok() {
                        let split = view.render("profile", |_, _| Ok(())).unwrap();
                        events.timed("view.split", start, split.len(), 0);
                        let start = Instant::now();
                        view.toggle_replacement(line).unwrap();
                        let restored = view.render("profile", |_, _| Ok(())).unwrap();
                        events.timed("view.restore", start, restored.len(), 0);
                        assert_eq!(restored, blocks);
                    }
                }
                let mut options = view.options();
                options.filters = Some(SourceFilters {
                    adds: true,
                    ..Default::default()
                });
                let start = Instant::now();
                let mut filtered = view.reconfigure(options).unwrap();
                filtered.demand(limits).unwrap();
                let page = filtered.render("profile", |_, _| Ok(())).unwrap();
                events.timed("view.filter", start, page.len(), 0);
                report.sample(&case.name, path, sample, &events);
            }
            report.finish(&case.name, path);
        }
    }
}
