use forge_diff::comparison::{Diff, Location, Relationship, Span};
use forge_diff::source::{DocumentId, PairId};
use forge_diff::test_support::{ComparisonFixture, fixture, standalone};
use forge_syntax::source::SourceSide;

async fn compare(case: &str) -> (ComparisonFixture, Diff) {
    let input = fixture(case);
    let (engine, _) = standalone(Default::default(), 2);
    let diff = input.compare(&engine).await;
    (input, diff)
}

/// Check which lines participate in raw edits even when a move spans several hunks.
fn assert_changed(diff: &Diff, input: &ComparisonFixture, old: &[&str], new: &[&str], stable: &[&str]) {
    let hunks = diff.document(PairId(0)).unwrap().hunks();
    for (source, changed, before) in [(&input.before, old, true), (&input.after, new, false)] {
        for &needle in changed.iter().chain(stable) {
            let mut positions = source.match_indices(needle).peekable();
            assert!(positions.peek().is_some(), "missing {needle}");
            for (start, _) in positions {
                let included = hunks.iter().any(|hunk| {
                    let bytes = if before { &hunk.old_bytes } else { &hunk.new_bytes };
                    bytes.contains(&start)
                });
                assert_eq!(included, changed.contains(&needle), "old={before} {needle} at {start}");
            }
        }
    }
}

#[tokio::test]
async fn ambiguous_helpers() {
    let (input, diff) = compare("rust/ambiguous_helpers").await;
    assert_changed(&diff, &input, &["let rounded", "rounded + 20"],
        &["cents + 20", "fn round_cash", "fn round_credit"], &["fn quote"]);
    assert!(!diff.relationships().iter().any(|link| matches!(link,
        Relationship::Extraction(..) | Relationship::Move(..))));
}

#[tokio::test]
async fn serde_alias() {
    let (input, diff) = compare("rust/serde_alias").await;
    let [Span::Retained(_, _), Span::Added(alias), Span::Retained(_, _)] = diff.spans()
        else { panic!("expected only the deserialization alias: {:?}", diff.spans()) };
    assert_eq!(&input.after[alias.bytes.clone()], r#", alias = "terminus""#);
}

#[tokio::test]
async fn builder_state() {
    let (input, diff) = compare("rust/builder_state").await;
    assert_changed(&diff, &input,
        &["address: Option<String>", "fn address(mut self", "expect(\"missing address\")"],
        &["address: A", "impl Envelope<()>", "-> Envelope<String>", "impl Envelope<String>",
          "(self.address, self.body)"],
        &["fn alert", ".address(to).finish()"]);
}

#[tokio::test]
async fn macro_separator() {
    let (input, diff) = compare("rust/macro_separator").await;
    let mut removed = Vec::new();
    let mut added = Vec::new();
    for span in diff.spans() {
        match span {
            Span::Removed(old, _) => removed.push(&input.before[old.bytes.clone()]),
            Span::Added(new) => added.push(input.after[new.bytes.clone()].trim()),
            _ => {}
        }
    }
    assert_eq!(removed, [":", ":", ":"]);
    assert_eq!(added, ["=>", "=>", "=>"]);
    assert_changed(&diff, &input, &["$name:ident", "gates!(NORTH"],
        &["$name:ident", "gates!(NORTH"], &["const $name", "fn entrance"]);
}

#[tokio::test]
async fn trace_reader() {
    let (input, diff) = compare("rust/trace_reader").await;
    let [attribute] = diff.document(PairId(0)).unwrap().hunks()
        else { panic!("expected one inserted attribute") };
    assert_eq!(attribute.old_lines, 3..3);
    assert_eq!(attribute.new_lines, 3..4);
    assert_eq!(&input.after[attribute.new_bytes.clone()], "    #[tracing::instrument(skip(self), ret)]\n");
    assert!(input.after[attribute.new_bytes.end..].starts_with("    fn read("));
}

/// Require a two-way match for the retained expression, whether linked by row or block.
fn assert_transfer(diff: &Diff, input: &ComparisonFixture, body: &str, owner: &str, next: &str) {
    let locate = |side, source: &str| {
        let start = source.find(body).unwrap();
        Location { side, document: DocumentId(0), bytes: start..start + body.len() }
    };
    let old = locate(SourceSide::Old, &input.before);
    let new = locate(SourceSide::New, &input.after);
    let destination = input.after.find(owner).unwrap()..input.after.find(next).unwrap();
    for (from, to) in [(&old, &new), (&new, &old)] {
        assert!(diff.counterparts(from).any(|other| {
            other.side == to.side && other.document == to.document
                && (to.side == SourceSide::Old || destination.contains(&other.bytes.start))
                && other.bytes.start <= to.bytes.start && other.bytes.end >= to.bytes.end
        }), "missing correspondence for {body} from {from:?} to {to:?}");
    }
    for link in diff.relationships() {
        if let Relationship::Move(source, target) = link
            && source.bytes.contains(&old.bytes.start)
        {
            assert!(destination.contains(&target.bytes.start));
            assert!(target.bytes.contains(&new.bytes.start));
        }
    }
}

#[tokio::test]
async fn trait_default() {
    let (input, diff) = compare("rust/trait_default").await;
    let body = "self.base() + stops * 15";
    assert_changed(&diff, &input, &[body], &["fn fare(&self, stops: u32) -> u32;", body],
        &["fn base(&self) -> u32;", "impl Ticket for DayPass", "fn fare(&self, _stops: u32)"]);
    assert_transfer(&diff, &input, body, "impl Ticket for Single", "impl Ticket for DayPass");
}

#[tokio::test]
async fn iterator_move() {
    let (input, diff) = compare("rust/iterator_move").await;
    let docs = "/// List upcoming departures";
    let body = ".filter(move |row| row.minute >= now)";
    assert_changed(&diff, &input,
        &[docs, "fn visible", body, ".take(4)", "board.visible(now)"],
        &[docs, "fn upcoming(&self, now: u16, limit: usize)", body, ".take(limit)", "board.upcoming(now, 4)"],
        &["fn next_at", "fn last_at", "fn panel", "fn due_count"]);
    assert_transfer(&diff, &input, body, "    /// List upcoming", "fn panel");
    assert_transfer(&diff, &input, docs, "    /// List upcoming", "fn panel");
}
