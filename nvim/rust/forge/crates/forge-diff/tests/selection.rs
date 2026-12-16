use forge_diff::cache::CacheLimits;
use forge_diff::declaration_change::DeclarationPartition;
use forge_diff::edit::{EditDirection, EditError, EditSelection, HunkLineSelection};
use forge_diff::engine::{DiffEngine, DiffMatcher, DiffRequest};
use forge_diff::patch::UnifiedPatch;
use forge_diff::raw::RawDiff;
use forge_diff::raw::compute_hunks;
use forge_diff::raw::{LineAnchor, compute_partitioned_hunks};
use forge_diff::semantic_view::SourceComparison;
use forge_diff::visibility::DiffVisibility;
use forge_syntax::source::{Representation, SourcePair};
use forge_syntax::source::{SourceSide, SourceVersion};
use forge_syntax::syntax::{HighlightedSource, ParseRequest, SourceAnalysis, SyntaxLanguage};
use forge_syntax::workers::WorkBudget;
use forge_syntax::workers::WorkPriority;
use std::collections::HashMap;

async fn extraction_links(
    language: SyntaxLanguage,
    old: &str,
    new: &str,
) -> Vec<forge_diff::extraction::Extraction> {
    let engine = DiffEngine::new(CacheLimits::default(), 4);
    let source = sources(old, new);
    let (before, after) = syntax(&engine.source_analysis(), &source, language).await;
    let diff = engine
        .compare_with_syntax(
            source,
            Some(before.clone()),
            Some(after.clone()),
            WorkPriority::Visible,
        )
        .await
        .unwrap();
    forge_diff::extraction::detect(&diff, &before, &after)
}

#[tokio::test]
async fn extraction_attaches_only_complete_deleted_comment_siblings() {
    let original = "function run(data) {\n  const output = data.map(item => {\n    const price = item.cost()\n    const tax = item.tax()\n    return price + tax\n  })\n  use(output)\n}\n";
    let replacement = "function run(data) {\n  const output = convert(data)\n  use(output)\n}\n/** Convert prices. */\nfunction convert(data) {\n  const price = item.cost()\n  const tax = item.tax()\n  return price + tax\n}\n";
    for (prefix, expected) in [
        ("  // A\n  // B\n", 2),
        ("  /* A\n   * B */\n", 2),
        ("  // Separated\n\n", 0),
        ("    // Other indent\n", 0),
        ("  audit() // Trailing\n", 0),
        ("  /* first */ /* second */\n", 0),
    ] {
        let old = original.replace("  const output", &format!("{prefix}  const output"));
        let links = extraction_links(SyntaxLanguage::Typescript, &old, replacement).await;
        assert_eq!(links.len(), 1, "{prefix}");
        let link = &links[0];
        assert_eq!(
            link.original.start - link.source_start,
            expected,
            "{prefix}"
        );
        assert_eq!(
            link.moved.contains_key(&link.heading),
            expected > 0,
            "{prefix}"
        );
    }
    for keep in ["  // Original\n", "  // Rewritten\n"] {
        let old = original.replace("  const output", "  // Original\n  const output");
        let new = replacement.replace("  const output", &format!("{keep}  const output"));
        let links = extraction_links(SyntaxLanguage::Typescript, &old, &new).await;
        assert_eq!(links[0].source_start, links[0].original.start);
    }
}

#[tokio::test]
async fn rust_extraction_carries_crlf_comments_to_the_documented_helper() {
    let old = "fn dispatch(current: &Order) {\n    // Check capacity.\n    let total = {\n        let count = current.items.len();\n        let limit = current.capacity();\n        count > limit\n    };\n    use_value(total);\n}\n";
    let new = "fn dispatch(current: &Order) {\n    let total = calculate(current);\n    use_value(total);\n}\n\n/// Check available capacity.\nfn calculate(order: &Order) -> bool {\n    let count = order.items.len();\n    let limit = order.capacity();\n    count > limit\n}\n";
    let links = extraction_links(
        SyntaxLanguage::Rust,
        &old.replace('\n', "\r\n"),
        &new.replace('\n', "\r\n"),
    )
    .await;
    assert_eq!(links[0].source_start, 1);
    assert_eq!(links[0].heading, 5);
    assert_eq!(links[0].moved[&5].counterpart, Some(1));
}

#[tokio::test]
async fn rust_extractions_resolve_receivers_and_reject_lookalikes() {
    let old = r#"fn dispatch(current: &Order) {
    let total = {
        let count = current.items.len();
        let limit = current.capacity();
        count > limit
    };
    use_value(total);
}
"#;
    let new = r#"fn dispatch(current: &Order) {
    let total = calculate(current);
    use_value(total);
}

fn calculate(order: &Order) -> bool {
    let count = order.items.len();
    let limit = order.capacity();
    count >= limit
}
"#;
    let wrap = |text: &str| {
        format!(
            "impl Service {{\n{}}}\n",
            text.replace("dispatch(", "dispatch(&self, ")
                .replace("fn calculate(", "fn calculate(&self, ")
                .replace("= calculate(", "= self.calculate(")
        )
    };
    for (left, right) in [
        (old.to_string(), new.to_string()),
        (wrap(old), wrap(new)),
        (
            wrap(old),
            wrap(new)
                .replace("self.calculate", "Self::calculate")
                .replace("fn calculate(&self, ", "fn calculate("),
        ),
        (old.replace('\n', "\r\n"), new.replace('\n', "\r\n")),
    ] {
        let links = extraction_links(SyntaxLanguage::Rust, &left, &right).await;
        assert_eq!(links.len(), 1, "{right}");
        let link = &links[0];
        let renamed = &link.moved[&(link.destination.start + 1)];
        assert_eq!(renamed.inline.as_ref().unwrap()[0].text, "current");
        assert!(
            !link.moved[&(link.destination.start + 3)].spans.is_empty(),
            "operator edit must remain visible"
        );
    }
    for right in [
        wrap(new).replace("self.calculate", "other.calculate"),
        wrap(new).replace("fn calculate", "}\nimpl Other {\nfn calculate"),
        wrap(new).replace("let total =", "let mut total ="),
        wrap(new).replace("self.calculate(current)", "self.calculate()"),
        wrap(new).replace("fn calculate", "fn unrelated() {}\nfn calculate"),
    ] {
        assert!(
            extraction_links(SyntaxLanguage::Rust, &wrap(old), &right)
                .await
                .is_empty(),
            "{right}"
        );
    }
}

#[tokio::test]
async fn extraction_rejects_shared_names_without_matching_operations() {
    let old = "function run(data) {\n  const output = data.map(item => {\n    const price = item.price + item.fee\n    return normalize(price, item.currency)\n  })\n  use(output)\n}\n";
    let new = "function run(data) {\n  const output = convert(data)\n  use(output)\n}\nfunction convert(data) {\n  const price = item(price, item, fee)\n  return [normalize, price, item, currency]\n}\n";
    assert!(
        extraction_links(SyntaxLanguage::Javascript, old, new)
            .await
            .is_empty()
    );
    let original = "function run(data) {\n  const output = data.map(item => {\n    const price = item.cost()\n    const tax = item.tax()\n    return price + tax\n  })\n  use(output)\n}\n";
    let replacement = "function run(data) {\n  const output = convert(data)\n  use(output)\n}\nfunction convert(data) {\n  const price = item.reset()\n  const tax = item.remove()\n  return price * tax\n}\n";
    assert!(
        extraction_links(SyntaxLanguage::Javascript, original, replacement)
            .await
            .is_empty(),
        "shared declaration prefixes are insufficient"
    );
    let shadow = "function run(data) {\n  const convert = factory()\n  const output = convert(data)\n  use(output)\n}\nfunction convert(data) {\n  const price = item.cost()\n  const tax = item.tax()\n  return price + tax\n}\n";
    assert!(
        extraction_links(SyntaxLanguage::Javascript, original, shadow)
            .await
            .is_empty(),
        "local binding shadows the helper"
    );
}

#[tokio::test]
async fn extraction_requires_a_unique_new_helper_and_shared_body() {
    let old = r#"export class Service {
  dispatch() {
    if (!ready) return current

    // Validate the request.
    const values = waiting.map((item) => {
      const slot = current.slots.find(entry => entry.id === item.id)
      if (!slot) throw new Error("Missing slot")
      if (slot.date > clock.today(now)) {
        throw new Error("Too early")
      }
      return { orderId: id, warehouse: item.warehouse, date: slot.date }
    })
    consume(values)
  }
}
"#;
    let new = r#"export class Service {
  dispatch() {
    if (!ready) {
      return current
    }

    const values = this.prepare(current, waiting, now)

    consume(values)
  }

  /** Validate the slots. */
  private prepare(order: Order, waiting: Item[], now: number) {
    const result = []
    const today = clock.today(now)
    for (const item of waiting) {
      const slot = order.slots.find(entry => entry.id === item.id)
      if (!slot) {
        throw new Error("Missing slot")
      }
      if (slot.date > today) {
        throw new Error("Too early")
      }
      result.push({
        orderId: order.id,
        warehouse: item.warehouse,
        date: slot.date,
      })
    }
    return result
  }
}
"#;
    let engine = DiffEngine::new(CacheLimits::default(), 4);
    for (before_text, after_text, expected) in [
        (old.to_owned(), new.to_owned(), true),
        (
            old.to_owned(),
            new.replace("this.prepare(", "external.prepare("),
            false,
        ),
        (
            old.to_owned(),
            new.replace(
                "  private prepare",
                "  private prepare() {}\n  private prepare",
            ),
            false,
        ),
        (
            old.replace("  dispatch()", "  private prepare() {}\n  dispatch()"),
            new.to_owned(),
            false,
        ),
        (
            old.to_owned(),
            format!(
                "{}    return calculate(order, waiting)\n  }}\n}}\n",
                new.split("    const result").next().unwrap()
            ),
            false,
        ),
    ] {
        let source = sources(&before_text, &after_text);
        let (before, after) = syntax(
            &engine.source_analysis(),
            &source,
            SyntaxLanguage::Typescript,
        )
        .await;
        let diff = engine
            .compare_with_syntax(
                source,
                Some(before.clone()),
                Some(after.clone()),
                WorkPriority::Visible,
            )
            .await
            .unwrap();
        let links = forge_diff::extraction::detect(&diff, &before, &after);
        assert_eq!(
            links.len(),
            usize::from(expected),
            "{:?}",
            diff.hunks()
                .iter()
                .map(|h| (&h.old_lines, &h.new_lines))
                .collect::<Vec<_>>()
        );
        if expected {
            let link = &links[0];
            assert_eq!(link.original, 5..13);
            assert_eq!(link.call, 6);
            assert_eq!(link.destination, 12..31);
            let comment = link
                .moved
                .get(&11)
                .expect("compare attached source comment at helper");
            assert_eq!(comment.counterpart, Some(4));
            assert!(
                comment
                    .inline
                    .as_ref()
                    .unwrap()
                    .iter()
                    .any(|span| span.text.contains("request"))
            );
            assert_eq!(
                link.edits.len(),
                3,
                "the adjacent deletion participates in staging"
            );
            assert_eq!(link.moved[&16].inline.as_ref().unwrap()[0].text, "current");
            assert_eq!(
                link.moved[&18].structural.as_ref().unwrap().change,
                forge_diff::structural::Change::Preserved
            );
            assert_eq!(
                link.moved[&19],
                forge_diff::intraline::LineComparison::default(),
                "new brace around preserved throw uses ordinary delimiter emphasis"
            );
            assert_eq!(
                link.moved[&22].counterpart,
                Some(10),
                "preserved closing brace follows its original guard"
            );
            assert!(
                !link.moved.contains_key(&27),
                "new push owns its closing delimiters"
            );
            assert!(!link.moved.contains_key(&13));
            assert!(
                link.moved[&24].inline.as_ref().unwrap().is_empty(),
                "do not repeat the old object on a new property"
            );
            assert!(!link.moved[&24].spans.is_empty(), "order.id is qualified");
            assert_eq!(
                link.moved[&25].counterpart, None,
                "print an old line once even when split"
            );
            assert!(link.moved[&25].inline.as_ref().unwrap().is_empty());
        }
    }
}

#[tokio::test]
async fn syntax_alignment_precedes_blank_lines_and_round_trips_both_sources() {
    let old = "function dispatch() {\r\n  if (!ready) return current\r\n\r\n  // validate\r\n  const handoffs = waiting.map((shipment) => {\r\n    return shipment.id\r\n  })\r\n  use(handoffs)\r\n}\r\n";
    let new = "function dispatch() {\r\n  if (!ready) {\r\n    return current\r\n  }\r\n\r\n  const handoffs = prepare(current, waiting)\r\n\r\n  use(handoffs)\r\n}";
    let engine = DiffEngine::new(CacheLimits::default(), 4);
    let source = sources(old, new);
    let (before, after) = syntax(
        &engine.source_analysis(),
        &source,
        SyntaxLanguage::Typescript,
    )
    .await;
    let diff = engine
        .compare_with_syntax(
            source,
            Some(before.clone()),
            Some(after.clone()),
            WorkPriority::Visible,
        )
        .await
        .unwrap();
    let index = diff
        .hunks()
        .iter()
        .position(|h| h.old_lines.contains(&4) && h.new_lines.contains(&5))
        .expect("one write hunk for the matched declaration");
    let hunk = &diff.hunks()[index];
    let rows = forge_diff::structural::compare(&diff, index, &before, &after, None).unwrap();
    let row = &rows[hunk.old_lines.len() + 5 - hunk.new_lines.start];
    let unit = row.structural.as_ref().unwrap();
    assert_eq!(unit.old, 4..7);
    assert_eq!(unit.new, 5..6);
    assert_eq!(unit.change, forge_diff::structural::Change::Added);
    assert_eq!(row.counterpart, None);
    let selected = EditSelection::capture(&diff, &[hunk.id], EditDirection::Forward).unwrap();
    let expected = format!(
        "{}{}{}",
        &old[..old.find("  const handoffs").unwrap()],
        "  const handoffs = prepare(current, waiting)\r\n",
        &old[old.find("  use(handoffs)").unwrap()..]
    );
    assert_eq!(selected.apply().unwrap().after().text(), expected);
    let all = diff.hunks().iter().map(|h| h.id).collect::<Vec<_>>();
    for (direction, expected) in [(EditDirection::Forward, new), (EditDirection::Reverse, old)] {
        let edit = EditSelection::capture(&diff, &all, direction).unwrap();
        assert_eq!(edit.apply().unwrap().after().bytes(), expected.as_bytes());
    }
}

#[test]
fn selected_pair_keeps_its_position_in_both_directions() {
    let analysis = comparison(
        "quota = 4\nprice = 2\n",
        "announce()\nquota = 8\nprice = 7\n",
    );
    let mut selected = HunkLineSelection::default();
    selected.include_pair(0, 1);
    let selected = HashMap::from([(analysis.hunks()[0].id, selected)]);
    for (direction, expected) in [
        (EditDirection::Forward, "quota = 8\nprice = 2\n"),
        (EditDirection::Reverse, "announce()\nquota = 4\nprice = 7\n"),
    ] {
        let edit = EditSelection::capture_lines(&analysis, &selected, direction).unwrap();
        assert_eq!(edit.apply().unwrap().after().text(), expected);
    }
}
const BEFORE: &str =
    "fn a() {\n    setup();\n    x1();\n    x2();\n    x3();\n    x4();\n    finish();\n}\n";
const AFTER: &str = "fn a() {\n    setup();\n    helper();\n    finish();\n}\n\nfn helper() {\n    x1();\n    x2();\n    x3();\n    x4();\n}\n";
const LUA_BEFORE: &str = "function a() end\n\ndo\n  prepare()\nend\n\nfunction b() end\n";
const LUA_AFTER: &str =
    "function a() end\n\nlocal function helper()\n  prepare()\nend\n\nfunction b() end\n";

fn sources(old: &str, new: &str) -> SourcePair {
    let version = |source: &str| {
        SourceVersion::new(source.as_bytes().to_owned(), Representation::Raw).unwrap()
    };
    SourcePair {
        old: version(old),
        new: version(new),
    }
}

async fn syntax(
    engine: &std::sync::Arc<SourceAnalysis>,
    source: &SourcePair,
    language: SyntaxLanguage,
) -> (HighlightedSource, HighlightedSource) {
    let request = |source| ParseRequest {
        source,
        language,
        priority: WorkPriority::Visible,
        deadline: None,
    };
    let (old, new) = tokio::join!(
        engine.analyze(request(source.old.clone())),
        engine.analyze(request(source.new.clone()))
    );
    (old.unwrap(), new.unwrap())
}

#[tokio::test]
async fn partition_bounds_every_hunk_and_reproduces_the_new_source() {
    let engine = DiffEngine::new(CacheLimits::default(), 4);
    let syntax_engine = SourceAnalysis::new(engine.analysis_pool());
    let budget = WorkBudget::new(0, None);
    for (old, new, language) in [
        (BEFORE, AFTER, SyntaxLanguage::Rust),
        (LUA_BEFORE, LUA_AFTER, SyntaxLanguage::Lua),
    ] {
        let source = sources(old, new);
        let (before, after) = syntax(&syntax_engine, &source, language).await;
        let partition = DeclarationPartition::between(&before, &after, &budget)
            .unwrap()
            .unwrap();
        let raw = compute_partitioned_hunks(source, &partition, &budget).unwrap();
        for hunk in raw.hunks() {
            for anchor in &partition.anchors {
                assert!(!(hunk.old_lines.start < anchor.old && anchor.old < hunk.old_lines.end));
                assert!(!(hunk.new_lines.start < anchor.new && anchor.new < hunk.new_lines.end));
            }
        }
        let all = raw.hunks().iter().map(|hunk| hunk.id).collect::<Vec<_>>();
        let edit = EditSelection::capture(&raw, &all, EditDirection::Forward).unwrap();
        assert_eq!(edit.apply().unwrap().after().text(), new);
    }
}

#[tokio::test]
async fn extract_function_keeps_moved_lines_out_of_context() {
    let engine = DiffEngine::new(CacheLimits::default(), 4);
    let syntax_engine = SourceAnalysis::new(engine.analysis_pool());
    let source = sources(BEFORE, AFTER);
    let (old, new) = syntax(&syntax_engine, &source, SyntaxLanguage::Rust).await;
    let raw = engine
        .compare_with_syntax(
            source.clone(),
            Some(old.clone()),
            Some(new.clone()),
            WorkPriority::Visible,
        )
        .await
        .unwrap();
    assert_eq!(
        raw.hunks()
            .iter()
            .map(|hunk| (hunk.old_lines.clone(), hunk.new_lines.clone()))
            .collect::<Vec<_>>(),
        [(2..6, 2..3), (8..8, 5..12)]
    );
    let lines = engine
        .compare(DiffRequest {
            source,
            priority: WorkPriority::Visible,
            matcher: DiffMatcher::Lines,
        })
        .await
        .unwrap();
    assert_ne!(raw.line_counts(), lines.line_counts());
}

#[tokio::test]
async fn scoped_extraction_can_apply_only_the_new_helper() {
    let engine = DiffEngine::new(CacheLimits::default(), 4);
    let syntax_engine = SourceAnalysis::new(engine.analysis_pool());
    let after = AFTER.replace("\n\nfn helper", "\nfn helper");
    let source = sources(BEFORE, &after);
    let (old, new) = syntax(&syntax_engine, &source, SyntaxLanguage::Rust).await;
    let raw = engine
        .compare_with_syntax(
            source,
            Some(old.clone()),
            Some(new.clone()),
            WorkPriority::Visible,
        )
        .await
        .unwrap();
    let comparison = SourceComparison::analyze(&raw, Some(&old), Some(&new)).unwrap();
    let selected = [raw.hunks()[1].id];
    let edit = EditSelection::capture_scoped(
        &raw,
        &selected,
        EditDirection::Forward,
        &comparison,
        Some(&["/function_item:helper"]),
        DiffVisibility::All,
    )
    .unwrap();
    let helper = &after[after.find("fn helper").unwrap()..];
    assert_eq!(
        edit.apply().unwrap().after().text(),
        format!("{BEFORE}{helper}")
    );
}

#[tokio::test]
async fn an_unpaired_lua_function_cannot_claim_a_block_opener() {
    let engine = DiffEngine::new(CacheLimits::default(), 4);
    let syntax_engine = SourceAnalysis::new(engine.analysis_pool());
    let source = sources(LUA_BEFORE, LUA_AFTER);
    let (old, new) = syntax(&syntax_engine, &source, SyntaxLanguage::Lua).await;
    let raw = engine
        .compare_with_syntax(
            source,
            Some(old.clone()),
            Some(new.clone()),
            WorkPriority::Visible,
        )
        .await
        .unwrap();
    assert_eq!(raw.hunks().len(), 1);
    let hunk = &raw.hunks()[0];
    assert_eq!(
        (hunk.old_lines.clone(), hunk.new_lines.clone()),
        (2..3, 2..3)
    );
    let comparison = SourceComparison::analyze(&raw, Some(&old), Some(&new)).unwrap();
    let error = EditSelection::capture_scoped(
        &raw,
        &[hunk.id],
        EditDirection::Forward,
        &comparison,
        Some(&["/function_declaration:helper"]),
        DiffVisibility::All,
    );
    assert!(matches!(error, Err(EditError::AmbiguousScope)));
    let edit = EditSelection::capture(&raw, &[hunk.id], EditDirection::Forward).unwrap();
    assert_eq!(edit.apply().unwrap().after().text(), LUA_AFTER);
}

#[tokio::test]
async fn repeated_and_reordered_siblings_are_only_paired_in_order() {
    let old = "fn same() {}\nfn a() {}\nfn b() {}\nfn same() {}\n";
    let new = "fn same() {}\nfn b() {}\nfn a() {}\nfn same() {}\n";
    let engine = DiffEngine::new(Default::default(), 4);
    let syntax_engine = SourceAnalysis::new(engine.analysis_pool());
    let source = sources(old, new);
    let (old, new) = syntax(&syntax_engine, &source, SyntaxLanguage::Rust).await;
    let partition = DeclarationPartition::between(&old, &new, &WorkBudget::new(0, None))
        .unwrap()
        .unwrap();
    assert_eq!(partition.anchors.len(), 2);
    let left = partition.anchors[0];
    assert!(matches!((left.old, left.new), (1, 2) | (2, 1)));
}

#[tokio::test]
async fn anchors_follow_valid_declaration_boundaries_without_overlapping_siblings() {
    let engine = DiffEngine::new(Default::default(), 4);
    let syntax_engine = SourceAnalysis::new(engine.analysis_pool());
    for (language, before, after, expected) in [
        (
            SyntaxLanguage::Rust,
            "impl Owner {\n    fn a() {\n        before();\n    }\n    fn b() {}\n}\n",
            "impl Owner {\n    fn a() {\n        after();\n    }\n    fn b() {}\n}\n",
            &[0, 1, 4, 5, 6].map(|line| LineAnchor {
                old: line,
                new: line,
            })[..],
        ),
        (
            SyntaxLanguage::Rust,
            "fn bad() { let = ; }\nfn stable() {}\n",
            "fn bad() { let value = 1; }\nfn stable() {}\n",
            &[1, 2].map(|line| LineAnchor {
                old: line,
                new: line,
            })[..],
        ),
        (
            SyntaxLanguage::Rust,
            "fn a() {} fn b() {}\nfn stable() {}\n",
            "fn a() {}\nfn b() {}\nfn stable() {}\n",
            &[
                LineAnchor { old: 0, new: 0 },
                LineAnchor { old: 1, new: 1 },
                LineAnchor { old: 1, new: 2 },
                LineAnchor { old: 2, new: 3 },
            ][..],
        ),
        (
            SyntaxLanguage::Typescript,
            "function run() {\n  const value = read();\n}\n",
            "function run() {\n  const value = get();\n}\n",
            &[0, 3].map(|line| LineAnchor {
                old: line,
                new: line,
            })[..],
        ),
    ] {
        let source = sources(before, after);
        let (old, new) = syntax(&syntax_engine, &source, language).await;
        let partition = DeclarationPartition::between(&old, &new, &WorkBudget::new(0, None))
            .unwrap()
            .unwrap();
        assert_eq!(partition.anchors, expected, "{before:?} -> {after:?}");
    }
}

fn comparison(before: &str, after: &str) -> RawDiff {
    compute_hunks(SourcePair {
        old: SourceVersion::new(before.as_bytes().to_vec(), Representation::GitCanonical).unwrap(),
        new: SourceVersion::new(after.as_bytes().to_vec(), Representation::GitCanonical).unwrap(),
    })
}

#[test]
fn every_subset_preserves_unselected_bytes_and_inverts_exactly() {
    for terminator in ["\n", "\r\n"] {
        for final_newline in [false, true] {
            let before = (0..12)
                .map(|line| format!("line {line}"))
                .collect::<Vec<_>>();
            let mut after = before.clone();
            after[1] = "replacement α".into();
            after[5] = "two\ninserted".replace('\n', terminator);
            after.remove(9);
            let suffix = if final_newline { terminator } else { "" };
            let before = before.join(terminator) + suffix;
            let after = after.join(terminator) + suffix;
            let analysis = comparison(&before, &after);
            assert_eq!(analysis.hunks().len(), 3);
            for mask in 0..8 {
                let selected: Vec<_> = analysis
                    .hunks()
                    .iter()
                    .enumerate()
                    .filter(|(index, _)| mask & (1 << index) != 0)
                    .map(|(_, hunk)| hunk.id)
                    .collect();
                let captured =
                    EditSelection::capture(&analysis, &selected, EditDirection::Forward).unwrap();
                let applied = captured.apply().unwrap();
                assert_eq!(
                    applied.inverse().apply().unwrap().after().bytes(),
                    before.as_bytes()
                );
                let mut reference = before.as_bytes().to_vec();
                for hunk in analysis
                    .hunks()
                    .iter()
                    .rev()
                    .filter(|hunk| selected.contains(&hunk.id))
                {
                    reference.splice(
                        hunk.old_bytes.clone(),
                        after.as_bytes()[hunk.new_bytes.clone()].iter().copied(),
                    );
                }
                assert_eq!(applied.after().bytes(), reference);
            }
        }
    }
}

#[test]
fn partial_lines_select_each_side_and_preserve_line_endings() {
    let analysis = comparison(
        "opening\r\nold one\r\nold two",
        "opening\r\nnew one\r\nnew two",
    );
    let hunk = analysis.hunks()[0].id;
    let mut selected = HunkLineSelection::default();
    selected.include(SourceSide::Old, 1);
    selected.include(SourceSide::New, 2);
    let selected = HashMap::from([(hunk, selected)]);
    for (direction, expected) in [
        (EditDirection::Forward, "opening\r\nold two\r\nnew two"),
        (EditDirection::Reverse, "opening\r\nold one\r\nnew one\r\n"),
    ] {
        let edit = EditSelection::capture_lines(&analysis, &selected, direction).unwrap();
        let applied = edit.apply().unwrap();
        assert_eq!(applied.after().text(), expected);
        assert_eq!(
            applied.inverse().apply().unwrap().after().text(),
            edit.before().text()
        );
    }
}

#[test]
fn partial_line_deletions_of_identical_rows_rebase_independently() {
    let analysis = comparison("before\nduplicate\nduplicate\nafter\n", "before\nafter\n");
    let hunk = analysis.hunks()[0].id;
    let capture = |line| {
        let mut selected = HunkLineSelection::default();
        selected.include(SourceSide::Old, line);
        EditSelection::capture_lines(
            &analysis,
            &HashMap::from([(hunk, selected)]),
            EditDirection::Forward,
        )
        .unwrap()
    };
    let first = capture(1).apply().unwrap();
    assert_eq!(first.after().text(), "before\nduplicate\nafter\n");
    let second = capture(2).rebase_over(&first).unwrap();
    assert_eq!(second.apply().unwrap().after().text(), "before\nafter\n");
}

#[test]
fn pending_edits_survive_insertions_and_rollback_without_new_hunk_ids() {
    let analysis = comparison("a\nb\nc\nd\ne\nf\n", "a\ninsert\nb\nc\nd\nchanged\nf\n");
    assert_eq!(analysis.hunks().len(), 2);
    let first =
        EditSelection::capture(&analysis, &[analysis.hunks()[0].id], EditDirection::Forward)
            .unwrap();
    let second =
        EditSelection::capture(&analysis, &[analysis.hunks()[1].id], EditDirection::Forward)
            .unwrap();
    let applied = first.apply().unwrap();
    let rebased = second.rebase_over(&applied).unwrap();
    assert_eq!(
        rebased.apply().unwrap().after().bytes(),
        analysis.source().new.bytes()
    );
    let reverted = applied.inverse().apply().unwrap();
    assert_eq!(
        rebased
            .rebase_over(&reverted)
            .unwrap()
            .apply()
            .unwrap()
            .after()
            .bytes(),
        second.apply().unwrap().after().bytes()
    );
    assert!(first.rebase_over(&applied).unwrap().is_empty());
}

#[test]
fn foreign_and_conflicting_edits_cannot_change_selection() {
    let first = comparison("same\n", "first\n");
    let second = comparison("same\n", "second\n");
    assert!(matches!(
        EditSelection::capture(&first, &[second.hunks()[0].id], EditDirection::Forward),
        Err(EditError::UnknownHunk)
    ));
    let first =
        EditSelection::capture(&first, &[first.hunks()[0].id], EditDirection::Forward).unwrap();
    let second =
        EditSelection::capture(&second, &[second.hunks()[0].id], EditDirection::Forward).unwrap();
    assert!(matches!(
        second.rebase_over(&first.apply().unwrap()),
        Err(EditError::Overlap)
    ));
}

#[test]
fn saved_patch_source_coverage_checks_unchanged_gaps_and_exact_terminators() {
    let patch =
        UnifiedPatch::parse("--- a/source.rs\n+++ b/source.rs\n@@ -2 +2 @@\n-before\n+after\n")
            .unwrap();
    assert!(patch.file[0].matches_source(&sources(
        "prefix\nbefore\nsuffix\n",
        "prefix\nafter\nsuffix\n"
    )));
    for pair in [
        sources("prefix\nbefore\nsuffix\n", "other\nafter\nsuffix\n"),
        sources("prefix\nbefore\nsuffix\n", "prefix\nafter\nother\n"),
        sources("prefix\nbefore\nsuffix\n", "prefix\nafter\nsuffix"),
        sources("prefix\nwrong\nsuffix\n", "prefix\nafter\nsuffix\n"),
        sources("prefix\nbefore\nsuffix\n", "prefix\nafter\n"),
    ] {
        assert!(!patch.file[0].matches_source(&pair));
    }
    let crlf =
        UnifiedPatch::parse("--- a/source.rs\n+++ b/source.rs\n@@ -1 +1 @@\n-before\r\n+after\r\n")
            .unwrap();
    assert!(crlf.file[0].matches_source(&sources("before\r\n", "after\r\n")));
    assert!(!crlf.file[0].matches_source(&sources("before\n", "after\n")));
    let eof = UnifiedPatch::parse("--- a/source.rs\n+++ b/source.rs\n@@ -1 +1 @@\n-before\n\\ No newline at end of file\n+after\n\\ No newline at end of file\n").unwrap();
    assert!(eof.file[0].matches_source(&sources("before", "after")));
    assert!(!eof.file[0].matches_source(&sources("before\n", "after")));
}
