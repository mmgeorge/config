use forge_diff::{
    comparison::{Diff, DiffOptions, Input, Location, MatchKind, Relationship, Span},
    engine::DiffEngine,
    source::{Document, DocumentId, DocumentPair, PairId},
    test_support::{ComparisonFixture, fixture},
};
use forge_syntax::{source::SourceSide, syntax::SyntaxLanguage, workers::WorkBudget};
use std::ops::Range;

fn compare(before: &str, after: &str) -> Diff {
    let source = |text: &str| Document::from_text(text, Some(SyntaxLanguage::Typescript)).unwrap();
    let (left, right) = (source(before), source(after));
    let pair = DocumentPair::Both(&left, &right);
    DiffEngine::analyze_inline(
        Input::Documents(pair, DiffOptions::default()),
        &WorkBudget::new(before.len() + after.len(), None),
    ).unwrap()
}

#[tokio::test]
async fn public_alias() {
    let input = fixture("typescript/public_alias");
    let diff = compare(&input.before, &input.after);
    let removed: Vec<_> = diff.spans().iter().filter_map(|span| match span {
        Span::Removed(old, _) => Some(old.bytes.clone()),
        _ => None,
    }).collect();
    let parameter = input.before.find("code: string").unwrap();
    assert_eq!(removed, [parameter..parameter + "code".len()]);
    let added: Vec<_> = diff.spans().iter().filter_map(|span| match span {
        Span::Added(new) => Some(&input.after[new.bytes.clone()]),
        _ => None,
    }).collect();
    assert_eq!(added, ["tracking", ": tracking"]);

    // A shorthand names both the property and the value. Only the value follows the parameter.
    let mut renames = diff.relationships().iter().filter_map(|link| match link {
        Relationship::Rename(old, new, uses) => Some((old, new, uses)),
        _ => None,
    });
    let (old, new, uses) = renames.next().expect("rename the local parameter");
    assert!(renames.next().is_none());
    let renamed = input.after.find("tracking: string").unwrap();
    assert_eq!(old.bytes, parameter..parameter + "code".len());
    assert_eq!(new.bytes, renamed..renamed + "tracking".len());
    let [(shorthand, value)] = uses.as_ref() else { panic!("expected one value use: {uses:?}") };
    let reference = input.before.find("code, copies").unwrap();
    let target = input.after.find("code: tracking").unwrap() + "code: ".len();
    assert_eq!(shorthand.bytes, reference..reference + "code".len());
    assert_eq!(value.bytes, target..target + "tracking".len());
}

#[tokio::test]
async fn split_handoff() {
    let input = fixture("typescript/split_handoff");
    let diff = compare(&input.before, &input.after);
    let edits = diff.document(PairId(0)).unwrap().hunks();
    let label = input.after.find("function printLabel").unwrap();
    let fee = input.after.find("function calculateFee").unwrap();
    // Each binding retains its own edit, including the two removed intermediates.
    let calls = &edits[..4];
    let ranges: Vec<_> = calls.iter()
        .map(|edit| (edit.old_lines.clone(), edit.new_lines.clone()))
        .collect();
    assert_eq!(ranges, [(3..4, 3..3), (4..5, 3..4), (5..6, 4..4), (6..7, 4..5)]);
    assert_eq!(&input.after[calls[0].new_bytes.start..calls[3].new_bytes.end],
        "  const label = printLabel(parcel, depot)\n  const fee = calculateFee(parcel, rate)\n");
    let extractions = diff.relationships().iter()
        .filter(|link| matches!(link, Relationship::Extraction(..)))
        .count();
    assert_eq!(extractions, 2, "extract one helper per call");
    for (statement, owner, invocation) in [
        ("const route =", label..fee, "printLabel(parcel, depot)"),
        ("const label = route", label..fee, "printLabel(parcel, depot)"),
        ("const grams =", fee..input.after.len(), "calculateFee(parcel, rate)"),
        ("const fee = grams", fee..input.after.len(), "calculateFee(parcel, rate)"),
    ] {
        let source = input.before.find(statement).unwrap();
        let destination = input.after.find(statement).unwrap();
        assert!(owner.contains(&destination));
        assert!(edits.iter().any(|edit| edit.old_bytes.is_empty() && edit.new_bytes.contains(&destination)));
        let mut claims = 0;
        for link in diff.relationships() {
            match link {
                Relationship::Extraction(old, helper, call) if old.bytes.contains(&source) => {
                    assert!(helper.bytes.contains(&destination));
                    assert!(owner.start <= helper.bytes.start && helper.bytes.end <= owner.end);
                    let argument = input.after.find(invocation).unwrap();
                    assert!(call.bytes.contains(&argument));
                    assert!(input.after[call.bytes.clone()].contains(invocation));
                    claims += 1;
                }
                Relationship::Move(old, new) if old.bytes.contains(&source) => {
                    panic!("duplicate move claim for {statement} at {new:?}");
                }
                _ => {}
            }
        }
        assert_eq!(claims, 1, "expected a unique extraction for {statement}");
    }
}

#[tokio::test]
async fn partial_parse() {
    let input = fixture("typescript/partial_parse");
    let (before, after) = (input.before.as_str(), input.after.as_str());
    let diff = compare(before, after);
    assert!(diff.matches().iter().any(|item| {
        let a = &before[diff.locations()[item.before.start].bytes.clone()];
        let b = &after[diff.locations()[item.after.start].bytes.clone()];
        item.kind == MatchKind::Structure && a.starts_with("function amount") && b.starts_with("function amount")
    }));
    assert!(diff.matches().iter().any(|item| {
        let a = &before[diff.locations()[item.before.start].bytes.clone()];
        let b = &after[diff.locations()[item.after.start].bytes.clone()];
        a.contains("base = x + 1") && b.contains("base = x + 2") && !a.contains("emit")
    }));
    assert!(!diff.matches().iter().any(|item| {
        let a = &before[diff.locations()[item.before.start].bytes.clone()];
        a.trim() == "emit(x)"
    }));
}

#[tokio::test]
async fn shadowed_rename() {
    let input = fixture("typescript/shadowed_rename");
    let (before, after) = (input.before.as_str(), input.after.as_str());
    let diff = compare(before, after);
    let links: Vec<_> = diff.relationships().iter().filter_map(|link| match link {
        Relationship::Rename(a, b, uses) => Some((a, b, uses)),
        _ => None,
    }).collect();
    assert_eq!(links.len(), 1);
    let (left, right, uses) = links[0];
    assert_eq!(&before[left.bytes.clone()], "fee");
    assert_eq!(&after[right.bytes.clone()], "cost");
    assert_eq!(uses.len(), 1);
    assert_eq!(uses[0].0.bytes.start, before.find("fee(3)").unwrap());
    assert_eq!(uses[0].1.bytes.start, after.find("cost(3)").unwrap());
}

#[tokio::test]
async fn duplicate_keys() {
    let input = fixture("typescript/duplicate_keys");
    let (before, after) = (input.before.as_str(), input.after.as_str());
    let diff = compare(before, after);
    let records: Vec<_> = diff.relationships().iter().filter_map(|link| match link {
        Relationship::Move(a, b) => Some((&before[a.bytes.clone()], &after[b.bytes.clone()])),
        _ => None,
    }).collect();
    assert_eq!(records.len(), 2);
    for (a, b) in records {
        assert_eq!(a.split(',').next(), b.split(',').next());
        assert_eq!(a.contains("price"), b.contains("price"));
    }
    let duplicate = compare(&before.replace("\"B\"", "\"A\""), &after.replace("\"B\"", "\"A\""));
    assert!(!duplicate.relationships().iter().any(|link| matches!(link, Relationship::Move(..))));
}

#[tokio::test]
async fn statement_move() {
    let input = fixture("typescript/statement_move");
    let (before, after) = (input.before.as_str(), input.after.as_str());
    let diff = compare(before, after);
    let moved: Vec<_> = diff.relationships().iter().filter_map(|link| match link {
        Relationship::Move(a, b) => Some((a, b)),
        _ => None,
    }).collect();
    assert_eq!(moved.len(), 1);
    let (a, b) = moved[0];
    assert_eq!(before[a.bytes.clone()], after[b.bytes.clone()]);
    let edits = diff.document(PairId(0)).unwrap().hunks();
    let old = edits.iter().find(|edit| edit.old_bytes.contains(&a.bytes.start)).unwrap();
    let new = edits.iter().find(|edit| edit.new_bytes.contains(&b.bytes.start)).unwrap();
    assert_ne!(old.id, new.id);
}

#[tokio::test]
async fn entry_reorder() {
    let input = fixture("typescript/entry_reorder");
    let (before, after) = (input.before.as_str(), input.after.as_str());
    let diff = compare(before, after);
    let handle = diff.handle(PairId(0)).unwrap();
    let rows = handle.structural_rows(0, false).unwrap();
    assert_eq!(rows[1].counterpart, Some(1));
    for (index, old, new) in [(2, "9", "8"), (3, "4", "5")] {
        let row = &rows[index];
        let removed = row.inline.as_ref().unwrap();
        assert_eq!(removed.len(), 1);
        assert_eq!(removed[0].text, old);
        assert_eq!(removed[0].old_line, Some(1));
        assert_eq!(row.spans.len(), 1);
        assert_eq!(&after.lines().nth(index).unwrap()[row.spans[0].clone()], new);
    }
}

#[tokio::test]
async fn token_edits() {
    let input = fixture("typescript/token_edits");
    let (before, after) = (input.before.as_str(), input.after.as_str());
    let diff = compare(before, after);
    let removed: Vec<_> = diff.spans().iter().filter_map(|span| match span {
        Span::Removed(a, Some(point)) => {
            assert!(point.bytes.is_empty() && after.is_char_boundary(point.bytes.start));
            Some(&before[a.bytes.clone()])
        }
        _ => None,
    }).collect();
    assert_eq!(removed, ["old", "975"]);
    let added: Vec<_> = diff.spans().iter().filter_map(|span| match span {
        Span::Added(a) => Some(&after[a.bytes.clone()]),
        _ => None,
    }).collect();
    assert_eq!(added, ["new", "1050, tax"]);
}

#[tokio::test]
async fn renamed_uses_follow_their_calls_after_reordering() {
    let before = "function send(tone: number) {\n  record(tone)\n  ring(tone)\n}\n";
    let after = "function send(note: number) {\n  ring(note)\n  record(note)\n}\n";
    let diff = compare(before, after);
    let references = diff.relationships().iter().find_map(|link| match link {
        Relationship::Rename(left, right, uses)
            if &before[left.bytes.clone()] == "tone" && &after[right.bytes.clone()] == "note" => Some(uses),
        _ => None,
    }).unwrap_or_else(|| panic!("missing parameter rename: {:?}", diff.relationships()));
    assert_eq!(references.len(), 2, "{:?}", diff.relationships());
    for caller in ["record(", "ring("] {
        let origin = before.find(caller).unwrap() + caller.len();
        let destination = after.find(caller).unwrap() + caller.len();
        assert!(references.iter().any(|(a, b)| a.bytes.start == origin && b.bytes.start == destination),
            "{caller} {origin} -> {destination}: {references:?}");
    }
}

#[tokio::test]
async fn repeated_keys_do_not_establish_a_unique_reorder() {
    let before = "function palette() {\n  return { ink: 7, hue: 2, ink: 7 }\n}\n";
    let after = "function palette() {\n  return {\n    ink: 8,\n    ink: 9,\n    hue: 2,\n  }\n}\n";
    let diff = compare(before, after);
    for link in diff.relationships() {
        if let Relationship::Move(left, right) = link {
            assert!(!before[left.bytes.clone()].contains("ink")
                && !after[right.bytes.clone()].contains("ink"), "{link:?}");
        }
    }
}

#[tokio::test]
async fn unicode_reflow() {
    let input = fixture("typescript/unicode_reflow");
    let (before, after) = (input.before.as_str(), input.after.as_str());
    let diff = compare(before, after);
    assert_eq!(diff.document(PairId(0)).unwrap().source().new_side().text(), after);
    for (old, new) in [("茶", "水"), ("3", "4")] {
        let start = before.find(old).unwrap();
        let target = after.find(new).unwrap();
        let removed = diff.spans().iter().filter(|span| matches!(span,
            Span::Removed(a, Some(point)) if a.bytes == (start..start + old.len())
                && point.bytes == (target..target)
        )).count();
        assert_eq!(removed, 1, "strike only {old} at {new}");
        assert!(diff.spans().iter().any(|span| matches!(span,
            Span::Added(b) if b.bytes == (target..target + new.len())
        )), "highlight only {new}");
    }
    for span in diff.spans() {
        if let Span::Retained(a, b) = span {
            assert_eq!(before[a.bytes.clone()], after[b.bytes.clone()]);
        }
    }
}

/// Check both directions so a destination cannot silently belong to another surviving line.
fn assert_partner(diff: &Diff, old: Range<usize>, new: Range<usize>) {
    let before = Location { side: SourceSide::Old, document: DocumentId(0), bytes: old };
    let after = Location { side: SourceSide::New, document: DocumentId(0), bytes: new };
    for (from, to) in [(&before, &after), (&after, &before)] {
        assert!(diff.counterparts(from).any(|partner| {
            partner.side == to.side && partner.document == to.document
                && partner.bytes.start <= to.bytes.start && partner.bytes.end >= to.bytes.end
        }), "missing correspondence {from:?} to {to:?}");
    }
}

/// Follow a distinctive fragment to its new owner through a line, token or transfer link.
fn assert_transfer(input: &ComparisonFixture, diff: &Diff, text: &str, owner: &str) {
    let old = input.before.find(text).unwrap();
    let start = input.after.find(owner).unwrap();
    let new = start + input.after[start..].find(text).unwrap();
    assert_partner(diff, old..old + text.len(), new..new + text.len());
    for link in diff.relationships() {
        if let Relationship::Move(from, to) = link && from.bytes.contains(&old) {
            assert!(to.bytes.contains(&new), "{text} moved to the wrong owner: {link:?}");
        }
    }
}

/// Keep competing declarations unresolved while retaining their actual edits.
fn assert_unclaimed(input: &ComparisonFixture, diff: &Diff, original: &str, control: &str) {
    let start = input.before.find(original).unwrap();
    let stable = input.before.find(control).unwrap();
    let edits = diff.document(PairId(0)).unwrap().hunks();
    assert!(edits.iter().any(|edit| edit.old_bytes.contains(&start)));
    assert!(edits.iter().all(|edit| !edit.old_bytes.contains(&stable)));
    for link in diff.relationships() {
        let source = match link {
            Relationship::Move(old, _) | Relationship::Extraction(old, _, _)
            | Relationship::Rename(old, _, _) => old,
        };
        assert!(source.bytes.end <= start || source.bytes.start >= stable, "{link:?}");
    }
}

/// Check the declaration and the complete set of references, excluding same-spelled controls.
fn assert_rename(
    input: &ComparisonFixture, diff: &Diff, old: &str, new: &str,
    declaration: &str, target: &str, references: &[(&str, &str)],
) {
    let mut renames = diff.relationships().iter().filter_map(|link| match link {
        Relationship::Rename(from, to, uses) => Some((from, to, uses)),
        Relationship::Move(..) | Relationship::Extraction(..) => None,
    });
    let (from, to, uses) = renames.next().unwrap_or_else(|| panic!("missing rename {old} to {new}"));
    assert!(renames.next().is_none(), "{:?}", diff.relationships());
    let ranges = |before: &str, after: &str| {
        let a = input.before.find(before).unwrap();
        let b = input.after.find(after).unwrap();
        (a..a + old.len(), b..b + new.len())
    };
    assert_eq!((from.bytes.clone(), to.bytes.clone()), ranges(declaration, target));
    assert_eq!(uses.len(), references.len(), "{uses:?}");
    for &(before, after) in references {
        let (a, b) = ranges(before, after);
        assert!(uses.iter().any(|(source, target)| source.bytes == a && target.bytes == b), "{uses:?}");
    }
}

/// Require one extraction claim per source statement, including its actual call site.
fn assert_extraction(
    input: &ComparisonFixture, diff: &Diff, statements: &[(&str, &str)], helper: &str, invocation: &str,
) {
    let owner = input.after.find(helper).unwrap();
    let call = input.after.find(invocation).unwrap();
    for &(statement, retained) in statements {
        let source = input.before.find(statement).unwrap();
        let target = owner + input.after[owner..].find(retained).unwrap();
        let mut claims = 0;
        for link in diff.relationships() {
            match link {
                Relationship::Extraction(old, body, site) if old.bytes.contains(&source) => {
                    assert!(body.bytes.start >= owner && body.bytes.contains(&target), "{link:?}");
                    assert!(site.bytes.contains(&call), "{link:?}");
                    assert!(input.after[site.bytes.clone()].contains(invocation), "{link:?}");
                    claims += 1;
                }
                Relationship::Move(old, _) if old.bytes.contains(&source) => panic!("extra move: {link:?}"),
                _ => {}
            }
        }
        assert_eq!(claims, 1, "{statement}: {:?}", diff.relationships());
    }
}

/// Expose the boundary change either as an operator substitution or one inserted equals sign.
fn assert_operator(input: &ComparisonFixture, diff: &Diff, original: &str) {
    let old = input.before.find(original).unwrap() + original.find('>').unwrap();
    let start = input.after.find(">=").unwrap();
    let mut added = diff.spans().iter().filter_map(|span| match span {
        Span::Added(at) if at.bytes.contains(&(start + 1)) => Some(at),
        _ => None,
    });
    let operator = added.next().expect("missing change at inclusive boundary");
    assert!(added.next().is_none());
    match &input.after[operator.bytes.clone()] {
        ">=" => assert_replacement(input, diff, old, ">", ">="),
        "=" | "= " => {
            // Reformatting a tight comparison inserts the first space after
            // the operator alongside the new equals sign.
            if operator.bytes.len() == 2 {
                assert!(!input.before[old + 1..].starts_with(' '));
            }
            assert!(diff.spans().iter().all(|span| !matches!(span, Span::Removed(at, _)
                if at.bytes.contains(&old))));
        }
        text => panic!("unexpected emphasis on {text:?}"),
    }
}

/// Check that a changed token has one exact strike at its replacement.
fn assert_replacement(input: &ComparisonFixture, diff: &Diff, old_start: usize, old: &str, new: &str) {
    let new_start = input.after.find(new).unwrap();
    let spans = diff.spans();
    assert_eq!(spans.iter().filter(|span| matches!(span, Span::Removed(range, Some(anchor))
        if range.bytes == (old_start..old_start + old.len()) && anchor.bytes == (new_start..new_start)
    )).count(), 1, "{old} at {new_start}: {spans:?}");
    assert!(spans.iter().any(|span| matches!(span, Span::Added(range)
        if range.bytes == (new_start..new_start + new.len()))), "{spans:?}");
}

/// Follow the relocated peak calculation past the new signal summary that reused its name.
#[tokio::test]
async fn meter_replacement() {
    let input = fixture("typescript/meter_replacement");
    let diff = compare(&input.before, &input.after);
    assert_transfer(&input, &diff, "return samples.reduce((peak", "/** Get the highest");
    assert_transfer(&input, &diff, "highest sample magnitude", "/** Get the highest");
}

/// Reject choosing a side when two new channel helpers each change the same clamp boundary.
#[tokio::test]
async fn diverging_limits() {
    let input = fixture("typescript/diverging_limits");
    let diff = compare(&input.before, &input.after);
    assert_unclaimed(&input, &diff, "function limit", "export const silence");
}

/// Rename the inner length without renaming the same-spelled global or its use.
#[tokio::test]
async fn track_collision() {
    let input = fixture("typescript/track_collision");
    let diff = compare(&input.before, &input.after);
    assert_rename(&input, &diff, "lengthInBars", "bars", "lengthInBars:", "bars:", &[("lengthInBars *", "bars *")]);
}

/// Reject a tempting nearby rename when a remote candidate has the same body.
#[tokio::test]
async fn distant_gate() {
    let input = fixture("typescript/distant_gate");
    let diff = compare(&input.before, &input.after);
    assert_unclaimed(&input, &diff, "function audible", "function range");
}

/// Keep one combined route ambiguous when both old destinations supplied the same mix.
#[tokio::test]
async fn missing_route_tag() {
    let input = fixture("typescript/missing_route_tag");
    let diff = compare(&input.before, &input.after);
    assert_unclaimed(&input, &diff, "function rear", "export const channelCount");
}

/// Show a knob crossing from the input bank to the output bank at the same line number.
#[tokio::test]
async fn switch_bank() {
    let input = fixture("typescript/switch_bank");
    let diff = compare(&input.before, &input.after);
    assert_transfer(&input, &diff, "gain = 8", "class Outputs");
    assert_transfer(&input, &diff, "mute = false", "class Outputs");
}

/// Keep descendant fields in place when only their owner changes name.
#[tokio::test]
async fn mixer_owner() {
    let input = fixture("typescript/mixer_owner");
    let diff = compare(&input.before, &input.after);
    assert_rename(&input, &diff, "Mixer", "Balance", "Mixer {", "Balance {", &[("Mixer()", "Balance()")]);
    assert!(!diff.relationships().iter().any(|link| matches!(link, Relationship::Move(..))));
}

/// Keep the gain calculation visible when it starts using the per-track parameter.
#[tokio::test]
async fn nested_gain() {
    let input = fixture("typescript/nested_gain");
    let diff = compare(&input.before, &input.after);
    let old = input.before.find("const scale").unwrap();
    let new = input.after.find("const scale").unwrap();
    let hunks = diff.document(PairId(0)).unwrap().hunks();
    assert!(hunks.iter().any(|edit| edit.old_bytes.contains(&old)));
    assert!(hunks.iter().any(|edit| edit.new_bytes.contains(&new)));
    assert!(!diff.relationships().iter().any(|link| matches!(link, Relationship::Rename(..))));
}

/// Track the calculation into its helper despite the renamed intermediate.
#[tokio::test]
async fn timing_local() {
    let input = fixture("typescript/timing_local");
    let diff = compare(&input.before, &input.after);
    assert_extraction(&input, &diff,
        &[("const seconds", "const elapsed"), ("const millis", "const millis")],
        "function duration", "duration(tempo, beats)");
}

/// Keep the divisor attached to the sample rate when an extracted helper takes the count first.
#[tokio::test]
async fn ordered_arguments() {
    let input = fixture("typescript/ordered_arguments");
    let diff = compare(&input.before, &input.after);
    assert_extraction(&input, &diff,
        &[("const elapsed", "const elapsed"), ("const frame", "const frame")],
        "function frameAt", "frameAt(count, rate)");
}

/// Avoid double ownership of the common peak when two helpers duplicate its calculation.
#[tokio::test]
async fn shared_peak() {
    let input = fixture("typescript/shared_peak");
    let diff = compare(&input.before, &input.after);
    let shared = input.before.find("const peak").unwrap();
    let owners = diff.relationships().iter().filter(|link| match link {
        Relationship::Extraction(old, _, _) | Relationship::Move(old, _) => old.bytes.contains(&shared),
        Relationship::Rename(..) => false,
    }).count();
    assert!(owners <= 1, "{:?}", diff.relationships());
    assert_transfer(&input, &diff, "const clipped", "function ceiling");
    assert_transfer(&input, &diff, "const lost", "function overflow");
}

/// Preserve the independent offset correction alongside a helper extraction.
#[tokio::test]
async fn caller_offset() {
    let input = fixture("typescript/caller_offset");
    let diff = compare(&input.before, &input.after);
    assert_extraction(&input, &diff,
        &[("const frames", "const frames"), ("const beat", "const beat")],
        "function wholeBeat", "wholeBeat(ticks)");
    assert_replacement(&input, &diff, input.before.find('2').unwrap(), "2", "3");
}

/// Inline two independent bounds in their respective argument positions.
#[tokio::test]
async fn inline_bounds() {
    let input = fixture("typescript/inline_bounds");
    let diff = compare(&input.before, &input.after);
    assert_transfer(&input, &diff, "Math.max", "function cue");
    assert_transfer(&input, &diff, "Math.min", "function cue");
}

/// Follow the moved threshold predicate and expose the changed comparison at its destination.
#[tokio::test]
async fn shifted_threshold() {
    let input = fixture("typescript/shifted_threshold");
    let diff = compare(&input.before, &input.after);
    assert_transfer(&input, &diff, "const magnitude", "function clips");
    assert_rename(&input, &diff, "exceeds", "clips", "exceeds(peak:", "clips(peak:", &[("exceeds(1)", "clips(1)")]);
    assert_operator(&input, &diff, "magnitude > 1");
}

#[test]
fn similar_predicate_with_different_callers_is_not_a_rename() {
    let input = fixture("typescript/shifted_threshold");
    let after = input.after.replace("const warning = clips(1)", "const stereo = clips(2)");
    let diff = compare(&input.before, &after);
    assert!(!diff.relationships().iter().any(|link| matches!(link, Relationship::Rename(..))));
    forge_diff::test_support::assert_inverse(&diff, &input.before, &after);
}

#[test]
fn changed_argument_order_must_explain_the_extracted_body() {
    let input = fixture("typescript/ordered_arguments");
    let after = input.after.replace("frameAt(count, rate)", "frameAt(rate, count)");
    let diff = compare(&input.before, &after);
    assert!(!diff.relationships().iter().any(|link| matches!(link, Relationship::Extraction(..))));
    forge_diff::test_support::assert_inverse(&diff, &input.before, &after);
}

/// Preserve the cue bounds when introducing a parameter object.
#[tokio::test]
async fn parameter_range() {
    let input = fixture("typescript/parameter_range");
    let diff = compare(&input.before, &input.after);
    assert_transfer(&input, &diff, "samples.slice", "function excerpt");
    assert_transfer(&input, &diff, "take,", "const verse");
    assert!(!diff.relationships().iter().any(|link| matches!(link, Relationship::Rename(..))));
    for field in ["start: 1", "end: 3"] {
        let at = input.after.find(field).unwrap();
        assert!(diff.spans().iter().any(|span| matches!(span, Span::Added(new)
            if new.bytes.contains(&at))), "missing field {field}");
    }
}

/// Keep recording and idle messages distinct after inverting the guard.
#[tokio::test]
async fn early_release() {
    let input = fixture("typescript/early_release");
    let diff = compare(&input.before, &input.after);
    for message in ["\"recording\"", "\"playing\"", "\"idle\""] {
        assert_transfer(&input, &diff, message, "function statusText");
    }
}

/// Keep the final send outside the condition that now gates clipping reports.
#[tokio::test]
async fn limit_guard() {
    let input = fixture("typescript/limit_guard");
    let diff = compare(&input.before, &input.after);
    assert_transfer(&input, &diff, "send(peak)", "if (peak >= 1)");
    let condition = input.after.find("if (peak").unwrap();
    let reset = input.after.find("send(0)").unwrap();
    let hunks = diff.document(PairId(0)).unwrap().hunks();
    assert!(hunks.iter().any(|edit| edit.new_bytes.contains(&condition)));
    assert!(hunks.iter().all(|edit| !edit.new_bytes.contains(&reset)));
}

/// Expose the formerly conditional queue flush and preserve the existing final flush.
#[tokio::test]
async fn always_flush() {
    let input = fixture("typescript/always_flush");
    let diff = compare(&input.before, &input.after);
    let first = input.before.find("flush()").unwrap();
    let last = input.before.rfind("flush()").unwrap();
    let guard = input.before.find("if (queued)").unwrap();
    let edits = diff.document(PairId(0)).unwrap().hunks();
    assert!(edits.iter().any(|edit| edit.old_bytes.contains(&guard)));
    assert!(edits.iter().all(|edit| !edit.old_bytes.contains(&last)));
    let target = input.after.find("flush()").unwrap();
    assert_partner(&diff, first..first + 7, target..target + 7);
}

/// Bind reordered pan positions to their actual channels.
#[tokio::test]
async fn named_pan() {
    let input = fixture("typescript/named_pan");
    let diff = compare(&input.before, &input.after);
    assert_transfer(&input, &diff, "0.2", "const spread");
    assert_transfer(&input, &diff, "0.8", "const spread");
    assert!(!diff.relationships().iter().any(|link| matches!(link, Relationship::Rename(..))));
    for token in ["0.2", "0.8"] {
        let at = input.after.find(token).unwrap();
        assert!(diff.spans().iter().all(|span| !matches!(span, Span::Added(new)
            if new.bytes.contains(&at))), "{token} was already present: {:?}", diff.spans());
    }
}

/// Keep the limiter comparison attached to the new loop body and preserve the unbounded total.
#[tokio::test]
async fn nested_limiter() {
    let input = fixture("typescript/nested_limiter");
    let diff = compare(&input.before, &input.after);
    assert_transfer(&input, &diff, "clipped++", "for (const peak");
    assert_operator(&input, &diff, "peak > 1");
}

/// Keep the threshold edit visible after reformatting the entire predicate.
#[tokio::test]
async fn formatted_cutoff() {
    let input = fixture("typescript/formatted_cutoff");
    let diff = compare(&input.before, &input.after);
    assert_operator(&input, &diff, "value>0.75");
}

/// Remove only the middle send level while wrapping the surviving channels.
#[tokio::test]
async fn wrapped_channel() {
    let input = fixture("typescript/wrapped_channel");
    let diff = compare(&input.before, &input.after);
    let origin = input.before.rfind("preview").unwrap();
    let target = input.after.rfind("preview").unwrap();
    assert_partner(&diff, origin..origin + 7, target..target + 7);
    let deleted = input.before.rfind("booth").unwrap();
    assert!(diff.spans().iter().any(|span| matches!(span, Span::Removed(old, _)
        if old.bytes.contains(&deleted) && !old.bytes.contains(&origin))));
}

/// Keep the item and index parameters attached when a required identifier is introduced.
#[tokio::test]
async fn wrapped_constraint() {
    let input = fixture("typescript/wrapped_constraint");
    let diff = compare(&input.before, &input.after);
    for parameter in ["clips: Clip[]", "index: number", "fallback: Clip"] {
        assert_transfer(&input, &diff, parameter, "function selected");
    }
    let constraint = input.after.find("extends").unwrap();
    assert!(diff.spans().iter().any(|span| matches!(span, Span::Added(new)
        if new.bytes.contains(&constraint))));
}

/// Expose the stricter gain guard inside the moved and reindented monitor.
#[tokio::test]
async fn sheltered_gate() {
    let input = fixture("typescript/sheltered_gate");
    let diff = compare(&input.before, &input.after);
    assert_operator(&input, &diff, "peak > 0.99");
    assert_transfer(&input, &diff, "Check the meter alarm.", "class Monitor");
}

/// Preserve the default tempo value when renaming its same-spelled type.
#[tokio::test]
async fn tempo_namespace() {
    let input = fixture("typescript/tempo_namespace");
    let diff = compare(&input.before, &input.after);
    assert_rename(&input, &diff, "Tempo", "Pulse", "Tempo = { bpm: number", "Pulse = { bpm: number",
        &[("Tempo = Tempo", "Pulse = Tempo")]);
}
