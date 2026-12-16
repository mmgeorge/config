use forge_diff::intraline::{
    FallbackReason, IntralinePolicy, IntralineResult, compare_replacement, proposed_emphasis,
};
use forge_diff::line_matching::{LinePair, match_lines};

#[test]
fn record_identity_prevents_a_shift_from_pairing_different_dates() {
    let old = ["18", "19", "21", "22", "23"].map(|day| {
        format!(r#"{{ warehouse: id, date: "2026-12-{day}", cutoff: 13, units: 8, booked: 0 }},"#)
    });
    let new = ["18", "21", "22", "22", "23"].map(|day| {
        format!(r#"{{ warehouse: id, date: "2026-12-{day}", cutoff: 14, units: 9, booked: 0 }},"#)
    });
    check_pairs(
        &old.each_ref().map(String::as_str),
        &new.each_ref().map(String::as_str),
        &[(0, 0), (2, 1), (4, 4)],
    );
}

#[test]
fn unique_declared_name_survives_an_inlined_condition() {
    check_pairs(
        &[
            "const eligible = request.tier === 'contract' && amount >= 12_000",
            "const credit = eligible ? 300 : 0",
        ],
        &["const credit = request.tier === 'contract' && amount >= 14_000 ? 375 : 0"],
        &[(1, 0)],
    );
}

#[test]
fn numeric_replacements_and_identifiers_have_whole_word_spans() {
    let old = "const price = claims ? 975 : 725";
    let new = "const price = requested ? 1050 : 790";
    let spans = proposed_emphasis(Default::default(), old, new).unwrap();
    let words: Vec<_> = spans.into_iter().map(|range| &new[range]).collect();
    assert_eq!(words, ["requested", "1050", "790"]);
}

fn check_pairs(old: &[&str], new: &[&str], expected: &[(usize, usize)]) {
    let pairs = |left: &[&str], right: &[&str]| {
        match_lines(Default::default(), left, right)
            .unwrap()
            .into_iter()
            .map(|pair| (pair.old, pair.new))
            .collect::<Vec<_>>()
    };
    assert_eq!(pairs(old, new), expected);
    let reversed: Vec<_> = expected.iter().map(|&(a, b)| (b, a)).collect();
    assert_eq!(pairs(new, old), reversed);
}

#[test]
fn intraline_recovers_unequal_and_shifted_edits() {
    check_pairs(
        &["unlock_gate()", "stamp_ticket(\"east\")", "close_gate()"],
        &["stamp_ticket(\"west\")"],
        &[(1, 0)],
    );
    check_pairs(
        &["ring_bell()", "quota = reserve(4)"],
        &["quota = reserve(8)", "seal_crate()"],
        &[(1, 0)],
    );
}

#[test]
fn property_renames_do_not_steal_exact_or_ambiguous_partners() {
    check_pairs(&["sourceChanged: handler,"], &["onSourceChanged: handler,", "sourceChanged: wrapped(handler),"], &[(0, 1)]);
    check_pairs(&["sourceChanged: handler,"], &["aSourceChanged: handler,", "bSourceChanged: handler,"], &[]);
    check_pairs(&["sourceChanged: load,"], &["onSourceChange: save,"], &[]);
    check_pairs(&["enabled: false,"], &["visible: false,"], &[]);
}

#[test]
fn intraline_prefers_stronger_later_evidence_and_keeps_common_pairs() {
    check_pairs(&["emit(x, 1)", "emit(x, 2, z)"], &["emit(x, 2)"], &[(1, 0)]);
    check_pairs(
        &["open(1)", "close(1)", "flush(1)"],
        &["close(2)", "open(2)", "flush(2)"],
        &[(2, 2)],
    );
    check_pairs(&["emit(1)", "emit(2)"], &["emit(3)"], &[]);
}

#[test]
fn intraline_keeps_only_pairs_in_every_longest_ordered_subset() {
    let old = ["a(1)", "b(1)", "c(1)", "d(1)"];
    let edited = ["a(2)", "b(2)", "c(2)", "d(2)"];
    for order in [[1, 0, 2, 3], [3, 0, 1, 2], [1, 3, 0, 2], [3, 2, 1, 0]] {
        let new = order.map(|index| edited[index]);
        let subsets = (0..16).map(|mask| {
            order
                .iter()
                .enumerate()
                .filter(|(index, _)| mask & (1 << index) != 0)
                .map(|(new, &old)| (old, new))
                .collect::<Vec<_>>()
        });
        let ordered: Vec<_> = subsets.filter(|pairs| pairs.is_sorted()).collect();
        let longest = ordered.iter().map(Vec::len).max().unwrap();
        let mut optimal = ordered.iter().filter(|pairs| pairs.len() == longest);
        let mut expected = optimal.next().unwrap().clone();
        for alternative in optimal {
            expected.retain(|pair| alternative.contains(pair));
        }
        check_pairs(&old, &new, &expected);
    }
}

#[test]
fn intraline_does_not_resolve_duplicates_by_position_or_elimination() {
    check_pairs(&["emit(x)", "emit(x)"], &["emit(y)", "emit(y)"], &[]);
    check_pairs(
        &["emit(x, 2, z)", "emit(x, 2, z)", "emit(x, 1)"],
        &["emit(x, 2)"],
        &[],
    );
    check_pairs(
        &["emit(\"tick\")", "emit(\"tick\")", "flush(1)"],
        &["emit(\"tock\")", "flush(2)"],
        &[(2, 1)],
    );
}

#[test]
fn intraline_requires_a_subject_or_ordered_content() {
    for (old, new) in [
        ("left.save(x)", "right.save(x)"),
        ("a = reserve(4)", "b = reserve(4)"),
        ("  }", "  ]"),
        ("the east", "east the"),
        ("a a a", "a a"),
        (
            "save(user)",
            "save(user, permissions, options, metadata, timeout, callback)",
        ),
    ] {
        check_pairs(&[old], &[new], &[]);
    }
    check_pairs(&["if count > 0"], &["if count >= 0"], &[(0, 0)]);
    check_pairs(&["the east gate"], &["the west gate"], &[(0, 0)]);
    check_pairs(&["timeout = 30"], &["timeout = 60"], &[(0, 0)]);
}

#[test]
fn intraline_preserves_utf8_and_one_sided_ranges() {
    let old = ["send(x)", "price(\"茶\", 4)"];
    let new = ["send(x, y)", "price(\"茶\", 8)"];
    let IntralineResult::Emphasis {
        old: removed,
        new: added,
    } = compare_replacement(Default::default(), &old, &new).emphasis
    else {
        panic!("expected emphasis")
    };
    assert!(removed[0].is_empty());
    assert_eq!(&new[0][added[0][0].clone()], ", y");
    assert_eq!(&old[1][removed[1][0].clone()], "4");
    assert_eq!(&new[1][added[1][0].clone()], "8");
}

#[test]
fn intraline_retains_pairs_when_span_overflow_discards_the_batch() {
    let policy = IntralinePolicy {
        output_spans: 3,
        ..Default::default()
    };
    let old = ["open(1)", "close(1)"];
    let new = ["open(2)", "close(2)"];
    assert_eq!(match_lines(policy, &old, &new).unwrap().len(), 2);
    assert_eq!(
        compare_replacement(policy, &old, &new).emphasis,
        IntralineResult::LineStyle(FallbackReason::SpanLimit)
    );
}

#[test]
fn intraline_admission_precedes_candidate_selection() {
    let policy = IntralinePolicy {
        line_pairs: 1,
        input_bytes: 6,
        output_spans: 1,
    };
    assert_eq!(
        match_lines(policy, &[], &["x"]),
        Err(FallbackReason::UnpairedLines)
    );
    assert_eq!(
        match_lines(policy, &["x"], &["y", "z"]),
        Err(FallbackReason::PairLimit)
    );
    assert_eq!(
        match_lines(policy, &["a()"], &["ab()"]),
        Err(FallbackReason::ByteLimit)
    );
    assert_eq!(
        match_lines(policy, &["a()"], &["\0"]),
        Err(FallbackReason::InvalidLine)
    );
    assert_eq!(
        proposed_emphasis(policy, "a()", "b()"),
        Err(FallbackReason::SpanLimit)
    );
    let ranges = proposed_emphasis(Default::default(), "a()", "b()").unwrap();
    assert_eq!(ranges.len(), 1);
    assert_eq!(ranges[0], 0..1);
}

#[test]
fn intraline_indexes_the_last_allowed_row_without_truncating_longer_runs() {
    let mut old = ["noise()"; 64];
    old[63] = "quota = 4";
    let new = ["quota = 8"];
    assert_eq!(
        match_lines(Default::default(), &old, &new).unwrap(),
        [LinePair { old: 63, new: 0 }]
    );
    let policy = IntralinePolicy {
        line_pairs: 65,
        ..Default::default()
    };
    assert_eq!(
        match_lines(policy, &old, &["quota = 8"; 65]),
        Err(FallbackReason::PairLimit)
    );
}
