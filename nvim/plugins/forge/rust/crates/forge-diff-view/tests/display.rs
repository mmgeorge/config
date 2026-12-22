use forge_diff_view::cursor::{DisplayCursor};
use forge_diff::source::DocumentPair;
use forge_diff::test_support::retain;

use forge_diff::cache::AnalysisHandle;
use forge_diff::{ChunkLimits, DisplayRow, DisplayState};
use forge_syntax::source::{Representation, SourceVersion};

#[test]
fn combined_rows_preserve_pure_deletions_and_fall_back_together() {
    let source = diff("send(茶, x)\n", "send(茶)\n");
    let mut cursor = DisplayCursor::new(source.clone(), 3);
    cursor.enable_inline_replacements();
    let mut limited = cursor.clone();
    let rows = drain(
        &mut cursor,
        ChunkLimits {
            rows: 1,
            ..Default::default()
        },
    );
    assert_eq!(rows.len(), 1);
    let deleted = rows[0].comparison.inline.as_ref().unwrap();
    assert_eq!(deleted.len(), 1);
    assert_eq!(deleted[0].column, "send(茶".len());
    assert_eq!(deleted[0].text, ", x");
    let original = source.source().old().text();
    assert!(std::ptr::eq(deleted[0].text.as_str(), &original["send(茶".len()..original.len() - 2]));
    let separate = drain(
        &mut limited,
        ChunkLimits {
            decorations: 1,
            ..Default::default()
        },
    );
    assert_eq!(separate.len(), 2);
    assert!(separate.iter().all(|row| row.comparison.inline.is_none()));
}

#[test]
fn paired_rows_survive_decoration_limits_and_a_missing_final_newline() {
    let source = diff("before\r\nsend(x)", "before\r\nsend(x, y)");
    let rows = drain(
        &mut DisplayCursor::new(source, 3).with_line_context(),
        ChunkLimits {
            rows: 1,
            decorations: 1,
            ..Default::default()
        },
    );
    assert_eq!(rows[1].comparison.counterpart, Some(1));
    assert_eq!(rows[2].comparison.counterpart, Some(1));
    assert!(rows[2].comparison.spans.is_empty());
    assert_eq!(
        rows[2].comparison.fallback,
        Some(forge_diff::FallbackReason::DecorationLimit)
    );
    assert_eq!(rows[1].raw_id, rows[2].raw_id);
    assert!(rows[1].new_coordinate().is_none());
    assert!(rows[2].old_coordinate().is_none());
}

#[test]
fn paired_rows_charge_terminators_only_for_source_admission() {
    let padding = " ".repeat(8192 - "send(1)".len());
    let old = format!("{padding}send(1)");
    let new = format!("{padding}send(2)");
    let source = diff(&format!("{old}\n"), &format!("{new}\n"));
    let rows = drain(&mut DisplayCursor::new(source, 3), Default::default());
    assert_eq!(
        rows[0].comparison.fallback,
        Some(forge_diff::FallbackReason::ByteLimit)
    );
    assert_eq!(rows[0].comparison.counterpart, None);
    let patch = format!("@@ -1 +1 @@\n-{old}\n+{new}\n");
    let hunk = forge_diff::patch::PatchHunk::parse_at_header(&patch).unwrap();
    let saved = hunk.comparisons();
    assert_eq!(saved[0].counterpart, Some(0));
}

fn diff(old: &str, new: &str) -> AnalysisHandle {
    retain(DocumentPair::Both(
        SourceVersion::new(old.as_bytes().to_vec(), Representation::Raw).unwrap(),
        SourceVersion::new(new.as_bytes().to_vec(), Representation::Raw).unwrap(),
    ).exact())
}

fn drain(cursor: &mut DisplayCursor, limits: ChunkLimits) -> Vec<DisplayRow> {
    let mut rows = Vec::new();
    for _ in 0..10000 {
        let chunk = cursor.next_rows(limits);
        assert!(chunk.rows.len() <= limits.rows.min(ChunkLimits::MAX.rows).min(limits.decorations));
        assert!(chunk.rows.len() == 1 || chunk.text_bytes <= limits.text_bytes.min(ChunkLimits::MAX.text_bytes));
        assert!(chunk.decorations <= limits.decorations.min(ChunkLimits::MAX.decorations));
        assert_eq!(
            chunk.decorations,
            chunk
                .rows
                .iter()
                .map(|row| row.comparison.spans.len()
                    + row.comparison.inline.as_ref().map_or(0, Vec::len)
                    + 1)
                .sum::<usize>()
        );
        assert_eq!(
            chunk.text_bytes,
            chunk
                .rows
                .iter()
                .map(|row| row.text.len() + 1)
                .sum::<usize>()
        );
        rows.extend(chunk.rows);
        match chunk.state {
            DisplayState::Complete => return rows,
            DisplayState::More => {}
        }
    }
    panic!("cursor did not terminate");
}

#[test]
fn intraline_pairs_shifted_rows_across_pages() {
    let source = diff(
        "ring_bell()\nquota = reserve(4)\n",
        "quota = reserve(8)\nseal_crate()\n",
    );
    let rows = drain(
        &mut DisplayCursor::new(source, 3),
        ChunkLimits {
            rows: 1,
            ..ChunkLimits::default()
        },
    );
    let changed = rows
        .iter()
        .map(|row| {
            row.comparison
                .spans
                .iter()
                .map(|range| &row.text[range.clone()])
                .collect::<String>()
        })
        .collect::<Vec<_>>();
    assert_eq!(changed, ["", "4", "8", ""]);
}

#[test]
fn compact_context_preserves_changed_spans_across_insertions_and_deletions() {
    let fixture = [
        "",
        "a\n",
        "b\r\n",
        "a\nb\n",
        "b\na\n",
        "a\r\nb",
        "\n\na\n",
        "🙂\na\n",
    ];
    for old in fixture {
        for new in fixture {
            let source = diff(old, new);
            if source.hunks().is_empty() {
                continue;
            }
            let old_range = source.hunks().first().unwrap().old_lines.start
                ..source.hunks().last().unwrap().old_lines.end;
            let new_range = source.hunks().first().unwrap().new_lines.start
                ..source.hunks().last().unwrap().new_lines.end;
            let rows = drain(
                &mut DisplayCursor::new(source, usize::MAX),
                ChunkLimits {
                    rows: 1,
                    ..ChunkLimits::default()
                },
            );
            let old_lines = old.split_inclusive('\n').collect::<Vec<_>>();
            let new_lines = new.split_inclusive('\n').collect::<Vec<_>>();
            assert_eq!(
                rows.iter()
                    .filter_map(|row| row.old_coordinate().map(|coordinate| coordinate.line))
                    .collect::<Vec<_>>(),
                old_range.collect::<Vec<_>>()
            );
            assert_eq!(
                rows.iter()
                    .filter_map(|row| row.new_coordinate().map(|coordinate| coordinate.line))
                    .collect::<Vec<_>>(),
                new_range.collect::<Vec<_>>()
            );
            for row in rows {
                for (coordinate, lines) in [
                    (row.old_coordinate(), &old_lines),
                    (row.new_coordinate(), &new_lines),
                ] {
                    if let Some(coordinate) = coordinate {
                        let line = lines[coordinate.line];
                        let text = line
                            .strip_suffix('\n')
                            .map(|text| text.strip_suffix('\r').unwrap_or(text))
                            .unwrap_or(line);
                        assert_eq!(row.text.as_str(), text);
                    }
                }
            }
        }
    }
}

#[test]
fn grouped_review_preserves_display_only_edit_identity() {
    let old = (0..36).map(|i| format!("item {i}\n")).collect::<String>();
    let new = old.replace("item 6\n", "first\n")
        .replace("item 9\n", "")
        .replace("item 28\n", "last\nitem 28\n");
    let source = |text: String| SourceVersion::new(text.into_bytes(), Representation::DisplayOnly).unwrap();
    let handle = retain(DocumentPair::Both(source(old), source(new)).exact());
    let file = DisplayCursor::new(handle.clone(), 3);
    assert!(file.group(1).is_none());
    let mut cursor = DisplayCursor::grouped_review(handle, 3, |_, _| None, |_, _| true);
    assert!(cursor.group(2).is_none());
    let first = cursor.group(0).unwrap();
    let last = cursor.group(1).unwrap();
    let group = file.group(0).unwrap();
    assert_eq!(first.counts.0 + last.counts.0, group.counts.0);
    assert_eq!(first.counts.1 + last.counts.1, group.counts.1);
    assert!(first.raw_ids.iter().chain(&last.raw_ids).eq(&group.raw_ids));
    let rows = drain(&mut cursor.clone(), ChunkLimits { rows: 1, ..Default::default() });
    assert_eq!(rows, drain(&mut cursor, Default::default()));
    let old_lines = rows.iter().filter_map(|row| row.old_coordinate().map(|c| c.line)).collect::<Vec<_>>();
    assert_eq!(old_lines, (3..13).chain(25..31).collect::<Vec<_>>());
}

#[test]
fn paged_unicode_rows_share_the_original_bytes() {
    let diff = diff("茶\r\n😄a\n", "茶\r\n😁a\n");
    let rows = drain(
        &mut DisplayCursor::new(diff.clone(), 3).with_line_context(),
        ChunkLimits { rows: 1, ..Default::default() },
    );
    let before = diff.source().old().text();
    let after = diff.source().new_side().text();
    assert_eq!(rows.len(), 3);
    for (row, original) in rows.iter().zip([&before[..3], &before[5..10], &after[5..10]]) {
        assert!(std::ptr::eq(row.text.as_str(), original));
        assert!(std::ptr::eq(row.clone().text.as_str(), original));
    }
}
