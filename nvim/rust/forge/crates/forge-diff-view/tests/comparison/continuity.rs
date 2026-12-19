//! Preserve source identities when a statement changes owner or layout.
use super::{Comparison, Row, compare, engine, frame, one_row, rows};
use forge_diff::test_support::fixture;
use forge_diff_view::view::DiffViewOptions;

async fn typescript(case: &str) -> Comparison {
    let input = fixture(&format!("typescript/{case}"));
    compare(&engine(Default::default()), &input.before, &input.after, input.language).await
}

fn revised(rows: &[Row], line: usize) -> &Row {
    let mut matches = rows.iter().filter(|row| row.new == Some(line));
    let row = matches.next().unwrap_or_else(|| panic!("missing revised line {line}"));
    assert!(matches.next().is_none(), "duplicate revised line {line}");
    row
}

#[tokio::test]
async fn shadowed_rename() {
    let comparison = typescript("shadowed_rename").await;
    let view = comparison.combined();
    let mut visible = view.reconfigure(DiffViewOptions {
        hide_rename_references: false,
        ..view.options()
    }).unwrap();
    let actual = rows(&frame(&mut visible, one_row()), 0);
    for (line, column) in [(1, 9), (2, 24)] {
        let row = revised(&actual, line);
        assert_eq!(row.old, Some(line));
        assert_eq!(row.removed, [(column, "fee".to_owned())]);
        assert_eq!(row.added, [(column, "cost".to_owned())]);
    }
    let shadow = revised(&actual, 3);
    assert_eq!(shadow.old, Some(3));
    assert!(shadow.removed.is_empty() && shadow.added.is_empty(), "{shadow:?}");
}

#[tokio::test]
async fn extracted_component() {
    let input = fixture("tsx/extract_price");
    let comparison = compare(&engine(Default::default()), &input.before, &input.after, input.language).await;
    let mut view = comparison.combined();
    let blocks = frame(&mut view, one_row());
    let actual = rows(&blocks, 0);
    for line in [7, 13] {
        let row = revised(&actual, line);
        assert_eq!(row.old, Some(7));
        assert_eq!(row.text, input.after.lines().nth(line - 1).unwrap());
    }
    assert!(blocks.iter().flat_map(|block| block.text.wire_rows()).any(|line| line.contains("extracted L7–7")));
    view.toggle_extraction(6).unwrap();
    let expanded = rows(&frame(&mut view, one_row()), 0);
    let original = input.before.lines().nth(6).unwrap();
    assert_eq!(expanded.iter().filter(|row| row.old == Some(7) && row.kind == '-' && row.text == original).count(), 1);
    view.toggle_extraction(6).unwrap();
    assert_eq!(frame(&mut view, one_row()), blocks);
}

#[tokio::test]
async fn split_handoff() {
    let comparison = typescript("split_handoff").await;
    let mut view = comparison.combined();
    let actual = rows(&frame(&mut view, one_row()), 0);
    for (old, new) in [(4, 10), (5, 11), (6, 16), (7, 17)] {
        let row = revised(&actual, new);
        assert_eq!(row.old, Some(old), "{row:?}");
        assert!(row.removed.is_empty() && row.added.is_empty(), "{row:?}");
        assert!(!actual.iter().any(|other| other.old == Some(old) && other.new.is_none()));
    }
    for (line, column, call) in [(4, 16, "printLabel(parcel, depot)"), (5, 14, "calculateFee(parcel, rate)")] {
        let row = revised(&actual, line);
        assert_eq!(row.added, [(column, call.to_owned())]);
        assert_eq!(row.removed, [(column, "<inline>".to_owned())]);
    }
    for (call, original) in [(4, 4..=5), (5, 6..=7)] {
        view.toggle_extraction(call - 1).unwrap();
        let expanded = rows(&frame(&mut view, one_row()), 0);
        for line in original {
            assert_eq!(expanded.iter().filter(|row| row.old == Some(line) && row.kind == '-').count(), 1,
                "missing original line {line} for expanded call {call}");
        }
        view.toggle_extraction(call - 1).unwrap();
        assert_eq!(rows(&frame(&mut view, one_row()), 0), actual);
    }
}

#[tokio::test]
async fn unicode_reflow() {
    let comparison = typescript("unicode_reflow").await;
    let actual = rows(&frame(&mut comparison.combined(), one_row()), 0);
    let opening = revised(&actual, 2);
    assert_eq!(opening.old, Some(2));
    assert!(opening.removed.is_empty(), "{opening:?}");
    for (line, column, old, new) in [(3, 8, "3", "4"), (4, 12, "茶", "水")] {
        let row = revised(&actual, line);
        assert_eq!(row.removed, [(column, old.to_owned())]);
        assert_eq!(row.added, [(column, new.to_owned())]);
    }
    assert_eq!(revised(&actual, 6).old, Some(3));
}

#[tokio::test]
async fn swapped_charges() {
    let comparison = typescript("swapped_charges").await;
    let actual = rows(&frame(&mut comparison.combined(), one_row()), 0);
    assert_eq!(revised(&actual, 56).old, Some(57));
    assert_eq!(revised(&actual, 57).old, Some(56));
    let total = revised(&actual, 74);
    assert_eq!(total.old, Some(73));
    assert_eq!(total.text, "    return base + priority + handling + islandTransfer - credit");
    assert!(total.removed.is_empty(), "priority survives the reorder: {total:?}");
    assert_eq!(total.added, [(37, " + islandTransfer".to_owned())]);
}

#[tokio::test]
async fn publish_before_finish() {
    let comparison = typescript("reducer_extraction").await;
    let actual = rows(&frame(&mut comparison.combined(), one_row()), 0);
    let publish = revised(&actual, 180);
    assert_eq!(publish.text, "    const snapshot = this.publish(order, events)");
    let [(4, declaration)] = publish.added.as_slice() else { panic!("{publish:?}") };
    assert_eq!(declaration.trim_end(), "const snapshot =");
    assert!(publish.removed.is_empty(), "{publish:?}");
    assert_eq!(revised(&actual, 181).old, Some(174));
    let result = revised(&actual, 184);
    assert_eq!(result.text, "    return snapshot");
    assert_eq!(result.added, [(11, "snapshot".to_owned())]);
    assert!(result.removed.is_empty(), "the call survives on line 180: {result:?}");
}
