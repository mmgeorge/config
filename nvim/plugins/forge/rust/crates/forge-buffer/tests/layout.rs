use forge_buffer::ContractError;
use forge_buffer::block::{BlockMetadata, BufferBlock};
use forge_buffer::document::BufferDocument;
use forge_buffer::identity::BlockId;
use forge_buffer::region::{BlockSpan, Boundary::*, RegionEdit};
use forge_buffer::width::{AmbiguousWidth, CellWidthRange, LayoutWidth, WidthProfile};
use forge_buffer::{identity::DocumentId, text::BufferText};

#[test]
fn continuation_width_controls_preview_indentation() -> Result<(), ContractError> {
    let row = "    one two three four five six";
    let text = BufferText::from_rows([row])?;
    for (minimum_wrapped_text_width, indent) in [(None, 0), (Some(3), 4), (Some(20), 0)] {
        let profile = WidthProfile {
            columns: 10,
            minimum_wrapped_text_width,
            ..Default::default()
        };
        let preview = profile.wrapped_row_preview(&text, 0, 0, 2)?;
        assert_eq!(
            (preview.end, preview.rows),
            profile.wrapped_prefix(row, 2, indent)?
        );
    }
    Ok(())
}

#[test]
fn clip_path_tail_keeps_nearest_directories() -> Result<(), ContractError> {
    let path = "library/main/src/studio/ConcertScore.spec.ts";
    for (columns, input, expected) in [
        (60, path, path),
        (34, path, "…/src/studio/ConcertScore.spec.ts"),
        (15, path, "…tScore.spec.ts"),
        (8, "src/👩‍💻界.spec", "…界.spec"),
    ] {
        let profile = WidthProfile {
            columns,
            ..WidthProfile::default()
        };
        let width = LayoutWidth::from(&profile);
        assert_eq!(width.clip_path_tail(input)?, expected);
        assert!(width.cells(expected, 0)? <= columns);
    }
    Ok(())
}

#[test]
fn layout_margin_keeps_custom_widths_and_tab_stops() -> Result<(), ContractError> {
    let profile = WidthProfile {
        columns: 8,
        variable_tabstop: vec![3, 5],
        ambiguous: AmbiguousWidth::Double,
        cell_width: vec![CellWidthRange {
            first: u32::from('x'),
            last: u32::from('x'),
            cells: 2,
        }],
        ..WidthProfile::default()
    };
    let layout = LayoutWidth::from(&profile).inset(3);
    assert_eq!(layout.columns(), 5);
    assert_eq!(layout.cells("\tx·", 0)?, 7);
    let narrowed = WidthProfile {
        columns: 5,
        ..profile.clone()
    };
    assert_eq!(
        layout.wrap_plain("\tx· example", 2)?,
        narrowed.wrap_plain("\tx· example", 2)?,
    );
    assert_eq!(layout.inset(usize::MAX).columns(), 1);
    assert_eq!(profile.columns, 8);
    Ok(())
}

#[test]
fn wrapped_preview_seals_only_after_its_word_or_grapheme_is_complete() -> Result<(), ContractError>
{
    let profile = WidthProfile {
        columns: 4,
        ..WidthProfile::default()
    };
    for (initial, deltas, stable) in [
        (
            "ab 👩",
            &["\u{200d}", "💻", " "][..],
            &[false, false, false, true][..],
        ),
        ("aaa❤", &["\u{fe0f}", "b"][..], &[false, false, true][..]),
    ] {
        let mut source = initial.to_owned();
        let mut text = BufferText::from_rows([initial])?;
        for (index, sealed) in stable.iter().copied().enumerate() {
            let preview = profile.wrapped_row_preview(&text, 0, 0, 1)?;
            assert_eq!(
                (preview.end, preview.rows),
                profile.wrapped_prefix(&source, 1, 0)?
            );
            assert_eq!(preview.stable, sealed, "{source:?}");
            if let Some(&delta) = deltas.get(index) {
                text = text.append_to_last_row(BufferText::from_rows([delta])?)?;
                source.push_str(delta);
            }
        }
    }
    Ok(())
}

fn block(name: &str) -> BufferBlock {
    BufferBlock {
        id: BlockId(name.into()),
        text: BufferText::from_rows([name]).unwrap(),
        metadata: BlockMetadata::default(),
    }
}

#[test]
fn region_edits_resolve_one_base_and_preserve_insertion_order() {
    let document = BufferDocument::new(
        DocumentId("review".into()),
        vec![block("heading"), block("body"), block("tail")],
    )
    .unwrap();
    let region = BlockSpan {
        start: After(BlockId("heading".into())),
        end: Before(BlockId("tail".into())),
    };
    let insert = |name| RegionEdit {
        replace: BlockSpan {
            start: region.start.clone(),
            end: region.start.clone(),
        },
        insert: vec![block(name)],
    };
    let replace = RegionEdit {
        replace: region.clone(),
        insert: vec![block("new")],
    };
    let edits = region
        .edits(&document, vec![replace.clone(), insert("a"), insert("b")])
        .unwrap();
    assert_eq!(edits.len(), 1);
    assert_eq!(edits[0].range, 1..2);
    assert_eq!(
        edits[0]
            .block
            .iter()
            .map(|item| item.id.0.as_str())
            .collect::<Vec<_>>(),
        ["a", "b", "new"]
    );
    assert!(
        region
            .edits(&document, vec![replace.clone(), replace])
            .is_err()
    );
    for start in [
        DocumentStart,
        DocumentEnd,
        Before(BlockId("retired".into())),
    ] {
        let change = RegionEdit {
            replace: BlockSpan {
                start,
                end: region.end.clone(),
            },
            insert: vec![],
        };
        assert!(region.edits(&document, vec![change]).is_err());
    }
}
