use super::*;
use forge_buffer::block::{BufferBlock, TextPosition};
use forge_buffer::identity::BlockId;
use forge_buffer::text::BufferText;

fn block(text: &str) -> Result<BufferBlock> {
    Ok(BufferBlock {
        id: BlockId("body".into()),
        text: BufferText::from_rows([text])?,
        metadata: Default::default(),
    })
}

fn open() -> Result<OpenPresentation<()>> {
    let id = DocumentId("transcript".into());
    let view = ViewId("first".into());
    let width = WidthProfile::default();
    let entries = vec![TranscriptEntry {
        id: "exchange".into(),
        block: vec![block("first")?],
    }];
    let source = TranscriptDocument::open_projected(
        id.clone(),
        "session".into(),
        0,
        entries,
        view.clone(),
        width.clone(),
    )?;
    OpenPresentation::new(id, view, width, source, DisplayRegistry::default(), false)
}

#[test]
fn a_retained_prefix_cannot_bridge_a_gap_in_visible_revisions() -> Result<()> {
    let mut view = open()?;
    let initial = view.sections.document.document.revision();
    view.apply_activity(vec![block("second")?])?;
    view.apply_activity(vec![block("third")?])?;
    let current = view.sections.document.document.revision();
    let (patches, snapshot) = view.sync(initial)?;
    assert!(snapshot.is_none());
    assert_eq!(patches.len(), 2);
    assert!(std::ptr::eq(patches[0], &view.pending[0].0));
    let (_, bytes) = view.pending.pop_back().context("missing patch")?;
    view.pending_bytes -= bytes;
    let (patches, snapshot) = view.sync(initial)?;
    assert!(patches.is_empty());
    assert_eq!(snapshot.context("missing snapshot")?.revision, current);
    assert!(view.sync(DocumentRevision(current.0 + 1)).is_err());
    Ok(())
}

#[test]
fn only_successful_input_advances_the_addressed_view() -> Result<()> {
    let mut view = open()?;
    let mut input = DocumentInput {
        document: view.transcript_id.clone(),
        revision: view.sections.document.document.revision(),
        view: ViewId("first".into()),
        sequence: InputSequence(1),
        action: "navigate".into(),
        block: BlockId("body".into()),
        position: TextPosition { row: 0, column: 0 },
        target: None,
    };
    let activation = |_: &TargetId| Activation::CurrentRevision;
    view.validate_input(&input, activation)?;
    assert!(view.validate_input(&input, activation).is_err());
    input.view = ViewId("second".into());
    view.register(input.view.clone());
    assert!(
        view.status_action::<()>(&input.view, input.sequence, || anyhow::bail!(
            "missing target"
        ))
        .is_err()
    );
    view.validate_input(&input, activation)?;
    assert!(
        view.status_action(&input.view, input.sequence, || Ok(()))
            .is_err()
    );
    view.close_view(&input.view)?;
    input.sequence = InputSequence(2);
    assert!(view.validate_input(&input, activation).is_err());
    Ok(())
}

#[test]
fn live_entries_shift_later_edits_and_release_replaced_history() -> Result<()> {
    use crate::document::TranscriptChange;
    use crate::history::{IndexedHistory, LivePosition};
    let view = open()?;
    let mut history = IndexedHistory {
        root: Default::default(),
        entries: ["exchange".into()].into(),
        expanded: [("exchange".into(), Default::default())].into(),
        body: Default::default(),
        text_body: [(BlockId("body".into()), ())].into(),
    };
    let insert = |id: &str| -> Result<_> {
        let mut item = block(id)?;
        item.id = BlockId(id.into());
        Ok(TranscriptChange::Insert {
            index: 0,
            entry: TranscriptEntry {
                id: id.into(),
                block: vec![item],
            },
        })
    };
    let changes = history.merge(
        &view,
        vec![insert("earlier")?, insert("exchange")?, insert("later")?],
        |id| {
            Some(LivePosition {
                rank: ["earlier", "exchange", "later"]
                    .iter()
                    .position(|entry| *entry == id)?,
                order: None,
                exchange: id == "exchange",
            })
        },
    )?;
    assert!(matches!(
        changes.as_slice(),
        [
            TranscriptChange::Insert { index: 0, .. },
            TranscriptChange::Replace { index: 1, .. },
            TranscriptChange::Insert { index: 2, .. },
        ]
    ));
    assert!(history.entries.is_empty());
    assert!(history.expanded.is_empty());
    assert!(history.text_body.is_empty());
    Ok(())
}
