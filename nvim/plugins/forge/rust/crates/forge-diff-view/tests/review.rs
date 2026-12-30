use {
  forge_buffer::{
    ContractError,
    identity::{FoldId, InputSequence},
    node::{NodeDisplay, NodeKind, NodeState},
    width::{LayoutWidth, WidthProfile},
  },
  forge_diff_view::{
    file_header::{FileChange, line_count_suffix},
    presentation::{CommitRole, CommitSummary},
    view::{
      expansion::{ExpansionState, OpenIntent},
      model::NodeRef,
    },
  },
};

#[test]
fn head_summary_keeps_the_source_branch_and_clips_unicode_subjects() {
  let subject = "界".repeat(100);
  let summary = CommitSummary {
    oid: "ac65289fe0000000000000000000000000000000",
    reference: "fork/topic",
    subject: &subject,
    role: CommitRole::Head,
  };
  let chunks = summary.chunks(0);
  let text: String = chunks.iter().map(|chunk| chunk.text.as_str()).collect();
  assert_eq!(text, format!("ac65289 fork/topic {}…", "界".repeat(80)));
  assert_eq!(chunks[0].capture, "ForgeStatusObjectId");
  assert_eq!(chunks[2].capture, "ForgeStatusBranch");
}

#[test]
fn file_header_fits_path_and_counts_in_display_cells() -> Result<(), ContractError> {
  let path = "workspace/project/src/界.rs";
  for (columns, expected) in [
    (80, "Modified workspace/project/src/界.rs +12 -3"),
    (27, "Modified …/src/界.rs +12 -3"),
    (4, "….rs"),
  ] {
    let profile = WidthProfile {
      columns,
      ..WidthProfile::default()
    };
    let width = LayoutWidth::from(&profile);
    let chunks =
      FileChange::Modified.fitted_header(width, path, line_count_suffix(12, 3).to_vec())?;
    let row: String = chunks.iter().map(|chunk| chunk.text.as_str()).collect();
    assert_eq!(row, expected);
    assert!(width.cells(&row, 0)? <= columns);
  }
  Ok(())
}

#[test]
fn continuation_obeys_latest_intent_and_retirement() {
  let mut node = NodeState::new(FoldId("file".into()), NodeKind::File, NodeDisplay::Heading);
  node.more = true;
  node.generation = 4;
  let open = OpenIntent {
    generation: 4,
    sequence: InputSequence(71),
    open: true,
  };
  let close = OpenIntent {
    sequence: InputSequence(72),
    open: false,
    ..open
  };
  let mut view = ExpansionState::default();
  assert!(view.admit(&node, open));
  assert!(view.admit(&node, close));
  node.loaded_rows = 128;
  view.settle(
    &NodeRef {
      id: node.id.clone(),
      generation: open.generation,
    },
    open.sequence,
  );
  assert!(view.current(&node.id, close));
  assert!(!view.admit(&node, open));
  node.generation += 1;
  let next = OpenIntent {
    generation: 5,
    sequence: InputSequence(73),
    ..open
  };
  assert!(view.admit(&node, next));
  assert!(!view.admit(&node, close));
  view.retire(&NodeRef {
    id: node.id.clone(),
    generation: 4,
  });
  assert!(view.current(&node.id, next));
  view.settle(
    &NodeRef {
      id: node.id.clone(),
      generation: next.generation,
    },
    next.sequence,
  );
  assert!(!view.current(&node.id, next));
}
