use std::{fs, path::Path};

use forge_buffer::{identity::DocumentId, patch::BufferSnapshot};
use forge_git::test_support::{git, stage, stage_and_commit};
use forge_status::{
    StatusAction, StatusInput, StatusLocation, StatusSection, StatusSelection, StatusService,
    StatusSnapshot,
};

use super::{OpenStatus, body, body_location, captured, file, fixture, input};

const BASE: &str = "top\na\nb\nc\nd\ne\nf\ng\nh\nbottom\n";

#[tokio::test]
async fn discarding_the_middle_line_keeps_its_neighbors() {
    let added = ("old\n", "old\nfirst\nmiddle\nlast\n", "old\nfirst\nlast\n");
    let modified = (
        "first = 1\nmiddle = 1\nlast = 1\n",
        "first = 2\nmiddle = 2\nlast = 2\n",
        "first = 2\nmiddle = 1\nlast = 2\n",
    );
    for (before, after, expected) in [added, modified] {
        let (directory, service, _, _) = fixture().await;
        let root = directory.path();
        fs::write(root.join("notes.md"), before).unwrap();
        stage_and_commit(root, &["notes.md"], "notes");
        fs::write(root.join("notes.md"), after).unwrap();
        let index = fs::read(root.join(".git/index")).unwrap();
        let (command, selection) = open(&service, root, "notes.md", None, &["middle"]).await;
        discard(&service, command, Some(selection)).await.unwrap();
        assert_eq!(read(root, "notes.md"), expected);
        assert_eq!(fs::read(root.join(".git/index")).unwrap(), index);
    }
}

#[tokio::test]
async fn discarding_a_selection_across_hunks_takes_only_the_selected_lines() {
    let (directory, service, _, _) = fixture().await;
    let root = directory.path();
    two_hunks(root);
    let (command, selection) = open(
        &service,
        root,
        "notes.md",
        None,
        &["upper two", "lower one"],
    )
    .await;
    discard(&service, command, Some(selection)).await.unwrap();
    assert_eq!(
        read(root, "notes.md"),
        "top\nupper one\na\nb\nc\nd\ne\nf\ng\nh\nlower two\nbottom\n"
    );
}

#[tokio::test]
async fn discarding_without_a_selection_takes_the_hunk_under_the_cursor() {
    let (directory, service, _, _) = fixture().await;
    let root = directory.path();
    two_hunks(root);
    let (command, _) = open(&service, root, "notes.md", None, &["upper two"]).await;
    discard(&service, command, None).await.unwrap();
    assert_eq!(
        read(root, "notes.md"),
        "top\na\nb\nc\nd\ne\nf\ng\nh\nlower one\nlower two\nbottom\n"
    );
}

#[tokio::test]
async fn discarding_a_line_refuses_a_file_changed_after_selection() {
    let (directory, service, _, _) = fixture().await;
    let root = directory.path();
    two_hunks(root);
    let (command, selection) = open(&service, root, "notes.md", None, &["upper two"]).await;
    let newer = format!("{}later\n", read(root, "notes.md"));
    fs::write(root.join("notes.md"), &newer).unwrap();
    assert!(discard(&service, command, Some(selection)).await.is_err());
    assert_eq!(read(root, "notes.md"), newer);
}

#[tokio::test]
async fn discarding_lines_of_an_untracked_file_keeps_the_rest() {
    let (directory, service, _, _) = fixture().await;
    let root = directory.path();
    fs::write(root.join("draft.md"), "first\nmiddle\nlast\n").unwrap();
    let (command, selection) = open(&service, root, "draft.md", None, &["middle"]).await;
    discard(&service, command, Some(selection)).await.unwrap();
    assert_eq!(read(root, "draft.md"), "first\nlast\n");
}

#[tokio::test]
async fn discarding_a_staged_line_keeps_the_other_staged_lines() {
    let (directory, service, _, _) = fixture().await;
    let root = directory.path();
    two_hunks(root);
    stage(root, &["notes.md"]);
    let section = Some(StatusSection::Staged);
    let (command, selection) = open(&service, root, "notes.md", section, &["upper two"]).await;
    discard(&service, command, Some(selection)).await.unwrap();
    let expected = "top\nupper one\na\nb\nc\nd\ne\nf\ng\nh\nlower one\nlower two\nbottom\n";
    assert_eq!(read(root, "notes.md"), expected);
    assert_eq!(git(root, &["show", ":notes.md"]), expected.as_bytes());
}

/// Add two lines near each end of a committed file.
fn two_hunks(root: &Path) {
    fs::write(root.join("notes.md"), BASE).unwrap();
    stage_and_commit(root, &["notes.md"], "notes");
    let changed = BASE
        .replace("top\n", "top\nupper one\nupper two\n")
        .replace("bottom\n", "lower one\nlower two\nbottom\n");
    fs::write(root.join("notes.md"), changed).unwrap();
}

/// Open a file's diff and select the rows that contain any of `lines`.
async fn open(
    service: &StatusService,
    root: &Path,
    name: &str,
    section: Option<StatusSection>,
    lines: &[&str],
) -> (StatusInput, StatusSelection) {
    let snapshot: StatusSnapshot = service
        .open(DocumentId("discard".into()), root.to_owned())
        .await
        .unwrap();
    let record = file(&snapshot, name, section);
    let mut demand = input(&snapshot, name, 1, "demand");
    demand.location = StatusLocation::File { id: record.id };
    service.demand(demand).await.unwrap();
    let loaded: BufferSnapshot = body(service, &snapshot, record).await;
    let target: Vec<_> = loaded
        .block
        .iter()
        .filter(|block| {
            let text = block.text.row(0).unwrap_or_default();
            lines.iter().any(|line| text.contains(line))
        })
        .map(|block| body_location(record, &loaded, block, 0))
        .collect();
    assert!(target.len() >= lines.len(), "missing selected rows");
    (
        captured(&snapshot, target[0].clone(), 2, "discard"),
        StatusSelection { target },
    )
}

async fn discard(
    service: &StatusService,
    command: StatusInput,
    selection: Option<StatusSelection>,
) -> Result<(), String> {
    let action = service
        .act(command, selection)
        .await
        .map_err(|error| error.to_string())?;
    let StatusAction::Write(ticket) = action else {
        panic!("expected a Git write")
    };
    let outcome = ticket.finish().await.map_err(|error| error.to_string())?;
    if outcome.failures.is_empty() {
        Ok(())
    } else {
        Err(format!("{outcome:?}"))
    }
}

fn read(root: &Path, name: &str) -> String {
    fs::read_to_string(root.join(name)).unwrap()
}
