use forge_provider_api::tool::ToolSemantics;
use forge_provider_api::{
    AdapterActivity, ItemCompletion, ItemEvent, ItemId, ToolDescriptor, ToolOutcome, TurnAddress,
    TurnMetadataEvent,
};
use forge_provider_api::{InspectableArguments, InvocationScope, ToolCompletion};
use forge_provider_runtime::instructions::InstructionTracker;
use serde_json::json;

fn address(turn: &str) -> TurnAddress {
    let scope = InvocationScope::new(
        forge_provider_api::testing::root_thread("instructions"),
        turn,
    );
    TurnAddress {
        thread_id: scope.thread_id.clone(),
        turn_id: scope.turn_id().unwrap(),
        scope,
    }
}

fn read_activity(
    address: &TurnAddress,
    name: &str,
    semantics: ToolSemantics,
    outcome: ToolOutcome,
) -> AdapterActivity {
    AdapterActivity::Item {
        thread_id: address.thread_id.clone(),
        turn_id: address.turn_id.clone(),
        item_id: ItemId::new(name).unwrap(),
        event: ItemEvent::Completed(ItemCompletion::ToolCall(ToolCompletion {
            outcome,
            descriptor: Some(ToolDescriptor {
                name: "read".into(),
                title: "Read file".into(),
                arguments: InspectableArguments::new(json!({})),
                semantics,
            }),
            output: None,
            changes: Default::default(),
        })),
    }
}

/// Startup never reports a discovered conditional body, and overlapping evidence deduplicates per turn.
#[test]
fn initial_snapshot_excludes_conditional_sources_and_preserves_later_reads() {
    let mut tracker = InstructionTracker::default();
    tracker.initialize(
        vec!["CLAUDE.md".into(), "imported.md".into()],
        vec![".claude/rules/scoped.md".into()],
        "/fixture",
    );
    let first = address("first");
    let initial = tracker.initial(&first, "/fixture");
    assert_eq!(initial.len(), 2);
    assert!(tracker.initial(&first, "/fixture").is_empty());
    assert!(tracker.read(&first, "./CLAUDE.md", "/fixture").is_none());
    assert!(
        tracker
            .read(&first, ".claude/rules/scoped.md", "/fixture")
            .is_some()
    );
    assert!(
        tracker
            .read(&address("second"), "CLAUDE.md", "/fixture")
            .is_some()
    );
    let AdapterActivity::Turn {
        event: TurnMetadataEvent::InstructionRead(read),
        ..
    } = &initial[0]
    else {
        panic!("instruction event")
    };
    assert_eq!(read.file_name, "CLAUDE.md");
    assert!(read.path.ends_with("CLAUDE.md"));
}

/// Explicit reads need a successful outcome and a known source or documented instruction location.
#[test]
fn explicit_reads_reject_failures_skills_and_ordinary_markdown() {
    let mut tracker = InstructionTracker::default();
    let owner = address("read");
    for (index, path, outcome, expected) in [
        ("denied", "AGENTS.md", ToolOutcome::Cancelled, 0),
        ("ordinary", "README.md", ToolOutcome::Succeeded, 0),
        ("skill", "skills/one/SKILL.md", ToolOutcome::Succeeded, 0),
        (
            "rule",
            ".github/instructions/nested.instructions.md",
            ToolOutcome::Succeeded,
            1,
        ),
        ("root", "AGENTS.md", ToolOutcome::Succeeded, 1),
    ] {
        let activity = read_activity(
            &owner,
            index,
            ToolSemantics::Read {
                paths: vec![path.into()],
                directory: None,
            },
            outcome,
        );
        assert_eq!(
            tracker.observe(&activity, "/fixture").len(),
            expected,
            "{path}"
        );
    }
}

/// Shell reads use the same literal-path parser as skill attribution, with no command execution.
#[test]
fn shell_reads_share_literal_command_semantics() {
    for (index, command, expected) in [
        ("read", "Get-Content -LiteralPath 'AGENTS.md' -Raw", 1),
        ("glob", "Get-Content -Path '.claude/rules/*.md'", 0),
        ("output", "Write-Output 'AGENTS.md'", 0),
        (
            "search",
            "Select-String -Path 'AGENTS.md' -Pattern 'rule'",
            0,
        ),
    ] {
        let mut tracker = InstructionTracker::default();
        let activity = read_activity(
            &address("shell"),
            index,
            ToolSemantics::Command {
                text: command.into(),
                shell: Some("pwsh".into()),
                directory: Some("/fixture".into()),
            },
            ToolOutcome::Succeeded,
        );
        assert_eq!(tracker.observe(&activity, "/other").len(), expected);
    }
}
