use forge_exchange::{
    ConversationSection, ExchangeChangeResult, ExchangeOutcome,
    change::{ProviderChangeIndex, ProviderDiffBuilder},
};
use forge_exchange::{HostFileChange, test_support::running_exchange, turn::test_support::address};
use forge_provider_api::control::ToolCallId;
use forge_provider_api::{ProviderChangeKind, ProviderChangeSet, ProviderFileChange};
use std::collections::BTreeSet;

#[test]
fn workspace_totals_keep_reported_plan_edits_and_both_sides_of_a_move()
-> forge_exchange::error::Result<()> {
    let mut exchange = running_exchange("changes");
    let address = address(&exchange, "turn");
    exchange.start_turn(address.clone(), 11)?;
    let draft = format!(
        "D:/data/state/v{}/plan-workspaces/session/draft.md",
        forge_exchange::state::VERSION
    );
    let changes = ProviderChangeSet::from(vec![
        ProviderFileChange {
            path: draft.replace('/', "\\"),
            move_path: None,
            kind: ProviderChangeKind::Add,
            diff: "first draft\nsecond line".into(),
        },
        ProviderFileChange {
            path: "a/src/old.rs".into(),
            move_path: Some("b/src/new.rs".into()),
            kind: ProviderChangeKind::Move,
            diff: "@@ -1 +1 @@\n-old\n+new".into(),
        },
    ]);
    exchange.record_host_file_change(&HostFileChange {
        reservation: None,
        scope: address.scope,
        call_id: ToolCallId::new("edit")?,
        native_item_id: None,
        changes: changes.clone(),
    })?;
    let mut index = ProviderChangeIndex::default();
    index.record(&exchange);
    assert_eq!(
        index.paths(),
        &BTreeSet::from([draft.clone(), "src/old.rs".into(), "src/new.rs".into()])
    );
    assert_eq!(ProviderChangeIndex::workspace_file_count(&exchange), 2);
    let stats = ProviderChangeIndex::workspace_stats(ConversationSection::whole(&exchange));
    assert_eq!(
        (stats.file_count, stats.additions, stats.deletions),
        (2, 1, 1)
    );
    let patch = ProviderDiffBuilder::build_changes(&changes).unwrap();
    assert!(patch.contains(&draft));
    assert!(patch.contains("+first draft"));
    Ok(())
}

/// An interrupted exchange keeps its baseline and explains the absent closing checkpoint.
#[test]
fn finished_exchange_without_closing_checkpoint_is_unavailable() {
    let finished = |baseline: Option<&str>, error: Option<&str>| {
        let mut exchange = forge_exchange::test_support::running_exchange("interrupted");
        exchange.checkpoint_before = baseline.map(str::to_owned);
        exchange.finish(ExchangeOutcome::Interrupted, 40).unwrap();
        exchange.finalization_error = error.map(str::to_owned);
        exchange
    };
    assert_eq!(
        finished(Some("baseline"), None).change_result(),
        ExchangeChangeResult::Unavailable {
            previous: None,
            reason: "closing workspace checkpoint is missing"
        }
    );
    assert_eq!(
        finished(Some("baseline"), Some("capture failed")).change_result(),
        ExchangeChangeResult::Unavailable {
            previous: None,
            reason: "capture failed"
        }
    );
    assert_eq!(
        finished(None, None).change_result(),
        ExchangeChangeResult::Unavailable {
            previous: None,
            reason: "checkpoint identities are missing"
        }
    );
}

/// Keep the captured comparison available beside a failed execution's diagnostic.
#[test]
fn provider_error_message_keeps_checkpoint_comparison() {
    let mut exchange = forge_exchange::test_support::running_exchange("failed");
    exchange.checkpoint_before = Some("before".into());
    exchange.checkpoint_after = Some("after".into());
    exchange.checkpoint_diff_text = Some("changes".into());
    exchange.finish(ExchangeOutcome::Failed, 40).unwrap();
    let original = exchange.change_result();
    let mut explained = exchange.clone();
    explained.finalization_error = Some("thread already in use".into());
    assert!(matches!(original, ExchangeChangeResult::Captured(_)));
    assert_eq!(original, explained.change_result());
}

/// A managed child never captures checkpoints of its own: the exchange that delegated to it
/// captures the shared workspace, so the child's settled transcript shows no edits row.
/// Every child once read "Edits unavailable: checkpoint identities are missing", read-only
/// children included. A cleanup failure the child recorded still reads as unavailable.
#[test]
fn managed_child_exchange_delegates_its_edits_to_its_parent() {
    let mut child = forge_exchange::test_support::running_exchange("child");
    child.agent_id = "reviewer".into();
    child.finish(ExchangeOutcome::Complete, 40).unwrap();
    assert_eq!(child.change_result(), ExchangeChangeResult::Delegated);
    child.finalization_error = Some("child cleanup failed".into());
    assert_eq!(
        child.change_result(),
        ExchangeChangeResult::Unavailable {
            previous: None,
            reason: "child cleanup failed"
        }
    );
}
