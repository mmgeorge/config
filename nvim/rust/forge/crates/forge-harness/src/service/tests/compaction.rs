use crate::error::{Context, Result};

/// The turn a compaction stopped has no live execution, but the compaction is the work in
/// progress, so the exchange heading reads `Compacting` as the status row does rather than
/// `Paused` for the whole compaction.
#[test]
fn a_compaction_heads_the_stopped_turn_until_it_restarts() -> Result<()> {
    let mut exchange = crate::storage::test::running_exchange("compacting");
    let address = crate::turn::test_support::address(&exchange, "turn");
    exchange.start_turn(address, 0)?;
    exchange.pause_for_restart(1_000)?;
    exchange.observe_compaction(
        root_compaction(
            crate::provider::CompactionState::Running,
            Default::default(),
        ),
        1_000,
    );
    let text = expanded_text(&exchange)?;
    assert!(text.contains("Compacting"), "{text}");
    assert!(!text.contains("Paused"), "{text}");
    // The session status says the stopped turn waits for the compaction, which tells the editor
    // a turn still owns the work.
    assert_eq!(
        crate::session::state_machine::SessionPhase::resolve_status(None, None, Some(&exchange)),
        crate::session::state_machine::SessionPhase::Compacting {
            started_at_ms: 1_000,
            turn_waiting: true,
        }
    );
    assert_periodic_compaction_heading(exchange.clone())?;
    exchange.observe_compaction(
        root_compaction(
            crate::provider::CompactionState::Completed,
            crate::provider::CompactionResult {
                context_tokens_before: Some(7_000),
                context_tokens_after: Some(10_000),
                pre_compaction_tokens: Some(31_000),
                post_compaction_tokens: Some(10_000),
                ..Default::default()
            },
        ),
        4_000,
    );
    let text = expanded_text(&exchange)?;
    assert!(text.contains("31.0k → 10.0k tokens"), "{text}");
    assert!(!text.contains("7.0k"), "{text}");
    let heading = heading_at(&exchange, 5_000)?;
    assert!(heading.contains("Compacting 3s"), "{heading}");
    assert!(!heading.contains("Paused"), "{heading}");
    let address = crate::turn::test_support::address(&exchange, "replay");
    exchange.start_turn(address, 5_000)?;
    let heading = heading_at(&exchange, 6_000)?;
    assert!(heading.contains("Thinking"), "{heading}");
    assert!(!heading.contains("Compacting"), "{heading}");
    Ok(())
}

/// Presentation time the test sets explicitly.
struct ManualClock(std::sync::atomic::AtomicI64);

impl crate::broker::Clock for ManualClock {
    fn now_ms(&self) -> i64 {
        self.0.load(std::sync::atomic::Ordering::Relaxed)
    }
}

/// The editor's periodic synchronization advances the `Compacting` heading as it advances a
/// running turn's, with no host event between one second and the next.
///
/// The heading once read `Compacting 0s` for the whole compaction while the status row counted
/// up: a fresh projection gave the right figure, but the per-second refresh skipped every
/// exchange without a running execution clock, and a compaction stops that clock.
fn assert_periodic_compaction_heading(exchange: crate::exchange::Exchange) -> Result<()> {
    let clock = std::sync::Arc::new(ManualClock(std::sync::atomic::AtomicI64::new(1_000)));
    let mut presentation =
        crate::buffer::session::SessionPresentation::with_clock("session".into(), clock.clone());
    let heading_id = format!("{}:summary", exchange.id);
    presentation.initialize(vec![
        crate::timeline::TimelineEntry::Exchange {
            id: exchange.id.clone(),
            created_at_ms: exchange.created_at_ms,
            exchange: exchange.into(),
            agent_by_id: Default::default(),
        },
        crate::timeline::TimelineEntry::Status {
            id: "session:status".into(),
            created_at_ms: 0,
            status: crate::session::state_machine::SessionPhase::Compacting {
                started_at_ms: 1_000,
                turn_waiting: true,
            },
            status_thoughts: false,
            agents: Vec::new(),
            checks: None,
        },
    ])?;
    let document = forge_buffer::identity::DocumentId("compaction-heading".into());
    let opened = presentation.open(
        document.clone(),
        forge_buffer::identity::ViewId("compaction-view".into()),
        forge_buffer::width::WidthProfile::default(),
    )?;
    let mut replica = opened.transcript;
    let mut samples = Vec::new();
    for now_ms in [2_000, 3_000, 6_500] {
        clock.0.store(now_ms, std::sync::atomic::Ordering::Relaxed);
        let synced = presentation.sync(&document, replica.revision)?;
        if let Some(snapshot) = synced.snapshot {
            replica = snapshot;
        }
        for patch in &synced.patch {
            replica = forge_buffer::patch::apply_snapshot_reference(&replica, patch)?;
        }
        let heading = replica
            .block
            .iter()
            .find(|block| block.id.0 == heading_id)
            .and_then(|block| block.text.wire_rows().first().map(|row| (*row).to_owned()))
            .context("the exchange has no heading")?;
        let status = synced.status.block[0].text.wire_rows()[0].to_owned();
        samples.push((heading, status, synced.activity_due_in_ms.is_some()));
    }
    assert_eq!(
        samples
            .iter()
            .map(|(heading, _, _)| heading.split(" │ ").next().unwrap_or_default())
            .collect::<Vec<_>>(),
        ["● Compacting 1s", "● Compacting 2s", "● Compacting 5s"],
        "{samples:#?}"
    );
    assert!(
        samples
            .iter()
            .all(|(_, status, due)| status.contains("Compacting") && *due),
        "{samples:#?}"
    );
    Ok(())
}

/// Build a manual compaction of the fixture session's root conversation.
fn root_compaction(
    state: crate::provider::CompactionState,
    result: crate::provider::CompactionResult,
) -> crate::provider::Compaction {
    crate::provider::Compaction {
        id: "compaction".into(),
        thread_id: crate::provider::ThreadOwner::root("session")
            .thread_id()
            .to_string(),
        state,
        manual: true,
        started_at_ms: Some(1_000),
        completed_at_ms: (state != crate::provider::CompactionState::Running).then_some(4_000),
        result,
    }
}

/// Render the exchange's rows other than its compaction rows as they read at `now_ms`.
fn heading_at(exchange: &crate::exchange::Exchange, now_ms: i64) -> Result<String> {
    let projected = crate::buffer::projection::project(
        crate::buffer::projection::ProjectionSource::Exchange(exchange),
        &forge_buffer::width::WidthProfile::default(),
        now_ms,
        false,
        &std::collections::HashMap::new(),
        &std::collections::HashMap::new(),
        &mut crate::buffer::identity::DisplayRegistry::default(),
    )?;
    Ok(projected
        .entry
        .block
        .iter()
        .flat_map(|block| block.text.wire_rows())
        .filter(|row| !row.starts_with('◇'))
        .collect::<Vec<_>>()
        .join(
            "
",
        ))
}

/// Render one exchange with every fold open, as a reader expanding the transcript sees it.
pub(super) fn expanded_text(exchange: &crate::exchange::Exchange) -> Result<String> {
    let mut expansion = std::collections::HashMap::new();
    let mut display = crate::buffer::identity::DisplayRegistry::default();
    loop {
        let projected = crate::buffer::projection::project(
            crate::buffer::projection::ProjectionSource::Exchange(exchange),
            &forge_buffer::width::WidthProfile::default(),
            exchange.created_at_ms,
            false,
            &expansion,
            &std::collections::HashMap::new(),
            &mut display,
        )?;
        let folded = projected
            .entry
            .block
            .iter()
            .filter_map(|block| block.metadata.node.as_ref())
            .filter(|node| node.display != forge_buffer::node::NodeDisplay::Full)
            .map(|node| node.id.0.clone())
            .filter(|id| !expansion.contains_key(id))
            .collect::<Vec<_>>();
        if folded.is_empty() {
            return Ok(projected
                .entry
                .block
                .iter()
                .flat_map(|block| block.text.wire_rows())
                .collect::<Vec<_>>()
                .join("\n"));
        }
        expansion.extend(folded.into_iter().map(|id| (id, true)));
    }
}
