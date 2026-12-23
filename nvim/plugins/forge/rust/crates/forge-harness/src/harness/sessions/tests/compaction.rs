use crate::error::{Context, Result};

/// The turn a compaction stopped has no live execution, but the compaction is the work in
/// progress, so the exchange heading reads `Compacting` as the status row does rather than
/// `Paused` for the whole compaction.
#[test]
fn a_compaction_heads_the_stopped_turn_until_it_restarts() -> Result<()> {
    let mut exchange = crate::history::test::running_exchange("compacting");
    let address = crate::session::turn_fixtures::address(&exchange, "turn");
    exchange.start_turn(address, 0)?;
    exchange.pause_for_restart(1_000)?;
    exchange.observe_compaction(
        root_compaction(
            crate::session::provider::CompactionState::Running,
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
            crate::session::provider::CompactionState::Completed,
            crate::session::provider::CompactionResult {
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
    let address = crate::session::turn_fixtures::address(&exchange, "replay");
    exchange.start_turn(address, 5_000)?;
    let heading = heading_at(&exchange, 6_000)?;
    assert!(heading.contains("Thinking"), "{heading}");
    assert!(!heading.contains("Compacting"), "{heading}");
    Ok(())
}

/// Presentation time the test sets explicitly.
struct ManualClock(std::sync::atomic::AtomicI64);

impl crate::clock::Clock for ManualClock {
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
fn assert_periodic_compaction_heading(exchange: crate::session::Exchange) -> Result<()> {
    let clock = std::sync::Arc::new(ManualClock(std::sync::atomic::AtomicI64::new(1_000)));
    let mut presentation = crate::session::presentation::session::SessionPresentation::with_clock(
        "session".into(),
        clock.clone(),
    );
    let heading_id = format!("{}:summary", exchange.id);
    presentation.initialize_with_status(
        vec![crate::session::updates::TimelineEntry::Exchange {
            id: exchange.id.clone(),
            created_at_ms: exchange.created_at_ms,
            exchange: exchange.into(),
            agent_summaries: Default::default(),
        }],
        Some(crate::session::updates::StatusState {
            id: "session:status".into(),
            status: crate::session::state_machine::SessionPhase::Compacting {
                started_at_ms: 1_000,
                turn_waiting: true,
            },
            status_thoughts: false,
            agents: Vec::new(),
            checks: None,
        }),
    )?;
    let document = forge_buffer::identity::DocumentId("compaction-heading".into());
    let opened = presentation.open(
        document.clone(),
        forge_buffer::identity::ViewId("compaction-view".into()),
        forge_buffer::width::WidthProfile::default(),
    )?;
    let replica = opened.transcript;
    let heading_block = replica
        .block
        .iter()
        .find(|block| block.id.0 == heading_id)
        .context("the exchange has no heading")?;
    let heading = heading_block.text.wire_rows()[0];
    assert_eq!(
        heading.split(" │ ").next().unwrap_or_default(),
        "● Compacting"
    );
    assert_eq!(heading_block.metadata.clocks.len(), 1);
    assert_eq!(heading_block.metadata.clocks[0].started_at_ms, Some(1_000));
    assert_eq!(heading_block.metadata.clocks[0].prefix, " ");
    let status_block = &opened.status.block[0];
    assert_eq!(status_block.text.wire_rows()[0], "Compacting");
    assert_eq!(status_block.metadata.clocks.len(), 1);
    assert_eq!(status_block.metadata.clocks[0].started_at_ms, Some(1_000));
    assert_eq!(status_block.metadata.clocks[0].prefix, " · ");
    assert_eq!(opened.activity_due_in_ms, None);
    for now_ms in [2_000, 3_000, 6_500] {
        clock.0.store(now_ms, std::sync::atomic::Ordering::Relaxed);
        let synced = presentation.sync(&document, replica.revision)?;
        assert!(synced.snapshot.is_none());
        assert!(synced.patch.is_empty());
        assert!(synced.status.is_none());
        assert_eq!(synced.activity_due_in_ms, None);
    }
    Ok(())
}

/// Build a manual compaction of the fixture session's root conversation.
fn root_compaction(
    state: crate::session::provider::CompactionState,
    result: crate::session::provider::CompactionResult,
) -> crate::session::provider::Compaction {
    crate::session::provider::Compaction {
        id: "compaction".into(),
        thread_id: crate::session::provider::ThreadOwner::root("session")
            .thread_id()
            .to_string(),
        state,
        manual: true,
        started_at_ms: Some(1_000),
        completed_at_ms: (state != crate::session::provider::CompactionState::Running)
            .then_some(4_000),
        result,
    }
}

/// Render the exchange's rows other than its compaction rows as they read at `now_ms`.
fn heading_at(exchange: &crate::session::Exchange, now_ms: i64) -> Result<String> {
    let projected = crate::session::presentation::projection::project(
        crate::session::presentation::projection::ProjectionSource::Exchange(exchange),
        &forge_buffer::width::WidthProfile::default(),
        now_ms,
        false,
        &std::collections::HashMap::new(),
        &std::collections::HashMap::new(),
        &mut crate::session::presentation::identity::DisplayRegistry::default(),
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
pub(super) fn expanded_text(exchange: &crate::session::Exchange) -> Result<String> {
    let mut expansion = std::collections::HashMap::new();
    let mut display = crate::session::presentation::identity::DisplayRegistry::default();
    loop {
        let projected = crate::session::presentation::projection::project(
            crate::session::presentation::projection::ProjectionSource::Exchange(exchange),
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
