use forge_exchange::{
    ExchangeOutcome, ToolCounter, agent::AgentTotals, test_support::running_exchange,
};

#[test]
fn totals_span_children_and_sum_tool_counts() -> Result<(), forge_exchange::ExchangeError> {
    let mut completed = running_exchange("completed");
    let first = forge_exchange::turn::test_support::address(&completed, "first");
    completed.start_turn(first.clone(), 30)?;
    super::record::finish_turn(&mut completed, &first, 100);
    completed.tool_counter = ToolCounter {
        total: 5,
        completed: 4,
        running: 0,
        failed: 0,
        denied: 1,
    };
    completed.finish(ExchangeOutcome::Complete, 100)?;
    let mut cancelled = running_exchange("cancelled");
    cancelled.start_turn(
        forge_exchange::turn::test_support::address(&cancelled, "second"),
        50,
    )?;
    cancelled.tool_counter = ToolCounter {
        total: 3,
        completed: 2,
        running: 0,
        failed: 0,
        denied: 0,
    };
    cancelled.finish(ExchangeOutcome::Cancelled, 220)?;

    let totals = AgentTotals::measure_exchanges([&completed, &cancelled]).0;

    assert_eq!(totals.agent_completed_count, Some(1));
    assert_eq!(totals.agent_cancelled_count, Some(1));
    assert_eq!(totals.agent_elapsed_ms, Some(190));
    assert_eq!(totals.agent_tool_count, Some(8));
    assert_eq!(totals.agent_tool_success_count, Some(6));
    assert_eq!(totals.agent_tool_denial_count, Some(1));
    assert_eq!(totals.agent_file_changed_count, Some(0));
    Ok(())
}

#[test]
fn agent_totals_leave_empty_and_unavailable_metrics_absent() {
    let totals = AgentTotals::measure_exchanges(std::iter::empty()).0;
    assert_eq!(totals, AgentTotals::default());

    let exchange = running_exchange("missing-clock");
    let totals = AgentTotals::measure_exchanges([&exchange]).0;
    assert_eq!(totals.agent_elapsed_ms, None);
    assert_eq!(totals.agent_token_input_count, None);
}
