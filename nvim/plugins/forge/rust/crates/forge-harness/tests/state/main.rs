#![recursion_limit = "256"]

mod activity_groups;
mod deadline;
mod fixtures;
mod history;
mod history_clear;
mod history_pruning;
mod permission;
mod plan;
mod plan_history;
mod settings;
mod timeline;
mod transcript;

fn running_exchange(
    id: &str,
    prompt: &str,
) -> forge_harness::error::Result<forge_exchange::Exchange> {
    let mut exchange = forge_exchange::test_support::running_exchange(id);
    exchange.prompt = prompt.into();
    exchange.opening = forge_exchange::ExchangeOpening::user_text(prompt.into());
    exchange.created_at_ms = 0;
    exchange.clock = forge_exchange::ExchangeClock::Paused { elapsed_ms: 0 };
    exchange.resume(0)?;
    Ok(exchange)
}
