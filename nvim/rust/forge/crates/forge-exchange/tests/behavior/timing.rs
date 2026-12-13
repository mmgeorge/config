use std::time::Duration;

use forge_exchange::metrics::timing::{ModelActivity, duration_ms};
use forge_provider_api::ItemId;
use std::time::Instant;

#[test]
fn streaming_output_discards_only_waits_for_tools_still_running() -> forge_exchange::error::Result<()> {
    let start = Instant::now();
    let at = |seconds| start + Duration::from_secs(seconds);
    let mut turn = ModelActivity::new(start);
    let [a, b, c, d] = ["a", "b", "c", "d"].map(ItemId::new);
    let (a, b, c, d) = (a?, b?, c?, d?);
    for item in [&a, &b, &c, &d] {
        turn.tool_started(item, at(5));
    }
    turn.tool_finished(&a, at(6));
    turn.tool_finished(&b, at(7));
    assert_eq!(duration_ms(turn.spans(at(8), true)), 5_000);
    turn.model_output();
    assert_eq!(duration_ms(turn.spans(at(8), true)), 6_000);
    turn.tool_finished(&c, at(10));
    turn.tool_finished(&d, at(12));
    turn.finish(at(14));
    let active = turn.spans(at(20), false);
    assert_eq!(active, [(at(0), at(5)), (at(7), at(14))]);
    assert_eq!(duration_ms(active.iter().copied()), 12_000);
    assert_eq!(
        duration_ms(active.into_iter().chain([(at(4), at(8))])),
        14_000
    );
    Ok(())
}

#[test]
fn background_tools_leave_only_the_wait_for_their_foreground_poll() -> forge_exchange::error::Result<()> {
    let start = Instant::now();
    let at = |seconds| start + Duration::from_secs(seconds);
    let mut turn = ModelActivity::new(start);
    let command = ItemId::new("command")?;
    let poll = ItemId::new("poll")?;
    turn.tool_started(&command, at(2));
    turn.tool_backgrounded(&command);
    turn.tool_started(&poll, at(4));
    turn.tool_finished(&poll, at(7));
    turn.tool_finished(&command, at(9));
    turn.finish(at(10));
    assert_eq!(turn.spans(at(10), false), [(at(0), at(4)), (at(7), at(10))]);
    Ok(())
}
