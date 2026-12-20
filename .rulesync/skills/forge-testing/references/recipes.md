# Forge test examples

These paths start at the root of the checkout. Service examples live in [the service suite](../../../../nvim/plugins/forge/rust/crates/forge-harness-service/tests/service/).

| Scenario | Working example |
| --- | --- |
| Default setup and saved outcome | [workflows/streaming.rs](../../../../nvim/plugins/forge/rust/crates/forge-harness-service/tests/service/workflows/streaming.rs) uses the returned submission to distinguish a failed answer from its successor. |
| Named provider and handoff | [workflows/recovery.rs](../../../../nvim/plugins/forge/rust/crates/forge-harness-service/tests/service/workflows/recovery.rs) uses `providers.record_turns("claude", "alternate-model")?` and `test.fork_to("claude").await?` to inspect the actual requests received by the new provider. |
| Native frames | [Claude peer](../../../../nvim/plugins/forge/rust/crates/forge-provider-claude/tests/provider/peer.rs) drives the real Claude adapter. Keep raw frames there. |
| Failed check | [checks.rs](../../../../nvim/plugins/forge/rust/crates/forge-harness-service/tests/service/checks.rs) uses `test.checks.started("first").await?` to select a command before sending its exit code. Check the same exchange after each continuation. |
| Steering | [coordination/steering.rs](../../../../nvim/plugins/forge/rust/crates/forge-harness-service/tests/service/coordination/steering.rs) varies consumption relative to acknowledgement. |
| Child isolation | [coordination/dispatch.rs](../../../../nvim/plugins/forge/rust/crates/forge-harness-service/tests/service/coordination/dispatch.rs) keeps distinct held turns and uses each request's own permission callback. |
| Stop and crash recovery | [owners/stop.rs](../../../../nvim/plugins/forge/rust/crates/forge-harness-service/tests/service/owners/stop.rs) checks the Stop acknowledgement before interrupt collection. See `editor_exit_that_outlives_the_host_reopens_cancelled` for a replacement runtime reading the same state. |
| Recording | [control/lsp.rs](../../../../nvim/plugins/forge/rust/crates/forge-tools/tests/control/lsp.rs) compares the Rust payload with the committed Lua recording using `forge_test_support::protocol::assert_matches_recording`. |

For a second editor connection use `test.client.observer()`. For overlapping calls use `client.send` and retain its ID for `client.response`. Use `wait_for_frame` with the relevant session and invocation identity. For a scoped child hold, drop the arrivals receiver after the intended launches. Reopening with a new service requires routing new holds through that service's provider.
