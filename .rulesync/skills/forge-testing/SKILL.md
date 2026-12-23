---
name: forge-testing
description: Guides Forge Lua and Rust test selection, fixture design and regression coverage. Use when writing, migrating, reviewing or diagnosing Forge tests, deciding which language owns a behavior, mocking providers or checks, or reproducing races.
---

# Forge tests

Follow the global `testing` and `protocols` skills alongside `.rulesync/rules/forge-tests.md`. This skill covers Forge-specific suite selection, Rust and Lua fixture recipes, and the exception bar for private Rust unit tests.

## Choose Lua or Rust

Name the failure a user would notice, check existing coverage, and ask which component could still break if the other side returned the expected result.

| Scenario | Rust owns | Lua owns |
| --- | --- | --- |
| Stop and resubmit | The host acknowledges Stop and isolates late provider events from the next turn. | Composer mappings preserve keypress order and the status split updates without taking focus. |
| Refresh a review | The host builds the correct diff and persists comments. | Applying a delayed refresh preserves newer edits, folds, and cursor position. |
| Jump to a definition | The host authorizes access and resolves the proposal target. | Neovim opens the file at the right byte column and jump back restores the review. |
| Deliver a response | The host sends the expected response data. | The Lua client routes interleaved replies to the right callbacks and releases pending requests on disconnect. |

Choose one side unless each catches a distinct failure. If the assertion only needs the host result, cover it in Rust. When both sides depend on wire data, verify the committed recording in Rust and replay it through the real Lua consumer. See `nvim/plugins/forge/contributing/editor-tests.md`.

## Choose the Rust suite

Write integration tests in the owning crate's `tests/` directory by default and extend an existing suite under `<crate>/tests/<suite>/main.rs` when possible.

| Behavior | Location and boundary |
| --- | --- |
| Resource selection, skills, profiles, checks, permissions | `forge-harness/tests/behavior/` with `forge_harness::Harness::in_memory()` |
| Session, Stop, check delivery, agent coordination | `forge-harness-service/tests/service/` via the `forge-test` package |
| Provider wire classification or ordering | Adapter's own `tests/` with a native scripted peer (see `.rulesync/rules/forge-provider.md`) |
| Saved protocol data, logs, or Git template only | Owning crate's `tests/` with `forge-test-support` |
| Private implementation invariant | Under `src/` only when every exception criterion below holds |

### Private Rust unit-test exception bar

Treat any Rust test under `src/` as a unit test, including a separate test-only file or directory. Keep or add one only when **all** of the following hold:

1. It guards a nontrivial private invariant with a concrete failure mode (an algorithm boundary, data structure rebalancing, truncated binary decoding, transaction atomicity, or a forbidden SQL read on a live path).
2. An integration test through the public API, a scripted peer, an injected failure, or a paused clock cannot detect that failure. Harder setup, private-field access, or a shorter test is not enough.
3. It asserts an independently known result without mirroring the implementation, inspecting incidental lock state, or adding production test hooks.
4. A brief comment explains what would break and why public observations miss it.

Keep parsers, algorithms, and data structures with usable public APIs in `tests/`. Cover races, cancellation, retries, provider events, permissions, and recovery through integration tests with controlled mocks.

## Forge Rust fixtures

See [working examples](references/recipes.md) for full scenarios.

- **In-memory policy and resource tests:** Start with `forge_harness::Harness::in_memory()`, inject skills, bundle files, agent profiles, check definitions, or permission rules through the builder, and call `build()?`. Assert what the selected provider sees or which action a policy permits without creating directories, config files, databases, or fixture repositories. Test filesystem discovery, path identity, and persisted state separately when those are at risk.
- **Service workflows:** Import `forge_test::prelude::*` and start with `let mut test = SessionFixture::builder().open().await?`. Queue behavior before submitting: use `test.provider().respond("Done").await?` for a single reply, or `test.provider().turn([...]).await?` with `step::run_check("first")`, `step::barrier("waiting")`, `step::response("Done")`, `step::ask`, `step::reply`, and `step::revise`. Run `let exchange = test.chat("Review").await?`, or split into `test.submit("Review").await?` and `test.settled(&prompt).await?` when acting before settlement. Finish with `test.shutdown().await`.
- **Typed RPC and tool calls:** Prefer high-level helpers such as `test.fork_to("claude").await?`. For specific editor commands, call `test.client.rpc(Some(&test.session), SessionCommand::pause("pause")).await?` and read `client.state(session).await?` (`ActiveState`). Use `send_rpc` for interleaving, `rpc_response` for response envelopes, and `Response::error()` for rejected operations. Pass typed arguments to `step::tool` or `call_tool`, use `query_tool::<T>` for structured replies, and inspect `ToolReply::is_failure()` and `ToolReply::text` for raw model-visible output or refusals. Add missing typed operations to the owning protocol module instead of constructing JSON or method strings in tests.
- **Transitions and typed state:** Trigger state changes through the owning RPC or `step::*` helper rather than mutating snapshot fields directly (seed saved records only when testing restoration). Read persisted state from service replies or typed `SqliteStore` queries on `test.store` (`load_exchange`, `load_plan`, `list_agent_task`). Keep raw SQL and column names out of workflow tests, and never add a production method just to expose a table, counter, or internal flag. Use `forge_test::storage` fault fixtures for deterministic write failures, and use the single-connection in-memory history schema for storage-layer no-read assertions.
- **Ordering and Stop races:** Arm barriers and holds before launching work, keeping dispatch, provider acceptance, editor acknowledgement, and durable commit as separate observations. Prove Stop acknowledges while collection is still blocked. Use a paused Tokio clock for deadlines and never sleep to force a race.

## Forge Lua fixtures

Use `mini-test` and `neovim-lua-dev` alongside `.rulesync/rules/forge-tests.md`.

- **RPC mocking:** In Lua production modules, bind one `local rpc = require("forge.rpc")` and call named operations such as `rpc.active.stop(session_id, {}, callback)`. In tests, import it once inside the case or isolation hook, install `mock_client.new()` from `tests/support/mock_client.lua`, and register replies with `host:respond`, `host:handle`, `host:defer`, and `host:take`. Never override `client.request` or replace `package.loaded["forge.client"]` (which leaves captured references pointing at a real host). For client transport tests, keep the real client and mock the process instead.
- **Provider smoke sync:** When adding a selectable provider, add its single `smoke_<provider>` case in `nvim/plugins/forge/tests/integration/views/harness/provider_smoke.test.lua` and update the expected smoke list in `.forge/checks/lua-adapter.test.nu` in the same change.

Follow the `rust` and `nextest` skills for language and runner details. Inside Harness use configured checks, and outside Harness follow `nvim/plugins/forge/contributing/building-and-testing.md`.
