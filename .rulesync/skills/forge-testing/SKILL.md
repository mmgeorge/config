---
name: forge-testing
description: Guides Forge Lua and Rust test selection, fixture design and regression coverage. Use when writing, migrating, reviewing or diagnosing Forge tests, deciding which language owns a behavior, mocking providers or checks, or reproducing races.
---

# Forge tests

## Choose Lua or Rust

Name the failure a user would notice. Find existing coverage and ask which component could still break if the other side returned exactly the expected result.

| Scenario | Rust owns | Lua owns |
| --- | --- | --- |
| Stop and resubmit | The host acknowledges Stop and isolates late provider events from the next turn. | Composer mappings preserve keypress order and the status split updates without taking focus. |
| Refresh a review | The host builds the correct diff and persists comments. | Applying a delayed refresh preserves newer edits, folds and cursor position. |
| Jump to a definition | The host authorizes access and resolves the proposal target. | Neovim opens the file at the correct byte column and jump back restores the review. |
| Deliver a response | The host emits the expected payload. | The Lua client routes interleaved replies to the right callbacks and releases pending requests on disconnect. |

Choose one side unless each has a distinct failure to catch. If the assertion only needs the host result, cover it in Rust. When both sides depend on a payload, have Rust verify the committed recording and Lua replay it through the real consumer. See `nvim/contributing/forge/editor-tests.md`.

## Forge Lua tests are integration only

Do not add Lua unit tests or move a single-function check into an integration file. Keep a regression only if it exercises how real components work together. Skip isolated formatting, state tables, helper permutations, forwarding and assertions that repeat a mock reply.

Use `mini-test` and `neovim-lua-dev`. Each case already gets a fresh Neovim. Exercise mappings and inspect the screen in that process. Never launch another Neovim inside a test. Add a case to the owning area under `nvim/lua/forge/tests/integration/`. Start at the relevant state with `tests/support/mock_client.lua` or a recording. Drive a real mapping, buffer, view or client boundary. Assert the observable outcome. For example, deliver two preview replies out of order and verify the highlighted session's transcript stays visible. Mock the process when testing the client itself.

Run editor regressions with `lua-test`. Mock the host, even when the feature crosses the process boundary. Use real Git only to verify Git behavior.

### Reserve new live-host cases for provider smoke tests

The existing Status worktree cases marked `-- requires-forge-host` also run in the host partition. Keep those exceptions limited to the marked cases.

Keep exactly one `smoke_<provider>` case per selectable provider in `nvim/lua/forge/tests/integration/views/harness/provider_smoke.test.lua`. Run a single composer submission through the real Forge executable and native adapter to an offline scripted peer. Check that its reply appears in the transcript. Keep feature assertions, recovery scenarios and provider permutations out of this smoke.

Only add a live-host case when adding a selectable provider. Update the expected smoke list in `.forge/checks/lua-adapter.test.nu` with the registry change. Never tag an ordinary regression with `-- requires-forge-host`. Run `lua-host-test` after `rust-build`.

## Rust tests

**Write an integration test by default.** Put it in the owning crate’s `tests/` directory, even when exercising a single public function. First decide whether the test is worth keeping. Delete low-value tests outright. Moving a getter, a forwarding call or a predictable field mapping into `tests/` does not add value. Start with a plausible regression. Drive the smallest real public boundary, mock the external collaborator, wait for a specific milestone and assert the effect visible to the caller. If no meaningful regression comes to mind, skip the test.

Aim for **10–25 lines per formatted test**, including setup and assertions. Above 25 lines, check for unrelated behaviors, setup that could start closer to the action and assertions that only confirm the fixture. Keep one observable regression per case. For example, test refusal during a turn separately from a successful provider fork. Keep both child prompts together to prove the handoff arrives only once. Longer sequences are fine when their ordering is the point. Never compress formatting or move the whole scenario behind a helper to meet the target.

For resource selection and permission decisions, start with `forge_harness::Harness::in_memory()`. Inject skills, bundle files, agent profile documents, check definitions or permission rules through the builder and call `build()?`. Put these integration cases in `forge-harness/tests/behavior/`. Check what the selected provider sees or which action a policy permits. Avoid creating directories, configuration files, databases and repository seeds for these cases. Exercise filesystem discovery, path identity and persisted state separately when those are the behavior at risk.

For a service workflow, import `forge_test::prelude::*` and start with `let mut test = Test::new().await?`. Use `test.provider().respond("Done").await?`, then `let exchange = test.chat("Review").await?`. When you need to act before settlement, split that into `let prompt = test.submit("Review").await?` and `test.settled(&prompt).await?`. Assert the saved outcome and finish with `test.shutdown().await`. See [working examples](references/recipes.md).

Each call to `test.provider().turn([...]).await?` queues one sequence of `TestPromptStep` actions for the next provider invocation. Use `step::run_check("first")`, `step::barrier("waiting")` and `step::response("Done")` for ordinary actions. Use `respond` for a single reply. Queue behavior before submitting. Use the typed provider controls in `forge-test`. Use `step::tool` with real tool arguments only when no dedicated helper fits. Check names and arbitrary tool arguments are validated at runtime.

Use the `testing` skill for fixture design and `protocols` for transport boundaries. Prefer a high-level operation such as `test.fork_to("claude").await?`. For a specific editor command, use `test.client.rpc(Some(&test.session), SessionCommand::pause("pause")).await?` with `forge_harness::protocol::SessionCommand`. Read session state through `client.state(session).await?` and its `ActiveState` fields. Use `send_rpc` for interleaving and `rpc_response` when the response envelope matters. Inspect `Response::error()` for a rejected operation. Add missing typed operations to the owning protocol module. Keep method strings, JSON construction, and frame decoding out of scenarios. Do not move synthetic replies into JSON files or test Serde round trips.

## Choose the Rust suite

Extend an existing integration suite when possible. Group related cases under `<crate>/tests/<suite>/main.rs`.

| Behavior | Location and boundary |
| --- | --- |
| Session, Stop, check delivery, agent coordination | `forge-harness-service/tests/service/` with `forge-test` |
| Provider wire classification or ordering | Adapter's own `tests/` and native peer. Use `forge-providers` for provider semantics. |
| Saved protocol payload, logs or Git template only | Owning crate's `tests/` with `forge-test-support` |
| Private implementation invariant | Apply every exception criterion below before keeping a test under `src/`. |

## Decide what deserves coverage

Use the behavior under test to choose among three outcomes.

| Decision | Examples |
| --- | --- |
| Keep a focused unit test | A complex algorithm mishandles a boundary, a data structure loses entries during rebalancing, or a binary decoder accepts a truncated frame. |
| Write an integration test | A late provider event affects a successor, an interrupted check loses its result, or reopening a session replays input twice. Exercise the real components together with a controlled external peer. |
| Delete or skip | A constructor copies fields, a getter returns a value, a wrapper forwards arguments, a literal maps to an obvious enum, or an assertion restates setup. Even unique coverage of this kind needs no replacement. |

## Require a specific reason for each Rust unit test

Treat any Rust case under `src/` as a unit test, including a separate test-only file or directory. Keep or add one only when **all** of the following hold.

1. It protects a nontrivial private invariant with a concrete failure mode. Examples include an algorithm’s boundary condition, a data structure losing entries, a decoder accepting truncated bytes, transaction atomicity or a forbidden SQL read on a live path.
2. An integration test using the public API, a scripted peer, an injected failure or a paused clock cannot detect that failure. A difficult setup, access to private fields or a shorter unit test is insufficient justification.
3. It asserts an independently known result. Avoid mirroring the implementation, inspecting incidental lock state, or adding production test hooks.
4. A brief comment explains what would break and why public observations miss it. For example, a correct transcript alone cannot reveal an extra SQL read during streaming.

A parser, algorithm or data structure with a usable public interface still belongs in `tests/`. Exercise races, cancellation, retries, provider events, permissions and recovery through integration tests with controlled mocks. Use a held interrupt to prove Stop acknowledges before collection. Reserve private concurrency tests for an invariant that remains invisible through those controls.

When reviewing old tests, delete obvious construction checks, simple getters, pass-throughs and duplicates. For a duplicate, identify the surviving case and the same failure it detects. Replace a private workflow test only when it catches a meaningful behavioral failure. Preserve distinct failure paths and platform-specific coverage. Avoid adding a public API solely to move a test.

## Audit requests and observations

Trace every `serde_json::Value`, including inferred values, aliases, collections and test assertions. Replace known shapes with the production request, response or event type. Pass typed arguments directly to `step::tool` or `call_tool`. Use `query_tool::<T>` when the tool returns a structured reply. For raw model-visible text or refusals, inspect `ToolReply::is_failure()` and `ToolReply::text` from `call_tool`. Keep arbitrary schemas only in tests that exercise generic schema handling. Record the reason for each remaining open payload when reporting a migration.

In Lua production modules, use one `local rpc = require("forge.rpc")` and a named operation such as `rpc.active.stop(session_id, {}, callback)`. In tests, import it once inside the case or an isolation hook. Install `mock_client.new()` from `tests/support/mock_client.lua` in the case. Register each RPC with `host:respond`, `host:handle` or `host:defer`. Use `host:take` for delayed responses. Never override `client.request` in a test. Keep the real client for transport tests and mock the process instead. Replacing `package.loaded["forge.client"]` can leave captured references connected to a real host.

## Exercise the transition

When migrating a fixture, check who owns the transition. For example, send an answer through the question RPC and inspect the returned snapshot. Assigning `snapshot.questions[0].resolution` skips revision validation, persistence and delivery. Use `step::ask`, `step::reply` and `step::revise` for the provider side. Reuse production command types in these helpers. A fixture may describe an existing saved record when the test exercises restoration.

## Read typed state

Use the service response or `test.store` for saved state. Reuse a typed `SqliteStore` read such as `load_exchange`, `load_plan` or `list_agent_task`. If the application lacks a meaningful entity query, implement it on the owning store with a typed return value and reuse it. Keep SQL, connection handles, column names and serialized row formats out of workflow tests. Never add a production method just to expose a table, a test counter or an internal flag.

Use scoped fault fixtures in `forge_test::storage` for deterministic write failures. Keep deliberate corruption or recovery setup behind a named operation. Only storage-specific tests that verify schema, transactions or actual read boundaries should directly use SQLite. Use the production in-memory history schema when a single connection suffices. A reader on a second connection cannot enforce a no-read assertion on the writer.

## Control ordering

Arm holds before launch. A dispatch, provider acceptance, editor acknowledgement and durable commit are distinct observations. Keep the exact turn when injecting late events. Preserve unrelated replies and notifications through the shared client. Use a paused Tokio clock for deadlines.

Reject trivial getter tests, mock self-checks and duplicate assertions with no distinct failure mode. Never manufacture real contention, run check commands, sleep for races, mutate internal locks, register global fixture paths or introduce production test hooks. A Stop test must observe acknowledgement while collection is still blocked.

Follow the Rust and nextest skills for language and runner details. Inside Harness use configured checks. Outside Harness follow `nvim/contributing/forge/building-and-testing.md`.
