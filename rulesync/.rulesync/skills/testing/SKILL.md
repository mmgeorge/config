---
name: testing
description: >-
  Decide whether a change needs tests. Design, write, review, migrate, or
  prune automated tests. Use when choosing
  between integration and unit tests, building test clients and fixtures,
  mocking external systems, reproducing races, or reducing slow or brittle suites.
---

# Testing

## Decide whether a test is needed

Trust the underlying library for its documented behavior. Adding tracing calls, applying `#[instrument]`, or deriving Serde's `Serialize` and `Deserialize` on a type generally needs no new tests. Skip assertions that a log call emitted a message, a derived type round-tripped, a constructor assigned its arguments, or a mock returned its configured response.

Start with a failure a user or another component would notice. Add a test when the application owns a decision that could plausibly go wrong, such as redacting credentials, routing diagnostics to the right session, or preserving compatibility with an existing wire format. Exercise that decision at the smallest public boundary.

## Choose the smallest public boundary

Prefer an integration test in the owning component's test directory. In Rust, use `<crate>/tests/` for public behavior, including a single public algorithm or decoder. Follow the project's conventions for grouping cases into test binaries. Keep provider-specific cases with the adapter. Put coordination across providers in the service that owns that workflow.

Keep a private unit test only for a consequential invariant that a public test cannot observe or isolate. Examples include an algorithm's tie-breaking under overflow, a data structure losing entries during rebalancing, or a binary decoder retaining the wrong offset after truncated input. Explain the failure and why public observations miss it. Private access, easy setup, or a short runtime alone do not justify it.

Audit direct assignments to lifecycle fields such as status, phase, resolution and outcome. A fixture can describe a starting state. Exercise the transition under test through its owning command or domain method, then assert an observable consequence. When replacing untyped payloads, look for an existing operation that owns validation, persistence and notifications. Reuse its request type and retire duplicate test structs. Avoid adding a setter solely to hide a direct assignment.

Delete getter tests, obvious field mappings, forwarding checks, library round trips, duplicates, and assertions that restate the implementation. Before pruning a long case, identify which distinct failures it catches. Keep a single focused case for each meaningful outcome. Move a workflow to a public test when the behavior matters but the current test inspects private state.

## Build a test API for a substantial system

Read two or three related cases together. If each assembles a workspace, opens a store, wires channels, creates a provider, or builds RPC payloads, improve the fixture before adding another case. Give tests one obvious entry point and ordinary defaults. Keep the API small enough that a reader can see which facts the test changes.

- Put reusable application setup in a shared test library. Let a builder inject a provider, skills, settings, permissions, and check definitions in memory. Return an isolated client, a session handle, a typed observer for durable state, and ownership of cleanup. Keep lightweight leaf tests independent of the full application dependency graph.
- Audit mock inputs, captured calls and assertions for dynamic values and string-key lookups. Reuse the production request and response types or add a typed observation to the test client. Keep the mock transport responsible for encoding. Replacing JSON with a hand-built map, a second set of wire structs or a fixture file preserves the same coupling.
- Reuse the production client or typed operations. Give common actions names such as `submit`, `fork`, `stop`, and `wait_for_turn`. Keep operation identity explicit in a replay test. Preserve the option to send and await separately for concurrency. Use the `protocols` skill for RPC and event boundaries.
- Provide one way to configure a mock peer. Model the peer's actions in order, including messages, tool requests, acceptance, failure, and completion. Expose typed observations of what the system actually sent. Put adapter-specific events behind that adapter's mock API. Avoid inline protocol objects, JSON strings, and files of fabricated replies.
- Keep the real component under test in the path. Mock its external collaborators. A fake that makes the same decision the test intends to verify cannot detect a regression in that decision.
- Expose missing observations through the owning API. For example, add a useful typed entity query to the real store when necessary. Avoid raw connections, test-side SQL, private maps, or test-only branches in production code.
- Keep a one-off domain fixture near its cases. Share it when multiple callers need the same semantics. Avoid helpers that only rename one call, arbitrary parameter bags, and helpers that perform the whole scenario and its assertions.

For example, a provider handoff case can start from an idle conversation with one known message. In pseudocode, the test should read at this level.

```text
chat = fixture.conversation("Remember harbor")
child = chat.fork_to(alternate)
child.submit("Which word?")
expect(alternate.next_turn().handoff.prompts).to_equal(["Remember harbor"])
child.submit("Thanks")
expect(alternate.next_turn().handoff).to_be_absent()
```

Both deliveries matter to the claim that a handoff happens once. Test a busy source rejecting a fork separately. Keep the fixture responsible for creating the conversation and observing turns, and keep the expected content visible in the case.

## Control timing and side effects

Arrange the state immediately before the action. Inject a skill to test whether a session can use it. Test discovery separately with a temporary directory and an assertion on the loaded catalog. Use a real file, database, executable, or network only when its behavior matters. Keep disposable data outside the checkout and clean it up on failure.

For a race, arm a barrier before submitting work, wait for the collaborator to signal arrival, perform the competing action, observe the promised effect, then release the barrier. Keep release and teardown reliable on assertion failure. Inject failures at an existing dependency boundary. Use a paused clock for deadlines. Avoid sleeps, busy polling, and manufactured contention. A timeout may bound a hung test.

## Review each case

Aim for 10–25 formatted lines including setup. Use 25 as a review prompt. Remove irrelevant setup, split unrelated outcomes, and keep a causal sequence together when splitting it would hide the bug. Never compress statements or hide assertions to meet a line target.

For a regression, reproduce the failure before changing the implementation. Check that the failing assertion identifies the intended problem. Run affected cases, then their enclosing suites according to the project's validation rules. Fix the source of a flaky result. Repeated passes cannot establish that a race is resolved.
