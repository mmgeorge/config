---
targets: ["claudecode", "copilotcli", "antigravity-cli"]
globs:
  - 'nvim/plugins/forge/rust/crates/forge-provider*/**/*'
  - 'nvim/plugins/forge/rust/crates/forge-harness/src/session/provider/**/*'
  - 'nvim/plugins/forge/rust/crates/forge-harness/src/session/input*.rs'
  - 'nvim/plugins/forge/rust/crates/forge-harness/src/session/tools/runtime.rs'
  - 'nvim/plugins/forge/rust/crates/forge-harness-service/tests/service/runtime/retry.rs'
  - 'nvim/plugins/forge/rust/crates/forge-harness-service/tests/service/**/steering.rs'
---
# Forge providers

Treat any shared Forge feature or cross-adapter defect as applying to **every selectable provider** unless the user restricts the scope. The provider running the current session, a sample trace, or the first working adapter does not narrow the scope. For a defect observed in one adapter, check sibling adapters under `nvim/plugins/forge/rust/crates/forge-provider-*` plus `forge-provider-runtime` and `forge-harness/src/session/provider/`, fix shared causes once, and keep native fixes local to affected adapters.

## Establish coverage

Before designing or editing, trace the operation from the Harness caller through the provider boundary:

1. Read `providers.md` and `harness.md` in `nvim/plugins/forge/contributing/architecture/`, and inspect the closest operation in `nvim/plugins/forge/rust/crates/forge-provider-api/src/provider.rs` and its callers.
2. Enumerate every selectable entry in `nvim/plugins/forge/rust/crates/forge-providers/src/registry.rs`, following each to `forge-provider-<name>/definition/src/lib.rs` (declared support), `src/registration.rs` (factory), and its native implementation (negotiated support). Keep the ordered catalog in `forge-provider-fixtures` in sync when adding an adapter. Antigravity uses ACP in `forge-provider-antigravity`, shared execution lives in `forge-provider-runtime`, and `forge-provider-mock` cannot prove native support.
3. For each provider, identify the native operation, preconditions, and verification test from the installed SDK, protocol schema, negotiated capabilities, and wire fixtures. A CLI command or incoming event alone does not prove the adapter can issue a request.

When a provider cannot implement the requested behavior, **tell the user as soon as the gap is clear**: name the provider, the missing or conditional operation, the evidence, and the user-visible effect. Continue the supported work, and ask before altering agreed behavior or adding a workaround with different effects.

## Implement and verify

Keep shared policy in Harness and translate native requests, events, and identities at the adapter boundary (for example, adapters identify approval callback targets while Harness verifies host-tool identity, saved rules, access limits, and approval mode). Implement shared behavior once and adapt every supported provider to the same event order, identity, cancellation, and user-visible contract. Audit inherited optional trait defaults and implement every supported adapter in the same change (never simulate an unsupported operation with side effects, such as starting a chat turn to rename a thread).

Use `forge-testing` to test the shared path and each affected adapter at its native boundary, covering both advertised and absent support for negotiated features. Verify actual requests or observable effects rather than relying on mocks or builds alone. Before handoff, reconcile outcomes against `registry.rs`, group providers by outcome, name every exception and unverified gap, and distinguish wire fixtures from live provider runs.

## Delivery and retry

For input delivery changes, render the selected context with `PromptRequest::blocks` before the authored `TurnInput::user_input`, report the exact handoff through `DispatchReporter`, and exercise native rejection, lost acknowledgement, and steering consumption on the original invocation. With the mock provider, cover Stop before and after handoff, owner loss, and explicit resend. For aside steering, verify that claiming the existing inbox row preserves its position and permits the next user steer.

For retry changes, verify the final native result and preceding lifecycle against the adapter's schema. Distinguish provider-managed retries from terminal errors, match structured fields narrowly, and cover neighboring failures, completed side effects, unknown codes, exhaustion with different messages across attempts and a blank last message, distinct continuation identities, and final-failure-only explanations.

## Preserve native Stop behavior

End a turn with the provider's native interrupt and keep its process and conversation alive. Never terminate or restart a provider to stop a turn, end a process the turn started, or clean up afterward (including shell commands, running tools, background terminals, unanswered starts or steers, and opening providers).

If a process outlives an interrupt, fix it in that adapter's interrupt path or report it. Keep Copilot's existing exception (ending the interrupted foreground command's own processes because Copilot cancels only the wrapper), and require evidence before adding the same behavior elsewhere. The only two other exceptions are Stop with child agents unreachable by a root interrupt, and recovery after an interrupt fails or goes unanswered past `STOP_INTERRUPT_DEADLINE` (report the interrupt error first). Get explicit user approval before adding another exception. See `nvim/plugins/forge/contributing/architecture/providers.md`.
