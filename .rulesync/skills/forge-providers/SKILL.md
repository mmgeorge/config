---
name: forge-providers
description: >-
  Design, implement, debug, and review Forge provider behavior across all native
  adapters. Use when a Harness feature needs native support, even when the request
  names no provider, or when changing forge-providers, a forge-provider-* crate,
  provider capabilities, session operations, turn delivery, approvals, Stop, or recovery.
  Exclude editor-only presentation and Rulesync target configuration.
targets:
  - '*'
---

# Forge providers

Treat a shared Forge feature as a request to implement it for every selectable
provider. The provider running the current conversation, a sample trace, or the
first working implementation does not narrow the scope. Honor an explicit
provider restriction. For a provider-specific defect, check whether the cause
is shared and keep native fixes local to affected adapters.

## Establish coverage

Before proposing a design or editing code, trace the feature from the Harness
caller through the provider boundary. Paths below start at the repository root.

1. Read the relevant procedure in `nvim/contributing/forge/README.md` and the
   provider and Harness chapters it names. Inspect the closest existing operation
   in `nvim/rust/forge/crates/forge-provider-api/src/provider.rs` and its callers.
2. Enumerate the selectable entries in
   `nvim/rust/forge/crates/forge-providers/src/registry.rs`. Follow each entry to
   `forge-provider-<name>/definition/src/lib.rs` for declared support, to
   `src/registration.rs` for its factory, and to the native implementation
   for negotiated support. Keep the ordered catalog in `forge-test`
   in sync when adding an adapter. Antigravity uses ACP in
   `forge-provider-antigravity`. The shared execution code lives in
   `forge-provider-runtime`. The mock exercises Harness behavior and cannot
   establish native support.
3. For each provider, identify the native operation, the conditions under which
   it works, and the test that can demonstrate it. Check the installed SDK,
   protocol schema, negotiated capabilities, and existing wire fixtures. A CLI
   command or incoming event alone does not prove the adapter can issue a request.

When a provider cannot implement the requested behavior, **tell the user as soon
as the gap is clear**. Name the provider, the missing or conditional operation,
the evidence, and what the user will experience. Distinguish unsupported behavior
from support that could not be verified. Continue the supported work. Ask before
changing the agreed behavior or introducing a workaround with different effects.

## Implement and verify

Keep shared policy in Harness. Adapters translate native requests, events, and
identities into Forge types and translate Forge responses back. For example,
adapters identify the target of an approval callback. Harness verifies host-tool
identity, applies saved rules and access limits, then consults the session
approval mode if a decision is still needed.

Implement the shared behavior once and adapt each native protocol to the same
contract. Preserve event order, identity, cancellation, and user-visible behavior.
An optional trait method allows a provider to decline support. Audit every
inherited default and implement every supported adapter in the same change.
For example, a best-effort session rename may wait for a native thread to become
ready. Sending a chat prompt to simulate a rename would start a turn.

Use `forge-testing` for Rust fixture selection. Test the shared path and each affected adapter at its native boundary. For
negotiated features, cover both advertised and absent support. Verify the actual
request or observable effect. A passing mock or a successful build can miss an
adapter that silently uses the default.

Before handoff, reconcile the results with the registry. In the final answer,
group providers with the same outcome, name each exception and its practical
effect, and say what remains unverified. Distinguish wire fixtures from live
provider runs.

## Preserve native Stop behavior

End a turn with the provider's native interrupt and keep its process and
conversation. Never terminate or restart a provider to stop a turn, end a
process the turn started, or clean up afterward. This holds for shell commands,
running tools, background terminals, unanswered starts or steers, and providers
that are still opening.

If a process outlives the interrupt, fix it in that adapter's interrupt or report
it. Copilot cancels only the command wrapper, so its adapter also ends the
interrupted foreground command's own processes. Keep that step. Require evidence
that another provider leaves an interrupted command running before adding the
same behavior there. See `nvim/contributing/forge/architecture/providers.md`.

The two existing exceptions are Stop with child agents that a root interrupt
cannot reach, and recovery after an interrupt fails or stays unanswered past
`STOP_INTERRUPT_DEADLINE`. Report the interrupt error before recovery. Get the
user's specific approval before adding another exception.
