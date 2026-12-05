# Change write scope without reconnecting the provider

## Problem

Forge classifies any effective filesystem access change as a tree replacement. For Copilot, provider reconfiguration detaches the native session and resumes its history. Two measured write toggles took 5.53 s and 5.45 s, with 5.26 s and 5.23 s spent in `session.detach`. An idle session still takes the detach path because the current decision depends on the settings change, not on whether there is a turn to interrupt.

## Goals and scope

Separate interrupting a turn from replacing its provider session. Apply the same policy across Copilot, Claude Code, Antigravity, and Codex when switching between writes off, workspace writes (`w`), and full writes (`wx`). Shift-Tab, `/write`, `/write full`, and equivalent settings edits use the same path. Preserve the existing behavior for mixed changes that also alter read scope, sandbox enablement, isolation mode, shell, or provider resources. Do not change the meaning of approval modes or extend the coverage of provider permission callbacks.

Record the access label each turn starts with so the timeline can distinguish read-only prompts from writable ones without consulting the session's current settings.

## User-visible behavior

- **Idle session:** Commit the new scope and update the indicator without waiting for a provider RPC. Do not start a turn, detach, reconnect, or reload tools and MCP servers.
- **Active turn:** Interrupt generation, commit the new scope, and resume the same exchange with its original input and attachments on the existing provider session. Preserve the existing restart notice and respect an explicit stop that supersedes replay.
- **Approved or running call:** The scope change is not a revocation. Do not withdraw an existing approval, cancel the call solely because its scope changed, or replay a completed side effect.
- **New call:** Authorize it under the committed scope, even in the same exchange. A previous call's approval never authorizes a new call.
- **Effective no-op:** Do not interrupt or reconfigure anything.

### Prompt colors and historical access

Record the canonical access label for each new turn and display it in parentheses, for example `(rxwx)`. Use the stored label to color that turn's prompt in the timeline. Labels `r` and `rx` use green because writes are off. Labels `rw`, `rxw`, `rwx`, and `rxwx` keep the existing salmon. A historical prompt with no recorded label keeps salmon and shows no fabricated label.

The `>` in the live prompt buffer uses green when the current committed scope has writes off and salmon otherwise, including when current permissions are unavailable. A committed toggle updates the live marker without recoloring past prompts.

## Implementation

1. **Separate interruption from provider reconfiguration.** [`ConfigurationCandidate::effect()`](../nvim/rust/forge/crates/forge-harness/src/broker/configuration.rs#L238) currently routes access differences through `ReplaceTree`. Classify write-scope-only changes by comparing the validated previous and proposed configurations, not by the initiating command. Represent interrupt-and-replay without native reconfiguration as distinct from both a local change with no interruption and a provider replacement. Preserve existing precedence for mixed changes.
2. **Order the transition through the exchange owner.** Route the new case through the [owner's settings transition](../nvim/rust/forge/crates/forge-harness/src/exchange/settings.rs#L330). If active, stop generation at a boundary that respects approved calls. Commit the policy, publish the updated scope, and use the existing replay machinery to resume the original input rather than synthesizing a new prompt. Keep toggles serialized so each resolves against the preceding selection. A failed commit must not publish the new scope or replay with it. If replay fails after commit, report that the policy changed but the turn did not resume.
3. **Keep the binding and resources intact.** Skip the native configuration path for a write-only transition. In Copilot, that means avoiding [`SessionReuse::Refresh`](../nvim/rust/forge/crates/forge-providers/src/copilot/provider.rs#L3642), along with the detach, native history resume, skill profile rebuild, and MCP restart it triggers. Keep the equivalent native session or thread identity on the other adapters. Update the policy used by subsequent invocations and by any surviving helper or child that can request a new tool action. A retained callback must not authorize a new request using a stale write scope.
4. **Apply sandboxed Codex policy on the next turn.** Forge exposes OS sandboxing only for Codex. With sandboxing on, [`CodexSecurity::apply_turn()`](../nvim/rust/forge/crates/forge-providers/src/codex/security.rs#L87) must populate `turn/start` from the updated access policy, including sandbox mode, writable roots, and runtime workspace roots where applicable. Keep the native thread ID. An idle toggle does not need a turn to install the policy. With sandboxing off, the native sandbox mode remains unchanged. Harness enforces the committed scope on calls it governs, not on native operations that never request permission.
5. **Persist the turn's access label.** Derive it from the effective policy selected for that invocation using [`AccessPolicy::abbreviation()`](../nvim/rust/forge/crates/forge-provider-api/src/access.rs#L164). Capture it when Harness admits the turn for dispatch, not when the user types or queues the prompt. Carry it through the persisted [`Turn`](../nvim/rust/forge/crates/forge-harness/src/turn/execution.rs#L146), its header, and the timeline projection. A restarted turn gets its own label from the new policy. Never overwrite the interrupted turn's label, including when both attempts share one exchange and prompt.
6. **Separate styling from prompt identity.** Render the historical label and color from turn metadata. Preserve the semantic prompt marker used by navigation and response reveal and change only its visual treatment. In the prompt buffer, derive the `>` highlight from the same committed access state as the winbar, rather than from the last recorded turn or a pending toggle.

## Risks and mitigations

An adapter's interrupt operation may stop tools as well as generation. Verify the boundary on each adapter. Where generation cannot stop independently, let the approved call settle before interrupting, then prevent a new call from slipping through under the old scope during the handoff. If an adapter cannot preserve approved work and hold new admissions at that boundary, establish what it can guarantee before enabling the new path for it.

An interrupted turn can leave accepted input and tool results in native history. Verify that same-session replay uses the existing interruption and input-recovery contract without duplicating the original prompt or an already-completed write. A real provider failure during interruption or replay follows the existing recovery path. A normal write toggle does not reconnect as a fallback.

Updating policy in place without interrupting would also avoid detach on callback-only providers, but it would give Shift-Tab different behavior from sandboxed Codex, whose native policy is set at turn start. Keeping the current refresh path or shortening the detach timeout would still put provider teardown on the critical path.

## Acceptance criteria

Use mock provider traces to assert lifecycle and authorization behavior, not just a faster indicator.

- Exercise off ↔ workspace and workspace ↔ full through the command and settings entry points. An idle toggle emits no detach, reconnect, resource reload, or turn start.
- An active toggle interrupts and replays the same exchange on the same native session. It preserves input and attachments and does not replay completed side effects.
- After scope narrows, a second write call in the same exchange is denied when outside the new scope. A previously approved call is not revoked. Cover a new call racing the transition and a surviving helper or child requesting a new call.
- On sandboxed Codex, inspect the next `turn/start` in both directions and verify the thread ID, sandbox mode, and applicable roots. With sandboxing off, verify that the write-only change leaves the native sandbox mode unchanged.
- Cover rapid toggles, a user stop that overtakes replay, commit failure, and replay failure after commit. Keep a mixed settings change as a control to confirm genuine provider reconfiguration still runs.
- Verify all six recorded labels render in parentheses and use the specified colors. Reload a session to confirm that a turn retains its label and color after later toggles. Verify a queued prompt records the policy at dispatch and a restarted turn records the new policy without rewriting the previous attempt.
- Load a pre-change turn with no access label and verify it remains salmon without a label. Verify the live `>` switches colors in both directions after a commit, defaults to salmon when permissions are unavailable, and does not change for a failed or pending toggle. Confirm that green timeline prompts still support the existing navigation and response-reveal behavior.

## Compatibility and rollback

Add the persisted label as optional metadata with a missing-field default. Existing sessions load in place without a backfill or a state version bump. Absence means unknown, not read-only. The existing transition classification remains available as a rollback if an adapter cannot meet the interruption and replay contract.
