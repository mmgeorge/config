# Commit-message generation latency

Forge saves the provider and model selection and generates each commit message in a fresh conversation. At the measured baseline, Forge opened and stopped the CLI for every request and finished closing the conversation before returning the draft. See the [current temporary generation lifecycle](../nvim/contributing/forge/architecture/commit-messages.md#temporary-generation).

## Measured baseline

The Copilot SDK trace immediately before commit `fb379fa7` (December 4, 2026, 5:23 PM Pacific) took **9.00 s** from SDK startup through shutdown. The trace timestamp aligns with the Git commit, but the trace does not record its hash. Cleanup took more than half of the measured time.

| Phase | Time (s) | Main cost |
| --- | ---: | --- |
| Provider setup | 1.75 | Two `models.list` calls took 811 ms and 817 ms. The two `sdk.start` calls took 43 ms combined, and `session.create` took 63 ms. |
| Model turn | ~2.21 | Inferred from the gap between the last setup call and first cleanup call. Includes provider overhead, not just inference. |
| Cleanup | 5.04 | `session.detach` took 5.02 s and reported success. |

The preceding trace took **9.04 s**, including **5.03 s** in `session.detach`. The local trace IDs are `generation-04142141-7e02-4b99-80ae-74c120e32b78` and `generation-cd193b5c-8c80-49c9-84e7-627b506e9050`, respectively. These measurements cover the provider lifecycle, not diff preparation or editor redraw.

### Direct detach measurements

A local JSON-RPC client opened a disposable session on the SDK-bundled Windows `copilot-runtime.exe` 1.0.103 and timed the native reply to `session.detach`. A session that received no prompt took **5.014 s** to detach. A one-word reply followed by `session.idle` took **6.019 s** to detach. Waiting another seven seconds after idle still gave **6.033 s**. Closing stdin after the acknowledgement let the process exit in **9–13 ms**. The runtime can reproduce the wait without Forge, the SDK event-loop join, a commit diff, or even a model turn. An empty session on the separately installed 1.0.117 runtime also took **5.017 s** to detach.

## Why the baseline started two Copilot processes

The host used to build a provider for each generation request. The isolated worker asked its workspace discovery client to resolve the selected model and tuning. Opening the temporary conversation then created a second CLI client and checked its model catalog. The pinned Rust SDK (1.0.26) caches a successful model list on each client, so both clients paid for a cold lookup on every draft.

Interactive timelines have a different lifetime. One Forge host serves all tabs in a Neovim process. Entering a distinct interactive timeline opens its provider session in the background. Subsequent prompts reuse it, and a saved-session preview only reads the transcript. A successful fork opens the child's provider session once its copied history is ready. Forge gives active Copilot and Codex conversations separate processes so collecting a failed process can preserve sibling conversations. Both protocols support multiple conversations in one runtime. [Host ownership](../nvim/contributing/forge/architecture/host-and-protocol.md#ownership-split), [timeline startup](../nvim/docs/forge/commands.md#L55), [Codex binding termination](../nvim/rust/forge/crates/forge-providers/src/codex/provider.rs#L2670), [Copilot SDK runtime sharing](https://github.com/microsoft/copilot-sdk/blob/main/docs/getting-started.md), [Codex app-server thread operations](https://developers.openai.com/codex/app-server/).

## Changes in order of payoff

**Disable Copilot session telemetry for isolated generation and keep normal detach.** In a disposable run with detailed runtime logging enabled, task and terminal cleanup finished in 15 ms. Copilot spent 5,007 ms shutting down its session telemetry service. Skipping detach and calling the raw `runtime.shutdown` RPC with one completed turn still took 6.014 s. The SDK's ordinary client stop explicitly detaches every session still registered. With `enableSessionTelemetry: false` at session creation, successful detach took **8 ms** for an empty session and **4 ms** after a one-word reply. Set the pinned Rust SDK's `enable_session_telemetry` field to `Some(false)` when creating an isolated session. This opts those sessions out of Copilot session telemetry and allows Forge to keep waiting for cleanup and reporting its errors. Verify the end-to-end effect through Status. [Isolated Copilot session configuration](../nvim/rust/forge/crates/forge-providers/src/copilot/session.rs#L228).

**Consider earlier delivery for providers whose cleanup remains slow.** The isolated worker can publish validated text before closing the binding if a host-owned job retains the provider, stream, trace, and temporary resources through cleanup. That would require reporting a later cleanup failure separately. The Copilot probe reached millisecond detach latency with the existing synchronous ordering. [Validation and close](../nvim/rust/forge/crates/forge-harness/src/provider/text_generation/isolated.rs#L400), [outer shutdown](../nvim/rust/forge/crates/forge-harness/src/service.rs#L2596).

**Resolve the model once on the client that generates the commit.** Use the catalog to choose the default or explicitly selected model and validate its reasoning level and service tier. Carry that resolved selection into session creation and turn submission. For Copilot, verify one native `models.list` RPC on a cold client and zero additional RPCs on the next commit when the same client's catalog cache is valid. Count the native requests because Forge's wrapper can also time an SDK cache hit. Removing the second cold fetch saves about **0.8 s** on the recorded request. Together with disabling isolated-session telemetry, the projected cold provider time is **about 3.2 s**.

**Reuse one Copilot client for generation in the same workspace.** Let the host own that client across requests with matching launch configuration. Create a fresh native session for each diff. The first request pays for startup and one catalog fetch. Later requests reuse both, and the previous session can detach while another starts. The measured 63 ms session creation plus the inferred 2.21 s turn gives a warm target of **roughly 2.3 s** for the provider portion. The change needs request-scoped cancellation because generation currently cancels by shutting down its entire provider. Closing one session must preserve its siblings. A dead transport must fail every affected job and be replaced before the next request.

Verify time to draft and time to completed cleanup separately on a cold request and two consecutive requests. Include diff preparation and editor delivery in the user-visible measurement. Exercise regeneration while the previous session is closing, a cleanup failure after successful delivery, and host shutdown with cleanup outstanding. A mock provider that holds the close acknowledgement can prove the draft arrives first without a timed sleep.

## Which settings constrain process reuse

Commit generation reads the independent Commit provider, model, thinking, and speed settings. The host constructs a separate access policy with writes off, supplies no host tools, and denies permission callbacks. Changing an interactive tab's approval mode, extra directories, or sandbox preference therefore leaves the commit policy intact. The Workflow shell selects how Forge runs checks. [Generation settings](../nvim/rust/forge/crates/forge-harness/src/service.rs#L94), [generation access](../nvim/rust/forge/crates/forge-harness/src/provider/bridge.rs#L2100), [isolated session request](../nvim/rust/forge/crates/forge-harness/src/provider/text_generation/isolated.rs#L325).

**Copilot** takes the executable, launch arguments, and initial working directory at process start. Each fresh SDK session receives its own model, effort, tool list, permission handler, and resource configuration. Forge exposes native OS sandboxing only for Codex. A warm Copilot client scoped to generation in the same workspace can keep applying those restrictions per request. [Copilot launch](../nvim/rust/forge/crates/forge-providers/src/copilot/runtime.rs#L195), [session configuration](../nvim/rust/forge/crates/forge-providers/src/copilot/session.rs#L194).

**Codex** receives sandbox mode, writable roots, and the Windows sandbox implementation at thread open. Forge sends the sandbox policy again at turn start and requests read-only access with sandbox network access off for generation. One resource setting has wider reach. Forge calls `skills/extraRoots/set` when configuring a binding, and Codex defines it as replacing the skill discovery roots for the whole process. A commit binding sets those roots to empty and could disturb an interactive sibling's skill discovery. Use a generation-only process for reuse. [Thread security](../nvim/rust/forge/crates/forge-providers/src/codex/security.rs#L46), [isolated turn](../nvim/rust/forge/crates/forge-providers/src/codex/provider.rs#L650), [skill configuration](../nvim/rust/forge/crates/forge-providers/src/codex/resources.rs#L63), [app-server API](https://developers.openai.com/codex/app-server/).

**Claude Code** selects the conversation, MCP configuration, and plugin directory at launch. Its temporary launch also disables tools, permission prompts, persistence, and hooks. **Antigravity** launches with a workspace and private agent profile, and Forge uses its worker-per-session mode for HTTP MCP. Early delivery can benefit both adapters while preserving their process lifecycles. [Claude launch arguments](../nvim/rust/forge/crates/forge-providers/src/claude/process.rs#L103), [Antigravity profile launch](../nvim/rust/forge/crates/forge-providers/src/acp/connection.rs#L333), [Antigravity ACP flags](https://antigravity.google/docs/ide/extensions/acp/#flags).

## Verification after implementation

A disposable repository with one text file exercised three successive `repository.generation` requests through the rebuilt Forge host. Times include diff preparation and receipt of the IPC draft. Each provider started one native process for all three drafts.

| Provider | Cold draft | Warm draft 1 | Warm draft 2 |
| --- | ---: | ---: | ---: |
| Copilot | 3.14 s | 2.09 s | 2.47 s |
| Codex | 3.21 s | 1.73 s | 2.00 s |

Copilot spent 629 ms on its first catalog fetch. Every subsequent catalog call measured under 1 ms, and each native detach took 4 ms. Codex made one `model/list` call per draft at 1–2 ms each. Both hosts shut down successfully after the third draft. The fixture that holds the first native close verifies that a second draft can finish while the first conversation is still closing.

Two more requests per provider exercised the same IPC path with low reasoning. Claude Code used Haiku. Antigravity used Gemini 4 Hydrogen because its installed catalog did not offer Flash.

| Provider and model | Time to draft | Cleanup after reply |
| --- | ---: | ---: |
| Claude Code, Haiku | 2.04 s, 2.21 s | 0.48 s, 0.63 s |
| Antigravity, Gemini 4 Hydrogen | 3.47 s, 3.54 s | 0.05 s, 0.05 s |

Each request created one private profile. The probe observed that profile disappear and all Forge child processes exit before sending the next request. Antigravity recorded one successful `session/new`, `session/prompt`, and `session/close` per draft. Both hosts exited successfully.

## Verification with a spare conversation

Two drafts per provider exercised the shared spare policy on the same small fixture. The second request started after its spare was ready. Each host recorded three successful preparations for two drafts and collected the unused third conversation at shutdown.

| Provider and model | First draft | Draft with ready spare | Spare preparation |
| --- | ---: | ---: | ---: |
| Claude Code, Haiku | 1.66 s | 1.19 s | 0.37–0.38 s |
| Antigravity, Gemini 4 Hydrogen | 3.39 s | 1.85 s | 1.23–1.33 s |
| Copilot, GPT-6 Luna | 2.30 s | 1.56 s | 0.07–0.08 s |
| Codex, GPT-6 Luna | 2.07 s | 1.32 s | 0.15–0.17 s |

The draft times cover Forge IPC through a disposable repo and include model turnaround. All four hosts exited successfully with their private profiles collected.
