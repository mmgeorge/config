# Provider configuration

Each [provider](providers.md) owns its configuration and discovers its native resources. Harness resolves saved overrides before opening a conversation. The adapter applies those choices to the native session and reports what it can observe.

## Settings

Harness merges the `[settings]` layer from the global, user and workspace TOML files in that order. It loads session overrides from the versioned history database and applies them to the inherited settings. Workspace values that govern access or tool behavior require matching locally approved values. A repository checkout cannot authorize those changes on its own.

The file layers hold extra directories, Windows isolation mode, timeouts and availability of subagent, LSP and session history tools. Sandbox enablement has a file default and a session override. The session owns its read and write scopes, approval mode, check editing and TUI test approval. Existing file settings that disable writes or set approval to Deny can still supply restrictive defaults. Applying file changes to a live session preserves its permission choices. See [session permissions](permissions.md#access-and-approval).

The versioned state directory holds remembered provider and model choices in `history.toml`. Choices are shared across workspaces and model selections are keyed by provider. Resuming a session restores its saved selection. Utility model choices inherit through the configuration files.

Configuration edits lock the shared document and preserve unrelated TOML sections. The host stores local preferences in private storage. A session change that needs the provider writes to the provider first, then the settings files, then the session row. The session row is the commit point. If a step fails after the provider accepted the change, Harness replaces the provider thread, because it is running with settings the session never saved. [Settings save](../../rust/crates/forge-harness/src/session/provider_settings/save.rs)

Forge resolves scoped provider launch settings when the host starts. The editor
shows saved and running values so a pending restart stays visible. Forge passes
the resolved numeric context window to Codex at launch. With Auto, Codex
resolves the window from its native configuration. Codex owns how that window
applies to subagents.

## Configuration timing

Each adapter declares when a change can apply in `ProviderIntegration.applications`.
Harness compares effective values after inheritance and provider limits. The
binding's capability manifest sets the strictest requirement for a batch.
The adapter checks the actual delta before writing to the native session.

**Live** keeps the CLI and its native session. **Session restart** replaces
the native session on the existing CLI. **CLI restart** launches a new process
and resumes the conversation. Forge handles all three automatically.
**Next open** leaves the current session unchanged until it opens again.
A dash means Forge does not offer that setting for the provider.

| Setting | Codex | Copilot | Claude | Antigravity |
| --- | --- | --- | --- | --- |
| Model and reasoning effort | Live¹ | Live | Live | Live |
| Fast and ultrafast | Live | — | — | — |
| Read and write access, extra directories | Live | Live | Live | Live |
| Approval mode, check editing and TUI test | Live | Live | Live | Live |
| OS sandbox | Live | — | — | — |
| Windows isolation mode | Session restart | — | — | — |
| Subagent tools | Session restart | Live | CLI restart | Next open |
| Skills | Session restart | Live | CLI restart | — |
| Provider MCP server enablement | Session restart | Live² | CLI restart | Next open |
| Instruction exclusions | — | Next open | — | — |
| LSP and session history tools, timeouts | Live | Live | Live | Live |

1. Codex reopens when a model switch changes native delegation support while delegation is enabled or requires clearing a prior effort that the update cannot reset.
2. Copilot refreshes the SDK session to restore inherited MCP defaults after removing an override.

A live change can still require an idle conversation. Harness owns turn interruption,
collection and replay. Idle changes preserve running checks. Reopening a session
or replacing a process can require collecting checks first. Approval, check editing,
TUI test, LSP and session history tools remain host decisions. Provider launch
switches require a host restart.

When only the write scope changes during a turn, Harness blocks new permission
callbacks and lets started writes finish under the old scope. If the turn still
runs, Harness pauses it, checks the settings again and saves the change before
resuming the exchange on the existing binding. [Write scope](../../rust/crates/forge-harness/src/session/turn_change.rs)

Codex updates the loaded thread for model, effort, speed and sandbox changes.
It keeps the event reader attached. Changes to the sandbox backend, skills
or MCP servers require releasing the old writer before starting or resuming the thread
on the same app server. A native update failure follows the normal recovery path.
Harness never assumes a failed write left the previous settings intact without
evidence from the adapter.

## Workspace instructions

Providers differ in how they discover instructions. Copilot resolves additional instruction directories from the workspace configuration and applies saved exclusions before publishing a binding. Harness remembers paths because native source IDs can change between sessions. Copilot decides when a path-specific rule applies.

## Resources

The editor lists provider-reported skills, MCP servers, instructions and agent definitions. The Codex adapter discovers custom agents from TOML files because the app server lacks a role catalog. It leaves enablement unknown. Harness queries the current binding when one exists. A workspace query can return a different catalog or lack discovery support. An unavailable catalog is distinct from a successful empty reply.

Providers discover and launch skills and MCP servers themselves. Harness saves only whether each one should be on, so it never holds a server's launch command or credentials. A saved override describes what Harness requests at launch. It supplies no evidence that a provider accepted a resource. A provider can report a configured MCP server without reporting readiness or tool details. Harness keeps that configuration separate from observations about the running server.

For interactive sessions, Harness sends explicit skill and MCP choices keyed by provider and resource name. An empty set of overrides leaves native defaults in effect, so a newly installed resource can appear without a Forge configuration change. Isolated text generation retains its separate isolation policy.

Copilot updates session options and verifies explicit skill and MCP choices against the native catalog. Claude uses process settings for native server preferences because the native toggle can write project preferences. Antigravity loads its private profile at startup.

Enablement and readiness are separate observations. A configured MCP server can still be connecting or require authentication, and Antigravity does not report live readiness.

Native open and resource edits share an admission boundary. A pending open retains its selection until the outcome is known. If a provider cannot change resources on a live binding, the picker can update defaults for a later open while showing the current binding's effective selection.

## Agent preferences

The [role preference store](../../rust/crates/forge-harness/src/session/agents/preferences.rs) scopes explicit choices in private storage to a provider and workspace. A definition's identity also includes its name and reported path. A save checks fresh discovery and rejects ambiguous names. Changing one preference leaves other fields intact. Resetting the last field restores inheritance. The editor offers only controls the adapter reports for that definition and filters thinking choices through the selected model's catalog.

The native default, saved preference, confirmed setting and observed child execution are separate facts. A saved override can remain pending. Service tier, history and launch capacity stay with the provider.

Codex accepts preferences for unique user roles before a thread opens. Workspace roles require a matching source path from Codex. On open or resume the adapter rechecks the source, resolves relative instruction paths and points the thread at a temporary TOML copy. Unsupported fields and ambiguous sources keep the role read-only. A named child can confirm the effective model and effort.

If Codex omits the role from a child notification, opening the agent catalog can request the linked thread's metadata without loading turns. Forge checks both thread IDs before matching a role to the model and effort observed at creation. A nickname or a requested model alone cannot confirm an override.

Harness samples role preferences when admitting a new interactive turn. Claude keeps its native definitions. A foreground Agent hook checks the selected name and applies model family and effort preferences to that invocation. Copilot merges eligible choices into the session's subagent settings and checks the returned configuration. A successful settings read does not prove which model ran.

Forge leaves Antigravity agent definition discovery and editing to the provider. The [provider boundaries](child-agents.md#provider-boundaries) describe execution separately.

## ACP instructions

Antigravity can accept base instructions through a negotiated ACP extension at open. Resumed conversations may retain an earlier system prompt, so Forge also supplies the instructions in ordinary primary prompts on resume. The same prelude covers connections without the extension. [Turn context](providers.md#turn-context) travels separately.

## Models

The provider catalog determines which models, reasoning levels, speeds and context windows are available. Harness validates explicit selections before applying them. Changing the target model clears incompatible inherited settings. Executor and background work retain a validated selection so a later launch uses the model admitted for that work.

The editor maintains provider-specific pins and a saved list of model configurations. These preferences control navigation in the picker. They cannot grant native capabilities.
