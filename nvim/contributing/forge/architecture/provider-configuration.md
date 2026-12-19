# Provider configuration

Each [provider](providers.md) owns its configuration and discovers its native resources. Harness resolves saved overrides before opening a conversation. The adapter applies those choices to the native session and reports what it can observe.

## Settings

Global defaults and workspace preferences live in `settings.db`. The versioned history database holds session overrides and the configuration applied to each session. Changing defaults affects future sessions. Resuming a session restores its own selection, and a fork inherits an independent copy of the overrides.

For a new conversation, a confirmed workspace choice wins when its revision equals or exceeds the global provider revision. A later global edit takes precedence until the workspace confirms another choice. An unconfirmed workspace record cannot override global defaults.

Configuration changes can span both databases. Writers lock history first to avoid deadlock. The session records pending settings work alongside the applied configuration. Recovery can finish that work after interruption because operation receipts distinguish a retry from a new write. Revision checks protect whole-layer replacements from stale edits.

Some native features are fixed at host startup. The editor distinguishes their saved values from the running host's snapshot so a restart requirement remains visible.

## Workspace instructions

Providers differ in how they discover instructions. Copilot resolves additional instruction directories from the workspace configuration and applies saved exclusions before publishing a binding. Harness remembers paths because native source IDs can change between sessions. Copilot decides when a path-specific rule applies.

## Resources

The editor lists provider-reported skills, MCP servers, instructions and agent definitions. The Codex adapter discovers custom agents from TOML files because the app server lacks a role catalog. It leaves enablement unknown. Harness queries the current binding when one exists. A workspace query can return a different catalog or lack discovery support. An unavailable catalog is distinct from a successful empty reply.

Saved overrides and explicit imports describe what Harness requests at launch. They supply no evidence that a provider accepted a resource. A provider can report a configured MCP server without reporting readiness or tool details. Harness keeps that configuration separate from observations about the running server. Explicitly imported skill bundles remain available for [permission checks](permissions.md).

For interactive sessions, Harness sends explicit skill and MCP choices keyed by provider and resource name. An empty set of overrides leaves native defaults in effect, so a newly installed resource can appear without a Forge configuration change. Tool-free background work retains its separate isolation policy.

Codex applies thread configuration. Copilot supplies exclusions at startup and verifies explicit settings through session calls. Claude uses process settings because its live MCP toggle can write project preferences. Antigravity applies choices in a private CLI profile when the conversation opens. Enablement and readiness are separate observations. A configured MCP server can still be connecting or require authentication, and Antigravity does not report live readiness.

Native open and resource edits share an admission boundary. A pending open retains its selection until the outcome is known. If a provider cannot change resources on a live binding, the picker can update defaults for a later open while showing the current binding's effective selection.

## ACP instructions

Antigravity can accept base instructions through a negotiated ACP extension at open. Resumed conversations may retain an earlier system prompt, so Forge also supplies the instructions in ordinary primary prompts on resume. The same prelude covers connections without the extension. [Turn context](providers.md#turn-context) travels separately.

## Models

The provider catalog determines which models, reasoning levels, speeds and context windows are available. Harness validates explicit selections before applying them. Changing the target model clears incompatible inherited settings. Executor and background work retain a validated selection so a later launch uses the model admitted for that work.

The editor maintains provider-specific pins and a saved list of model configurations. These preferences control navigation in the picker. They cannot grant native capabilities.
