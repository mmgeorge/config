# Provider configuration

Harness resolves settings and resource selections before a [provider](providers.md) opens a conversation. The adapter translates that selection into native configuration. A live binding records what the provider actually accepted.

## Settings

Global defaults and workspace preferences live in `settings.db`. The versioned history database holds session overrides and the configuration applied to each session. Changing defaults affects future sessions. Resuming a session restores its own selection, and a fork inherits an independent copy of the overrides.

For a new conversation, a confirmed workspace choice wins when its revision equals or exceeds the global provider revision. A later global edit takes precedence until the workspace confirms another choice. An unconfirmed workspace record cannot override global defaults.

Configuration changes can span both databases. Writers lock history first to avoid deadlock. The session records pending settings work alongside the applied configuration. Recovery can finish that work after interruption because operation receipts distinguish a retry from a new write. Revision checks protect whole-layer replacements from stale edits.

Some native features are fixed at host startup. The editor distinguishes their saved values from the running host's snapshot so a restart requirement remains visible.

## Workspace instructions

Providers differ in how they discover instructions. Copilot resolves additional instruction directories from the workspace configuration and applies saved exclusions before publishing a binding. Harness remembers paths because native source IDs can change between sessions. Copilot decides when a path-specific rule applies.

## Resources

Forge combines global and workspace Rulesync resources with reviewed provider imports. The catalog retains references to credential sources. Adapters resolve launch values into isolated profiles and receive only the selected skills and servers. [Permissions](permissions.md) govern access to skill bundles and tool execution.

Native open and resource edits share an admission boundary. A pending open retains its selection until the outcome is known. If a provider cannot change resources on a live binding, the picker can update defaults for a later open while showing the current binding's effective selection.

## ACP instructions

Antigravity can accept base instructions through a negotiated ACP extension at open. Resumed conversations may retain an earlier system prompt, so Forge also supplies the instructions in ordinary primary prompts on resume. The same prelude covers connections without the extension. [Turn context](providers.md#turn-context) travels separately.

## Models

The provider catalog determines which models, reasoning levels, speeds and context windows are available. Harness validates explicit selections before applying them. Changing the target model clears incompatible inherited settings. Executor and background work retain a validated selection so a later launch uses the model admitted for that work.

The editor maintains provider-specific pins and a saved list of model configurations. These preferences control navigation in the picker. They cannot grant native capabilities.
