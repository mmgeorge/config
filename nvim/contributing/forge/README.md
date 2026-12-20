# Contributing to Forge

Forge runs a Neovim plugin and a Rust host. The plugin manages buffers and interaction. The host owns repository operations, analysis and long-running sessions. The [architecture overview](architecture/README.md) follows a request across that boundary and links to the subsystems.

## Development

[Building and testing](building-and-testing.md) covers the development executable, Rust tests and profiling. [Editor tests](editor-tests.md) explains how Neovim fixtures isolate editor behavior. [Debugging](debugging.md) describes the logs available when the two sides disagree.

[Verification by area](verification-by-area.md) maps features to test suites. The [diff cases](diff-units.md) and [text correction results](text-verification.md) describe what those fixtures measure.

## Interfaces

### Buffer-local commands

Declare Forge keys in [command_specs.lua](../../lua/forge/shared/command_specs.lua).
Use `defaults` for configurable commands and `controls` for fixed dialog and
editor keys. A command spec gives the action its modes, short label and full
description. Use its `keymap` field to reuse another group's defaults and
`views` to restrict a shared document action to specific views.

Register the handler in the view. [Keymaps](../../lua/forge/shared/keymaps.lua)
resolves overrides and installs the available commands on that buffer. Use
`false` to disable a configurable command. Include a description when a
transient control needs a direct mapping. The [global Keyhelp window](../../docs/forge/commands.md#keyboard-help)
reads the live mappings, so adding a command requires no separate help entry.

### Host interfaces

The [API reference](api/README.md) describes host requests and responses. [Provider input delivery](provider-submissions.md) and [retry behavior](provider-retries.md) explain how Forge handles interruptions and failed requests. [Project check adapters](extending-project-checks.md) covers process results and diagnostics.

For editor behavior, see [Forge commands](../../docs/forge/commands.md), [project checks](../../docs/forge/checks.md) and [language server tools](../../docs/forge/lsp-tools.md).
