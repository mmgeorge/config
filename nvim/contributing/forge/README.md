# Contributing to Forge

Forge runs a Neovim plugin and a Rust host. The plugin manages buffers and interaction. The host owns repository operations, analysis and long-running sessions. The [architecture overview](architecture/README.md) follows a request across that boundary and links to the subsystems.

## Development

[Building and testing](building-and-testing.md) covers the development executable, Rust tests and profiling. [Editor tests](editor-tests.md) explains how Neovim fixtures isolate editor behavior. [Debugging](debugging.md) describes the logs available when the two sides disagree.

[Verification by area](verification-by-area.md) maps features to test suites. The [diff cases](diff-units.md) and [text correction results](text-verification.md) describe what those fixtures measure.

## Interfaces

The [API reference](api/README.md) describes host requests and responses. [Provider input delivery](provider-submissions.md) and [retry behavior](provider-retries.md) explain how Forge handles interruptions and failed requests. [Project check adapters](extending-project-checks.md) covers process results and diagnostics.

For editor behavior, see [Forge commands](../../docs/forge/commands.md), [project checks](../../docs/forge/checks.md) and [language server tools](../../docs/forge/lsp-tools.md).
