# Forge

Forge combines a Neovim client with a Rust host. The client lives in
[`lua/forge`](lua/forge), with [GitHub integration](lua/github) and
[host build and launch support](lua/rust_sidecar). The [Rust workspace](rust)
contains the host and its crates.

The [local plugin spec](../../lua/plugins/forge.lua) configures commands and
startup. Forge uses [Keyhelp](../keyhelp) for mapping labels and prefix handling.

- [Commands](docs/commands.md)
- [Building and testing](contributing/building-and-testing.md)
- [Contributing](contributing/README.md)
