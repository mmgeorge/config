# Building and testing Forge

Neovim launches the built Forge executable; type-checking and test runs do not update it. Inside Harness, use configured checks; outside Harness, run the commands below from the repository root with Nushell and the pinned Rust toolchain.

## Build

Use targeted checks while implementing changes. Build Forge only after the final
edits, immediately before manual verification, final tests that need the Forge
executable, or handing the finished change back to the user. Reuse that build for
all final checks.

Run `rust-build` inside Harness, or build the development executable with Cargo. The output is `nvim/rust/forge/target/debug/forge` (`forge.exe` on Windows).

```nu
cd nvim/rust/forge
cargo build --profile dev --locked --bin forge
```

`:ForgeBuild` performs the same build. Restart Neovim after rebuilding because a running host retains its executable.

The development profile optimizes `forge-status` because the interactive host
runs prediction and projection once per affected heading. Other workspace
crates keep the workspace's development settings.

For an explicit release build, use `rust-build-release` or `:ForgeBuildRelease`. Set `vim.g.forge_build_profile = "release"` before Forge loads to select `target/release`; the default is `dev`.

## Tests

Lua tests that launch Forge require a current executable. Run `lua-host-test`
after the final build. Forge does not start the build implicitly. `lua-test`
runs without a host build and can be used during implementation.

Use `rust-test` for Rust tests and [Editor tests](editor-tests.md) for Lua selection and fixtures. See [Verification by area](verification-by-area.md) for targeted coverage and [Check adapter integration](extending-project-checks.md#check-adapter-process-integration) for runner and process tests.

Run `lua-language-check` with a standalone Lua language server and a scratch directory outside the checkout. The runner loads Neovim's installed API definitions, sibling Lua modules, and available plugin definitions into the check configuration in that directory. It checks both Forge's source and fixtures.
