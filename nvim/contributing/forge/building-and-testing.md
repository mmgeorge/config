# Building and testing Forge

Neovim launches the development executable. Type checking and Rust tests cannot establish that the intended host build is in place. Inside Harness, use configured checks. Outside Harness, run the commands below from the repository root with Nushell and the pinned Rust toolchain.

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

Workspace test discovery can select a different binary artifact for the same output path. On Windows, Cargo can replace the hard link at `target/debug/forge.exe` even when nextest reports no compilation. Finish Rust discovery and tests before the final host build when possible. If a later check switches the executable, use the build command above to restore the development artifact. Cargo can reuse the compiled binary when the sources and build inputs are unchanged.

The development profile optimizes `forge-git-status` because the interactive host
runs prediction and projection once per affected heading. Other workspace
crates keep the workspace's development settings.

For an explicit release build, use `rust-build-release` or `:ForgeBuildRelease`. Set `vim.g.forge_build_profile = "release"` before Forge loads to select `target/release`; the default is `dev`.

## Tests

Lua tests that launch Forge require a current executable. Run `lua-host-test`
after the final build. Forge does not start the build implicitly. `lua-test`
runs without a host build and can be used during implementation.

For a known Rust case, give `rust-test` its exact case ID. The package name
identifies a library test, as in `forge-harness broker::test::yolo_toggles_sandbox_in_direct_and_admitted_transitions_mock`.
A name filter searches every package. Outside Harness, run the equivalent
focused check from the Rust workspace.

```nu
cd nvim/rust/forge
cargo nextest run --cargo-profile dev --locked --config 'resolver.feature-unification="workspace"' -p forge-harness --lib yolo_toggles_sandbox_in_direct_and_admitted_transitions_mock
```

The pinned nightly enables [workspace feature unification](https://doc.rust-lang.org/nightly/cargo/reference/unstable.html#feature-unification)
in `.cargo/config.toml`. Only the focused test command requests workspace
features. Setting the resolver mode globally would also enable the default
features of vendored workspace members in the host.
Cargo still distinguishes host build dependencies, test targets and normal
libraries. Check the actual artifact paths when comparing reuse. Use
`cargo nextest run --cargo-profile dev --locked --workspace` for full coverage.

Use `rust-test` for Rust tests and [Editor tests](editor-tests.md) for Lua selection and fixtures. See [Verification by area](verification-by-area.md) for targeted coverage and [Check adapter integration](extending-project-checks.md#check-adapter-process-integration) for runner and process tests.

Run `lua-language-check` with a standalone Lua language server and a scratch directory outside the checkout. The runner loads Neovim's installed API definitions, sibling Lua modules, and available plugin definitions into the check configuration in that directory. It checks both Forge's source and fixtures.
