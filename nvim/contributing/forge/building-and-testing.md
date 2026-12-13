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

Put Rust behavior tests under the owning crate's `tests/` directory. Exercise
the public operation and check an outcome a caller depends on. Extend an
existing suite when it already sets up that operation. Group related modules
under `tests/<suite>/main.rs` so they share a test binary.

Keep a test beside private code when it checks an important invariant that a
caller cannot observe directly, such as parent links after a tree splice.
Explain what failure the check catches. Avoid exposing internals just to move
a test. When replacing several cases with one scenario, preserve the distinct
failure paths and check that the scenario would fail for each regression.

Put native protocol scenarios in the adapter's own `tests/` directory. Drive
the real adapter through its [transport boundary](architecture/providers.md#transport-ownership)
and send native frames from a local peer. Check both the outgoing requests
and the normalized events that reach Harness.

For host behavior, use the service client in `forge-harness-service/tests/service/`.
Use `send` and `response` to separate dispatch from reply collection. The client
preserves interleaved frames for `frame` or `wait_for_frame`. Use
`forge_provider_fixtures::held_provider` to obtain a started turn, issue
callbacks through its request and send activity through its scoped writer.
Wait for the relevant editor event or saved record before releasing the next
operation. Sending an event alone does not establish that Harness applied it.

To hold or cancel an explicit command check, supply a `CheckCommandExecutor`
as in `tests/service/checks.rs`. Leave admission, cancellation, collection
and delivery to the real supervisor. Never run a configured command in a test.

Lua tests that launch Forge require a current executable. Run `lua-host-test`
after the final build. Forge does not start the build implicitly. `lua-test`
runs without a host build and can be used during implementation.

For a known Rust case, give `rust-test` its exact case ID. The package name
identifies a library test, as in `forge-harness broker::test::provider_retry_remains_resident_and_publishes_only_its_status`.
A name filter searches every package. Outside Harness, run the equivalent
focused check from the Rust workspace.

```nu
cd nvim/rust/forge
cargo nextest run --cargo-profile dev --locked --config 'resolver.feature-unification="workspace"' -p forge-harness --lib provider_retry_remains_resident_and_publishes_only_its_status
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
