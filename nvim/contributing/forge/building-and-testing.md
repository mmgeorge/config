# Building and testing Forge

Neovim launches the development executable. Type checking and Rust tests cannot establish that the intended host build is in place. Inside Harness, use configured checks. Outside Harness, run the commands below from the repository root with Nushell and the pinned Rust toolchain.

## Build

Use targeted checks while implementing changes. Build Forge only after the final
edits, immediately before manual verification, final tests that need the Forge
executable, or handing the finished change back to the user. Reuse that build for
all final checks.

Run `rust-build` inside Harness, or build the development executable with Cargo. The output is `nvim/rust/forge/target/debug/forge` (`forge.exe` on Windows).

Inspect `check_definition_list` before selecting a Rust check. With the
[Cargo builtins](../../docs/forge/checks.md#rust-builtins), use `rust-check`
or `rust-lint` with a package selector for focused feedback. Neither
refreshes the executable. For compiler failures, start with the locations
in `check_result` and request structured details for related notes and edits.
Use `rust-lint` with `fix` to apply Clippy suggestions, then run its
`check` operation to inspect remaining diagnostics. Keep the Nextest definition
when switching adapters. Publish the binary build definition last
after the running host advertises the new builtins.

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

## Profiling diffs

Outside Harness, run the examples from the repository root. Inside Harness, use only configured checks. When no profiling check exists, report which distributions remain unmeasured.

```nu
cd nvim/rust/forge
cargo run --locked --release -p forge-diff --example measure_raw -- --fixture single_change --samples 25
cargo run --locked --release -p forge-diff-view --example measure_projection -- --fixture changed_value --samples 25
```

Omit `--fixture` for generated inputs and all committed source pairs. Both `--fixture` and `--path` select by substring. The comparison paths are `cold`, `disabled`, `parser_warm`, `warm`, `transient`, `update`, `refresh`, `reverse`, `join` and `lines`. Compare cold and disabled timings for collector overhead. The join path races two callers. Confirm actual sharing from the joined outcome. The move scenario explicitly enables snapshot matching in the comparison driver.

Projection paths combine `cold` or `warm` with `_page` or `_one`. Both start from a completed comparison. Warm runs redraw an already delivered first page. The driver times remaining demand, rendering, block serialization and filtering separately. Only rows with an available replacement produce split and restore samples.

Each JSON line records settings, a measurement or a summary. Keep the same Cargo profile, platform, fixture, worker count and sample count for both revisions. Measure process startup externally on the built executable. Service setup excludes process startup and process-wide query caches can survive across samples. Each summary aggregates elapsed nanoseconds per sample by phase and outcome, then reports the median, p95 and maximum across samples containing that phase. Overlapping worker intervals can exceed wall time. Use `driver.compare` for wall time and `driver.retained` for cache bytes. A missing phase has no measured value.

## Tests

Put Rust behavior tests under the owning crate's `tests/` directory. Exercise
the public operation and check an outcome a caller depends on. Extend an
existing suite when it already sets up that operation. Group related modules
under `tests/<suite>/main.rs` so they share a test binary.

Delete low-value cases such as trivial field checks, pass-throughs or assertions
that repeat setup. They need no integration replacement. Keep a unit test only
for a nontrivial private invariant, such as parent links after a tree splice or
a binary decoder consuming an incomplete frame. Explain the failure and why
a public integration test with controlled collaborators cannot detect it. Avoid exposing internals just to move
a test. When replacing several cases with one scenario, preserve the distinct
failure paths and check that the scenario would fail for each regression.

Put native protocol scenarios in the adapter's own `tests/` directory. Drive
the real adapter through its [transport boundary](architecture/providers.md#transport-ownership)
and send native frames from a local peer. Check both the outgoing requests
and the normalized events that reach Harness.

For resource tests, use `forge_harness::Harness::in_memory()` in the owning
crate's integration suite. A resource session evaluates rules and selected
bundles without opening a provider or writing workspace files. Use the service
for native callbacks and execution lifecycle. Assert persisted behavior through
typed `SqliteStore` methods. See the [resource API](architecture/harness.md#embedded-resources).

For host behavior, import `forge_test::prelude::*` and open a session with
`let mut test = Test::new().await?`. Queue the mock provider's next reply with
`test.provider().respond("Done").await?`. For a turn that invokes a tool, use
`test.provider().turn([step::run_check("first"), step::response("Started")]).await?`.
Use `let exchange = test.chat("Review").await?` to submit and wait for that input's
saved exchange. Use `test.submit` and `test.settled` separately when the case needs
to observe or interrupt an active turn. For provider handoffs, register a named
peer with `providers.record_turns("claude", "alternate-model")?` before opening
the session, then inspect the peer's received requests after `test.fork_to("claude")`
and the child prompt. To check that a follow-up stays
editable across a continuation, call `let input = test.queue("Follow up").await?`
and then `test.withdraw(input).await?` after the continuation. Withdrawal uses the
original message revision. Use `test.client` for raw service requests.
For recording comparisons, diagnostic capture or a seeded Git repository alone,
depend on `forge-test-support`. It leaves Harness out of lightweight tests.
Use `send` and `response` to separate dispatch from reply collection. The client
preserves interleaved frames for `frame` or `wait_for_frame`. Use
`forge_test::provider::held_provider` to obtain a started turn, issue
callbacks through its request and send activity through its scoped writer.
Wait for the relevant editor event or saved record before releasing the next
operation. Sending an event alone does not establish that Harness applied it.

To hold or cancel an explicit command check, use `Test::new().checks(["first"]).await?`.
Use `test.checks.started("first").await?` to select the admitted command by name and send its exit code through `exit`. Leave admission, cancellation, collection
and delivery to the real supervisor. Never run a configured command in a test.

Run `lua-test` during editor development. The suite runs without a host build.
For a smoke run, finish `rust-build` and run `lua-host-test`. This check
exercises one Neovim-to-host interaction per selectable provider using
scripted offline peers. See [Editor tests](editor-tests.md#run-a-provider-smoke-test).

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

The shared Nextest setup script sets `RUST_MIN_STACK` to 16 MiB for test
processes. This gives unoptimized service futures room on Rust test threads
without changing the development profile or the host worker configuration.

Use `rust-test` for Rust tests and [Editor tests](editor-tests.md) for Lua selection and fixtures. See [Verification by area](verification-by-area.md) for targeted coverage and [Check adapter integration](extending-project-checks.md#check-adapter-process-integration) for runner and process tests.

Run `lua-language-check` with a standalone Lua language server and a scratch directory outside the checkout. The runner loads Neovim's installed API definitions, sibling Lua modules, and available plugin definitions into the check configuration in that directory. It checks both Forge's source and fixtures.
