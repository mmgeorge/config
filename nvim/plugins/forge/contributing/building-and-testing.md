# Building and testing Forge

The examples use Nushell and the pinned Rust toolchain. Start each command block at the repository root unless it specifies another directory.

## Build

Neovim launches `nvim/plugins/forge/rust/target/debug/forge` (`forge.exe` on Windows). Type checking and Rust tests leave the host build unchanged or select a different artifact. Build the development executable before testing in Neovim.

```nu
cd nvim/plugins/forge/rust
cargo build --profile dev --locked --bin forge
```

`:ForgeBuild` performs the same build. Restart Neovim after rebuilding because a running host retains its executable.

Workspace test discovery can select a different binary artifact for the same output path. On Windows, Cargo can replace the hard link at `target/debug/forge.exe` even when nextest reports no compilation. Finish Rust discovery and tests before the final host build when possible. If a later check switches the executable, use the build command above to restore the development artifact. Cargo can reuse the compiled binary when the sources and build inputs are unchanged.

The development profile optimizes `forge-status` because the interactive host
runs prediction and projection once per affected heading. Other workspace
crates keep the workspace's development settings.

For an explicit release build, use `:ForgeBuildRelease`. Set `vim.g.forge_build_profile = "release"` before Forge loads to select `target/release`. The default is `dev`.

## Profiling diffs

Use the raw comparison example to measure matching and the projection example to measure display work.

```nu
cd nvim/plugins/forge/rust
cargo run --locked --release -p forge-diff --example measure_raw -- --fixture single_change --samples 25
cargo run --locked --release -p forge-diff-view --example measure_projection -- --fixture changed_value --samples 25
```

Omit `--fixture` for generated inputs and all committed source pairs. Both `--fixture` and `--path` select by substring. The comparison paths are `cold`, `disabled`, `parser_warm`, `warm`, `transient`, `update`, `refresh`, `reverse`, `join` and `lines`. Compare cold and disabled timings for collector overhead. The join path races two callers. Confirm actual sharing from the joined outcome. The move scenario explicitly enables snapshot matching in the comparison driver.

Projection paths combine `cold` or `warm` with `_page` or `_one`. Both start from a completed comparison. Warm runs redraw an already delivered first page. The driver times remaining demand, rendering, block serialization and filtering separately. Only rows with an available replacement produce split and restore samples.

Each JSON line records settings, a measurement or a summary. Keep the same Cargo profile, platform, fixture, worker count and sample count for both revisions. Measure process startup externally on the built executable. Service setup excludes process startup and process-wide query caches can survive across samples. Each summary aggregates elapsed nanoseconds per sample by phase and outcome, then reports the median, p95 and maximum across samples containing that phase. Overlapping worker intervals can exceed wall time. Use `driver.compare` for wall time and `driver.retained` for cache bytes. A missing phase has no measured value.

## Profiling a live exchange

The synthetic live-exchange example drives a root turn and four observed child agents through the Harness service. It reports timings for a configurable tool workload and an optional large plan comparison. Run it with the same Cargo profile, arguments and platform when comparing revisions. [Benchmark source](../rust/crates/forge-test/examples/measure_live_exchange.rs)

```nu
cd nvim/plugins/forge/rust
cargo run --locked --release -p forge-test --example measure_live_exchange -- --tools 600
```

## Test design

The test boundary depends on what could fail. A Rust integration test covers the host result. An editor test covers how Neovim applies that result. A recording shared by both suites catches changes in the protocol between them.

For example, a host test can confirm that a diff row carries the correct byte range. An editor test can replay the same row and inspect which characters Neovim strikes through. These tests can fail independently.

Choose the smallest fixture that owns the behavior under test.

- `forge-test-support` provides recordings, diagnostic capture and Git fixtures.
- An in-memory Harness evaluates resource selection and permissions without starting a provider.
- `forge-provider-fixtures` provides the provider catalog and scripted peers without depending on Harness or its service. Harness and provider catalog tests use these fixtures directly.
- `forge-test` opens a session through the Harness service with `SessionFixture::builder().open().await`. Separate submission and settlement let tests inspect a turn while it is active.

## Run tests

For a focused Rust test, select the package, target and case name. This example runs one library test in `forge-harness`.

```nu
cd nvim/plugins/forge/rust
cargo nextest run --cargo-profile dev --locked --config 'resolver.feature-unification="workspace"' -p forge-harness --lib resident_stop_settles_owned_work_without_replaying_history
```

The `forge-test` package builds the `service` test target from sources beside the Harness service. Select that target to test workflow behavior through the service entry point.

```nu
cargo nextest run --cargo-profile dev --locked -p forge-test --test service
```

The pinned nightly enables [workspace feature unification](https://doc.rust-lang.org/nightly/cargo/reference/unstable.html#feature-unification)
in `.cargo/config.toml`. The library test example requests workspace
features. Setting the resolver mode globally would also enable the default
features of vendored workspace members in the host.
Cargo still distinguishes host build dependencies, test targets and normal
libraries. Check the actual artifact paths when comparing reuse. Use
`cargo nextest run --cargo-profile dev --locked --workspace` for full coverage.

The shared Nextest setup script sets `RUST_MIN_STACK` to 16 MiB for test
processes. This gives unoptimized service futures room on Rust test threads
without changing the development profile or the host worker configuration.

See [Editor tests](editor-tests.md) for Lua selection and fixtures, [Verification by area](verification-by-area.md) for targeted coverage and [project check adapters](extending-project-checks.md) for process behavior.

Run `nu .forge/checks/cli.nu luals` from the repository root with a standalone Lua language server on `PATH`. The runner creates a scratch directory outside the checkout and loads Neovim's installed API definitions, sibling Lua modules, and available plugin definitions into the check configuration in that directory. It checks both Forge's source and fixtures.
