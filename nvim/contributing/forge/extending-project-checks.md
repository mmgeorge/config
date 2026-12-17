# Extending project checks

Use the [project checks reference](../../docs/forge/checks.md) to choose one
command category and its selectors, or choose a Cargo, Nextest or Vitest builtin. For
command checks, the check runner owns the child process, log, exit status, and
cancellation. No stdin or JSONL adapter protocol is required.

Set `serial_group` on definitions that share an exclusive resource. The
Rust builds, checks, Clippy and nextest already use `cargo` for compilation.
Leave formatting ungrouped unless a project requires an exclusive resource.
Use the runtime `NEXTEST_BIN_EXE_<name>` path in tests that launch binaries
so the executable comes from the same archive as the test.
Verify that a duplicate invocation replaces its predecessor and that a
retry of the original tool call replays the original run ID.
Verify that a second request waits and an unrelated verifier can still start.
Exercise cancellation both before launch and during process collection.

### Report compiler diagnostics

Decode tool output in the adapter. Send each finding through the category
sink, including when the tool returns an array. Attach secondary locations
and notes to the primary diagnostic and group edits that must apply together.
Keep rendered text for detailed inspection. Supply the phase and package as
progress so the editor can hide raw JSON.

Replay recorded output through the decoder. Verify that the initial failure
and the reopened detail page agree on the code and location. Check a cached
build, a failure without a source span and a failed discovery with no cases.
See the [Rust checks acceptance criteria](rust-checks.md#rollout-and-acceptance).

### Single-file commands

A file mapping must consume `{path}` and must not run or modify the rest of the
project. The `rust-format` builtin uses `cargo fmt --all` for the workspace
and repeated `--package` flags for selected members. File scope and
package-scoped fixes use nightly `rustfmt --skip-children` with an explicit edition.
Advertise `paths` only when every path can be validated before execution.
The Vitest and rustfmt builtins support this form. Verify that a missing
path fails the whole request. For test names, verify that overlapping
`filters` run each case once and that unmatched terms prevent execution.
Verify both scopes separately. Put a second unformatted file beside the
selected file and ensure that a scoped `fix` leaves it unchanged.

### Check adapter process integration

After building the host, run `nu --no-config-file nvim/rust/forge/tests/explicit-checks.nu`.
This fixture starts a mock-provider session in a temporary workspace. It checks
legacy-format errors, replacement without a restart, inspection, refusal of
unsupported selectors, single-file mutation, and passing and failing exact
nextest selections. It also checks that `.forge/checks.json` takes precedence
over an unchanged root `.forge.json`. It does not use a running editor or a
live provider.

When adding a test filter mapping, describe the runner's matching semantics in
`description` and bind `{filter}` as one argv element. For example, a Vitest
path filter and a nextest test-name filter accept the same input shape but
search different things. Verify a hit and a miss without widening either run.

To exercise the Vitest builtin with a real runner, use a pnpm package with
Vitest 5 already installed. Configure the package as the check directory and
run a single spec from the repository root using a `file` selector. Include
two specs, with a slow test followed by a failure in the selected file. Verify
that a fixed total appears while the first test is running, the other file does not
run, and the final case report records the failure. Run a file outside the
configured suite to check that no match fails rather than falling back to
the whole suite. Select two case IDs from different files in one request.
Verify only those tests execute, and that adding an unknown ID fails before
any test runs. Every builtin test adapter must implement this exact selection.

## Source map

Paths start in each crate's `src/` directory under `nvim/rust/forge/crates/`.

| Boundary | Crate | Source |
| --- | --- | --- |
| Check schema, definitions and options | `forge-checks` | `spec.rs`, `config.rs`, `explicit.rs`, `adapter.rs`, `targets.rs` |
| Typed values and literal argv substitution | `forge-checks` | `inputs.rs`, `invocation.rs` |
| Triggers, selection and preview rules | `forge-checks` | `applicability.rs`, `selection.rs`, `preview.rs` |
| Adapter contracts and catalog | `forge-check-adapters` | `contract.rs`, `interface.rs`, `catalog.rs`, `events/` |
| Process collection and inactivity tracking | `forge-check-adapters` | `process.rs`, `watchdog.rs` |
| Live byte capture and check tool request types | `forge-checks` | `output.rs`, `request.rs` |
| Discovery ownership and snapshot validation | `forge-harness` | `checks/discovery.rs`, `checks/owner.rs`, `checks/effective.rs` |
| Admission, execution, and retained category results | `forge-harness` | `checks/supervisor.rs`, `checks/explicit/execute.rs` |
| Automatic repair, history and UI delivery | `forge-harness` | `checks/automatic.rs`, `checks/publication.rs` |
| Catalog and plan inputs | `forge-harness` | `checks/tools.rs`, `checks/preview.rs` |

Refresh nextest recordings with `nu .forge/checks/record-nextest.nu` and review
the fixtures under `forge-check-adapters/src/rust_nextest/fixtures/`. The
`vitest_progress` test loads the bundled reporter from the same crate.
