# Extending project checks

Use the [project checks reference](../../docs/forge/checks.md) to choose one
command category and its selectors, or use `builtin: "rust-nextest"` or
`builtin: "vitest"`. For
command checks, the check runner owns the child process, log, exit status, and
cancellation. No stdin or JSONL adapter protocol is required.

Set `serial_group` on definitions that share an exclusive resource. The
`rust-nextest` builtin already uses `cargo` unless the definition overrides it.
Verify that a second request waits and an unrelated verifier can still start.
Exercise cancellation both before launch and during process collection.

### Single-file commands

A file mapping must consume `{path}` and must not run or modify the rest of the
project. For Rust formatting, full scope uses `cargo fmt --all`. File scope
uses the pinned nightly `rustfmt --skip-children` with an explicit edition.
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

Host paths are relative to `nvim/rust/forge/crates/forge-harness/src/`.

| Boundary | Source |
| --- | --- |
| Check schema and validation | `checks/spec.rs`, `checks/config.rs` |
| Typed values and context sources | `checks/inputs.rs` |
| Triggers and selection | `checks/applicability.rs`, `checks/selection.rs` |
| Literal argv substitution | `checks/invocation.rs` |
| Adapter contracts and catalog | `checks/adapter/` |
| Discovery ownership and snapshot validation | `checks/discovery.rs`, `checks/owner.rs` |
| Admission, execution, and retained category results | `checks/supervisor.rs` |
| Automatic repair notifications | `checks/automatic.rs` |
| History and UI delivery | `checks/publication.rs` |
| Catalog and previews | `checks/tools.rs`, `checks/preview.rs` |
