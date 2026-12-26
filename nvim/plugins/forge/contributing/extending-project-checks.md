# Project check adapters

A [check definition](../docs/checks.md) maps an operation and selector to a command or a built-in adapter. Command checks receive literal arguments. Built-ins additionally translate tool-specific output into typed diagnostics, progress and results. The [supervisor](architecture/project-checks.md) owns execution, cancellation and collection for both.

## Report compiler diagnostics

An adapter emits one finding per diagnostic. Secondary locations, notes and related edits stay attached to the primary finding. A failure can lack a source span, and failed test discovery can produce no test cases. The result retains rendered details separately from progress so the editor can show the current phase and package without displaying the raw event stream.

## Single-file commands

A file mapping consumes `{path}` and limits the operation to that file. The [Rust formatter](../rust/crates/forge-check-adapters/src/rust_format.rs) uses Cargo for workspace formatting and invokes rustfmt with an explicit edition and child traversal disabled for individual files. Multi-file selectors require every path to validate before execution.

A filter is a single argument whose meaning depends on the runner. Vitest can filter paths while Nextest filters test names. Overlapping selections run each case once. An unknown exact ID fails selection before any test runs.

## Check adapter process integration

The runner owns the child process, captures output and reports the exit status. A serial group protects a shared resource while unrelated groups remain available. Cargo builds, checks, Clippy and Nextest share compilation capacity.

Repeating an identical invocation replaces the previous active run. Replaying the original tool request returns its existing run ID. Cancellation can remove queued work or begin collecting a running process.

## Source map

The [check schema](../rust/crates/forge-checks/src/) defines selectors and argument substitution. [Check execution](../rust/crates/forge-harness/src/session/checks/explicit/execute.rs) runs the selected built-in from the [adapter crate](../rust/crates/forge-check-adapters/src/). [Harness checks](../rust/crates/forge-harness/src/session/checks/) own discovery, admission and publication.
