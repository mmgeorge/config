---
targets: ["claudecode", "copilotcli", "antigravity-cli"]
globs:
  - 'nvim/rust/forge/crates/forge-checks/**/*'
  - 'nvim/rust/forge/crates/forge-check-adapters/**/*'
  - 'nvim/rust/forge/crates/forge-harness/src/checks/**/*'
  - 'nvim/rust/forge/crates/forge-harness/tests/**/checks.rs'
  - 'nvim/rust/forge/crates/forge-harness-service/tests/service/**/*checks.rs'
  - 'nvim/rust/forge/tests/explicit-checks.nu'
---
# Forge check adapter coverage

Keep the Nextest definition when switching adapters and publish the binary build definition only after the host supports the new builtins.

For supervisor changes, distinguish duplicate invocation replacement from replay of a tool request. Verify waiting within a serial group, unrelated work progressing and cancellation before launch and during collection. Use the runtime `NEXTEST_BIN_EXE_<name>` path when testing an archived executable.

For compiler diagnostics, replay recorded output and compare initial and reopened codes and locations. Include cached builds, spanless failures and failed discovery with no cases. Review Nextest recordings under `forge-check-adapters/src/rust_nextest/fixtures/` when the adapter changes.

For file fixes, leave an unformatted neighbor untouched. Exercise overlapping filters, a miss and a batch containing an invalid path or unknown case. For built-in test adapters, verify exact case selection across files. For Vitest, verify the total remains fixed through a later failure and an out-of-suite file cannot widen the run.
