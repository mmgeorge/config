---
targets: ["claudecode", "copilotcli", "antigravity-cli"]
globs:
  - 'nvim/rust/forge/crates/forge-permissions/**/*'
  - 'nvim/rust/forge/crates/forge-shell/**/*'
---
# Command permissions

For a new command adapter, test equivalent invocations, restrictive rules, changes in execution context and malformed options. Verify that approval and diagnostics retain the original source. Confirm that unresolved execution cannot inherit permission from a recognized prefix.
