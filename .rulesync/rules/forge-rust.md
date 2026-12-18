---
targets: ["claudecode", "copilotcli", "antigravity-cli"]
globs:
  - 'nvim/rust/forge/**/*.rs'
  - 'nvim/rust/forge/**/Cargo.toml'
---
# Forge Rust

Use package selectors for `rust-check` and `rust-lint` where available. After permitted lint fixes, check remaining diagnostics. Use `rust-test` for Nextest. Use `rust-build-release` for requested release builds.

- **No test hooks in production types:** Never add `#[cfg(test)]` fields, methods, enum variants, or branches to production types to steer tests, such as forced expiry, scripted runners, injected failures, held barriers, instrumentation counters, or replaced capacities. Each one gives the test build a code path production never runs, so a test exercising it proves nothing about the shipped behavior. Any such hook requires the user's specific approval before it is added, and asking is the right move when a high-value behavior has no other way in. Inline `#[cfg(test)]` test modules and test-only fixture constructors that build ordinary production state are not hooks.
