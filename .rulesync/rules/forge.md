---
targets: ["claudecode", "copilotcli", "antigravity-cli"]
globs:
  - 'nvim/plugins/forge/lua/forge/**/*'
  - 'nvim/lua/plugins/forge.lua'
  - 'nvim/plugins/forge/lua/rust_sidecar/**/*'
  - 'nvim/plugins/forge/rust/**/*'
  - 'nvim/plugins/forge/contributing/**/*'
  - 'nvim/plugins/forge/docs/**/*'
  - 'nvim/tools/check_forge_assets.nu'
---
# Forge

Before changing Forge, read the overview in `nvim/plugins/forge/contributing/architecture/README.md` and the relevant subsystem chapter. Trace the owning service and active editor adapter to confirm behavior.

- **Contributor documentation is for humans.** Within `nvim/contributing/`, update only `forge/architecture/` by default. Leave other contributor files untouched unless the user explicitly requests changes there. Report stale references outside that scope.
- **Keep architecture current.** When ownership, data flow, persistence, protocol, resource bounds or failure behavior changes, update the relevant overview in the same change. Use the technical-writing skill. Explain why the boundary exists and how the components interact. Verify claims against the implementation. Omit task history, prompt text, agent instructions, procedures and API minutiae. Put agent instructions in path-scoped `.rulesync/rules/` files. Update user-facing documentation in `nvim/plugins/forge/docs/` for visible behavior changes.

- **Provider behavior.** Follow `.rulesync/rules/forge-provider.md` whenever a Forge feature or fix reaches a native provider, including shared Harness changes, provider API design, adapter fixes, and Stop or interrupt handling. Cover every selectable provider in `nvim/plugins/forge/rust/crates/forge-providers/src/registry.rs` by default and tell the user about any gaps.
- **Validation:** Inside Harness, run validation exclusively through configured checks (`rust-check` and `rust-lint` with package selectors where available, `rust-test` for Nextest, `rust-build-release` only when requested). Skip unavailable checks without requesting check-edit access, and modify check definitions only when explicitly requested. Outside Harness, follow `nvim/plugins/forge/contributing/building-and-testing.md`. Finish planned initial edits before running checks unless reproducing a failure or verifying a multi-phase milestone genuinely warrants running earlier. For Forge code changes, including Lua-only changes, run `rust-build` only after the final edits, immediately before manual verification, final tests that need the executable, or handoff to the user. Reuse that build across final checks. `cargo check` and Rust tests do not update the executable Neovim launches.
- **Check selection.** Consult `check_definition_list` first. Use exact case IDs for known Rust tests and package selectors for focused checks. Start with `check_result` diagnostics and request only missing details. Report verification gaps, including unmeasured profiling results. For manual checks, record the action and observed result. Distinguish source analysis, mocks and live service evidence.
- **Forge tests:** Use the local `forge-testing` skill to choose between Rust and Lua and when writing, migrating, reviewing or diagnosing tests in either language. For inline Rust tests, follow `.rulesync/rules/forge-tests.md` too.
- **Launch the built executable:** Report a missing build. Never add compilation, freshness checks, automatic rebuilds, or fallback executables to startup.
- **Cleanup:** Delete any `nvim.log` that headless Neovim creates before finishing a task.
