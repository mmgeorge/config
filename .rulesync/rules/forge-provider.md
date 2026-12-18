---
targets: ["claudecode", "copilotcli", "antigravity-cli"]
globs:
  - 'nvim/rust/forge/crates/forge-provider*/**/*'
  - 'nvim/rust/forge/crates/forge-harness/src/provider/**/*'
  - 'nvim/rust/forge/crates/forge-harness/src/exchange/input*.rs'
  - 'nvim/rust/forge/crates/forge-harness/src/tools/runtime.rs'
  - 'nvim/rust/forge/crates/forge-harness-service/tests/service/runtime/retry.rs'
  - 'nvim/rust/forge/crates/forge-harness-service/tests/service/**/steering.rs'
---
# Forge provider delivery

For input delivery changes, render the selected context with `PromptRequest::blocks` before the authored `TurnInput::user_input`. Report the exact handoff through `DispatchReporter`. Exercise native rejection, lost acknowledgement and steering consumption on the original invocation. With the mock provider, cover Stop before and after handoff, owner loss and explicit resend. For aside steering, verify that claiming the existing inbox row preserves its position and permits the next user steer.

For retry changes, verify the final native result and preceding lifecycle against the adapter's schema. Distinguish provider-managed retries from terminal errors. Match structured fields narrowly and exercise neighboring failures, completed side effects and unknown codes. Cover exhaustion with different messages across attempts and with a blank last message. Verify that each continuation has its own identity and that only the final failure supplies the explanation.
