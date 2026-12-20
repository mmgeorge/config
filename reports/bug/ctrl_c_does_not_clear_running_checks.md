# Ctrl+C leaves Forge checks showing as running

## Context

The user reported that Ctrl+C did not cancel checks in Forge on Windows with Neovim. The session used PowerShell 7, Cargo Nextest and a Lua test runner. Forge used state directory version `v117`. The exact Forge and Neovim versions, focused buffer, editor mode and effective Ctrl+C mapping are unknown.

The volume holding build output and Forge history had run out of space. Whether this condition is necessary to reproduce the shortcut failure is unknown.

## Reproduction

These steps are unverified. The original keypress and its timing were not captured.

1. Start a long-running check in Forge using a disposable project.
2. While Forge shows the check as running, press Ctrl+C once. Record the focused buffer and editor mode.
3. Compare the displayed state, the run's `check_status` result and the operating system's process list.
4. If normal cancellation works, repeat on a disposable quota-limited volume with a simulated disk-full error during check execution. Restore free space before pressing Ctrl+C.

## Observed behavior

**User report.** Ctrl+C did not appear to cancel the checks.

**Verified separately.** Forge acknowledged repeated explicit cancellation requests. More than ten minutes after the original checks started, Forge still showed the Rust check in its build phase and the Lua check as running with all commands complete. A process snapshot found no corresponding test runner or compiler. Replacement checks passed.

The exchange recorded the following explicit tool calls in order. These calls do not establish that Ctrl+C invoked the cancellation handler.

```text
check_cancel <lua-run>   cancellation_requested=true
check_cancel <rust-run>  cancellation_requested=true
check_status <rust-run>  state=running completed=0 total=1 phase=build
check_status <lua-run>   state=running completed=1 total=1 exit_code=0
```

During inspection, `harness_session_log` returned `execution_error` with `Harness trace writer failed: append session trace <trace-path>: There is not enough space on the disk. (os error 112)`. No keypress trace was available.

**Suspected cause, unverified.** Forge may have retained stale run states after the disk error. The evidence does not establish whether the editor received Ctrl+C, whether it forwarded cancellation, or whether the processes had already exited when the user pressed it.

## Expected behavior

When Ctrl+C is available to cancel a check, Forge should forward the request and show when cancellation finishes. If the process has already exited, Forge should show its terminal outcome and remove it from the running list. If Forge cannot cancel the check or save its result, it should explain the failure.