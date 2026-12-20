# Forge keeps showing checks as running after disk exhaustion and repeated cancellation

## Context

Forge Harness on Windows ran saved Rust and Lua checks through PowerShell 7. The Rust check used Cargo Nextest. The build output and Forge history shared a volume that ran out of space. Forge used state directory version `v117`. The running Forge build version is unknown.

## Reproduction

The following steps reconstruct one incident. They have not been independently verified.

1. In a disposable Windows environment, put a sample project's build output and Forge history on the same quota-limited test volume.
2. Start a Rust test check that requires compilation and a Lua test check that can finish while compilation runs.
3. Simulate a full volume during compilation and check result collection.
4. Restore free space, request cancellation of both original runs, then retry the checks.
5. After the retries finish, compare `check_list` and `check_status` for the original runs with the active processes. Request cancellation again and recheck their states.

## Observed behavior

The Rust compiler reported a full disk. A separate Lua retry exited successfully but Forge reported an error saving its check history. After space was restored, both replacement checks passed. The original runs still appeared active more than ten minutes after starting, even after Forge acknowledged two cancellation requests for each.

The Rust run remained in the build phase. The Lua run showed one of one commands completed with exit code zero. A Windows process snapshot showed no active Nextest, Rust compiler, linker, or project test process for those runs.

The following redacted excerpts are in observation order. The Lua history error belongs to a separate retry. The cancellation and status lines show the second attempt.

```text
check_detail <rust-original>  rustc-LLVM ERROR: IO failure on output stream: no space on device
check_status <lua-retry>      execution_error  Check history could not be saved: There is not enough space on the disk. (os error 112)
check_cancel <lua-original>   cancellation_requested=true
check_cancel <rust-original>  cancellation_requested=true
check_status <rust-original>  state=running completed=0 total=1 phase=build
check_status <lua-original>   state=running completed=1 total=1 exit_code=0
```

During subsequent inspection, `harness_session_log` returned `execution_error` with `Harness trace writer failed: append session trace <trace-path>: There is not enough space on the disk. (os error 112)`. The exchange activity was readable, but the underlying trace events could not be retrieved.

**Suspected cause, unverified.** A failed history or trace write may prevent Forge from finalizing a completed run in memory. The available evidence does not establish which operation left the original runs active.

## Expected behavior

Once the process exits or cancellation completes, Forge should remove the run from the active list and expose a terminal status. If saving history fails, Forge should report that error and retain the known process outcome in memory. Later status and cancellation requests should reflect the actual process state, even if the trace writer remains unavailable.