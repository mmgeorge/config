# Debugging Forge

Choose the log closest to the symptom. A host response, a buffer update and a terminal redraw happen at different times.

| Symptom | Starting point |
| --- | --- |
| A request failed or returned unexpected data | [Protocol trace](#protocol-trace) |
| A view opened slowly or a Status action stalled | [Startup log](#startup-log) |
| Scrolling or applying a patch blocked Neovim | [Performance logs](#performance-logs) |
| A response appeared in bursts | [Streaming cadence](#streaming-cadence) |
| Neovim closed unexpectedly | [Session log](#session-log) |

## Protocol trace

With a Harness session open, use `/log open` or `:ForgeHarnessLog` to inspect the current session's read-only log. Info records lifecycle events and errors. For a detailed reproduction, note the current level, run `/log trace`, repeat the action and restore the prior level. The setting persists. `/log clear` removes the current session's log and rotated segments. Inspect diagnostic text before sharing it.

The host writes `harness-trace.jsonl` for aggregate activity and `logs/<session-id>.jsonl` for individual sessions. Match the event, session ID and request or exchange identity. Timestamps can arrive out of order. Logging is best effort. A loss warning means records are missing, and `trace.loss` includes omissions from writer contention.

For “reviewed working file changed or is unavailable,” search the aggregate log for `status.review.worktree_rejected`. The record names the first failing path. `missing_object_id` means the comparison lacked an object ID. `worktree_stamp_mismatch` includes the captured and observed file metadata.

## Startup log

`:ForgeStartupLog` opens the current process's `startup-<pid>.jsonl` under `stdpath("cache")/rust-sidecar/forge/`. `:ForgeStartupLog harness` opens `harness-startup-<pid>.jsonl` for layout, session creation, snapshot application and first redraw. The writers rotate at 2 MiB and keep the previous segment as `.1`. Trace adds per-request events for dispatch, receipt and decoding.

For Status, compare the relevant boundaries for one operation.

| Operation | Events to compare |
| --- | --- |
| Open Status | `status.native.timing` and `status.first_redraw`. Deferred count pages appear as `status.line_counts` in the diff performance log. |
| Expand a file | The `demand` request, `status.file.applied` and `status.body.first_redraw` |
| Stage, unstage or discard | `status.action.response`, `status.inventory.applied` and `status.action.redraw`. A response may only acknowledge admission. |
| Deliver an update | With `diff_logging` enabled, match `status.delivery.host`, `status.delivery.received` and `status.delivery.apply` by document, operation, phase and revision. |

For a bulk write, follow the operation ID into `diff-perf.log`. The `git.write.native.*` records name the phase being entered. `phase_ms` measures time since the preceding boundary. Separate queue delay, validation, Git execution and the subsequent repository read. Host and editor durations use different monotonic clocks. Compare their durations independently and avoid adding overlapping phases.

## Performance logs

Neovim writes `harness-perf.log` and `diff-perf.log` under `stdpath("cache")/forge/`. Each rotates at 100 MiB and keeps ten previous segments. The `diff_logging` option controls diff tracing independently of the Harness log level.

At Info, the editor samples slow renders and buffer patches from 100 ms, event-loop delays from 250 ms, and queue failures. Repeated events can be suppressed and busy queues can drop records. Trace adds detailed timings and increases logging overhead.

- For slow session previews, compare `session.preview.response` with `session.preview.shown` to separate the round trip from rendering and window placement.
- For a slow plan review, `plan.review.open_ready` separates request time, draft recovery, rendering and command setup. Compare reopens with similar row counts and the same `retained_buffer` value.
- For queue edits, correlate `ui.queue.rejected` or `ui.queue.recovered` with `ui.loop_lag` and `ui.buffer.patch`. A slow patch alone cannot identify the blocking callback or a database lock owner.

The [exchange profiler](../../rust/forge/crates/forge-harness/examples/exchange_profile.rs) accepts a current history database path and an exchange ID. It measures history loading, serialization and timeline updates independently of the editor.

## Streaming cadence

Capture one long response at Trace. Compare gaps in incoming updates with the durations of `ui.buffer.patch` and `ui.render`. If updates arrive regularly but redraws stall, inspect editor work and event-loop lag. If updates already arrive in bursts, compare host and provider activity before attributing the delay. A gap between redraws alone cannot distinguish provider buffering from host batching.

## Session log

Each Neovim process writes a separate file under `stdpath("log")/sessions`. Print its path with `:lua print(require("session_log").path())`. Preserve the file and its previous `.1` segment after a failure.

The log records Normal-mode input, mappings, command names, errors, heartbeats and exit events. Check the final records for `QuitPre`, `ExitPre`, `VimLeavePre` and `VimLeave`. An incomplete sequence can indicate an abrupt stop. Compare the shell exit status and operating system crash reports to distinguish a native fault from forced termination.
