# Debugging Forge

Forge records evidence ahead of time, because a failed session or a vanished editor leaves nothing to inspect afterward. This guide covers diagnostic and performance logs, their contents, and their retention boundaries.

| Question | Log |
| --- | --- |
| What did the host and provider exchange? | [Protocol trace](#protocol-trace) |
| Why was startup slow? | [Startup log](#startup-log) |
| Which operation blocked the UI or host? | [Performance logs](#performance-logs) |
| Why did the editor close? | [Session log](#session-log) |

## Protocol trace

The host installs `forge_trace::install` once. `forge_trace::TraceStore` shares a diagnostic writer for each canonical data root. When the first lease opens, Harness reads the logging preference and acquires the state lease. The writer holds that lease until its final drain, and persists level changes in queue order through the Harness storage adapter. Reopening the same root shares the writer without rereading preferences. `/log` opens the level picker, also available through `/config` Logging. Levels are cumulative: None disables recording, Error records errors, Warn adds warnings, Info adds major IPC and provider lifecycle operations, and Trace adds verbose events and Lua Harness performance logging. New configurations default to Info.

Info records method, request and operation identities, outcome, and duration. The subscriber filters events before formatting fields. Dependency Info and Debug events require Trace, and dependency events and spans retain only allowlisted metadata. Forge adapters can publish diagnostic messages and cause chains after normalizing failures. Async correlation spans preserve session and operation identities across provider workers. Credential patterns are redacted. Inspect local diagnostic text before sharing it. Normalized provider errors control lifecycle and retry policy independently of diagnostics.

Info, Warn, and Error serialize enqueue operations through a short in-memory critical section; file I/O remains on the writer thread. Trace producers may yield under contention, and all levels remain best-effort when the existing bounded queue saturates. The log viewer's header reports `N records lost` for records the writer failed to keep, a full queue or a failed encoding, rather than treating missing diagnostics as execution failure. `TraceWriter::record` does not count a Trace record that yielded to another producer or a record from a logging period that a clear or level change ended: both are designed omissions, and counting them made an ordinary Trace session report dozens of losses. The aggregate log's `trace.loss` record still totals every cause, including `contention_count`.

The aggregate `harness-trace.jsonl` and per-session `logs/<session-id>.jsonl` files keep one logical JSON record per line, with `timestamp_ms`, `session_id`, `event`, and `payload`. Severity and diagnostic context live in the payload. Session files rotate at 100 MiB and retain ten older segments; large logical records use the existing chunk envelopes across segments. The
`harness_session_log` tool exposes only allowlisted diagnostic metadata. It scans
the captured segments in reverse write order and applies `from_ms`, `to_ms`,
`events`, and `exchange_id` before counting entries toward the page limit.
Timestamp bounds are inclusive Unix milliseconds. Records can arrive out of
timestamp order, so a narrow interval can still require scanning older segments.
An exchange filter uses the exchange's recorded time window and skips records
explicitly tagged to another exchange. Untagged records in the window can include
concurrent session work.

Start with `harness_session_exchange_list` to read the conversation in order, or
`harness_session_search` to find an exchange by prompt text. Open the matching
exchange with `harness_session_exchange` to inspect its messages and activity.
Then use the same session and exchange IDs with `harness_session_log`, for example
with `events: ["exchange.turn.waiting", "exchange.turn.wait_stalled", "exchange.turn.completion_forwarded"]`.

For Plan Review Ask cache diagnostics, query the answer session with
`events: ["review.answer.model_usage"]` at Info or Trace. Records include the
exchange, turn, report position, and provider-reported input and cached input
token counts. `cached: true` means the provider reported cached input tokens.
`false` means it reported zero, and `null` means it gave a usage report without
a cache count. A cache hit does not identify the session that warmed the
prefix. Forge records neither the prompt nor the plan alongside these counts.

`exchange.turn.waiting` records a change in the foreground wait at Trace. If
the same wait persists for 30 seconds, `exchange.turn.wait_stalled` records it
once at Info with the elapsed time. Both events include the foreground work ID
and the exchange and turn IDs when available. They report the admission or
finalization phase, native completion and collection state, running and staged
work, publication queues, and check and question waits. The reminder records
diagnostics without cancelling the turn.

Each page contains up to 1,000 complete matching entries by default. A positive
`limit` overrides that count. Log pages keep complete entries regardless of the
response byte budget. Pass the same filters and limit with `next_cursor`. The cursor
keeps the captured file extents and excludes later appends. Rotation renames the
retained files so an open cursor can finish reading its original segments. The
aggregate file starts over at its 100 MiB threshold.

`/log open` and `:ForgeHarnessLog` show the current session file in a read-only tab, which opens in Normal mode even though `/log open` is typed in an Insert-mode composer. `/log clear` empties only that file and its segments. `/log none|error|warn|info|trace` sets the level directly. The saved setting takes precedence over the Lua `log_level` default. Legacy `enabled: true` and `false` settings migrate to Trace and None respectively; malformed or unsupported settings fail explicitly without replacing the file. Plan edits carry one `operation_id` across `harness-perf.log` and the session trace, and their timing records never contain plan text.

## Startup log

`:ForgeStartupLog` opens `stdpath("cache")/rust-sidecar/forge/startup-<pid>.jsonl`, and `:ForgeStartupLog harness` opens `harness-startup-<pid>.jsonl`. They record executable selection, host spawn, request dispatch, snapshot application, and the first redraw. Entries use monotonic microsecond timestamps and exclude prompts and source content. Queue waits overlap across frames, so do not add them together. The per-request events `host.request.send`, `host.response.received`, and `host.result.decoded` are written only at the Trace logging level, because a streaming session issues several requests per rendered frame; lifecycle events are written at every level.

Both writers rotate at a 2 MiB threshold and retain the previous segment as `.1`.
`ForgeHarnessNew` also records layout, creation dispatch and response, snapshot
application, and the first redraw in the Harness startup stream. Its response
duration includes shared-service initialization when the host is cold.

At Info and Trace, the host records `session.startup.milestone` for local broker
initialization and `session.startup.phase` for model validation, controller setup,
and the response snapshot. Milestones are cumulative from broker initialization;
phase durations are independent and nested phases must not be added together.
Codex records `provider.startup.started` and `provider.startup.phase` for process
spawn, WebSocket connection, initialization, and model listing. Connection records
include `cached`, `retry_attempt`, and the measured `retry_wait_ms`; Trace adds
`provider.startup.connect_attempt` for each attempt. These records retain session,
request, and provider-operation correlation when available, without request bodies
or server endpoints. A started phase without completion identifies an interrupted
or failed boundary; existing error records retain the cause.

The general startup stream also includes host stderr excerpts. Rotation happens
between write batches and preserves complete records, so a large batch can exceed
the threshold.

For a slow `:ForgeStatus`, compare `status.first_redraw` with `status.native.timing`
and `status.semantic.applied` in `:ForgeStartupLog`. The main inventory reports
zero `line_stats_source_reads` on open. The separate `status.line_counts` events
in `diff-perf.log` measure each requested page from dispatch to editor callback
and report its file count. Setting `vim.g.forge_skip_line_stats = true` before
the host starts skips count computation for comparison runs.

After first paint, `status.sidebar.applied` measures local context and stash
publication in the startup log. The `large_inventory_cursor_and_sidebar_updates`
editor fixture records `status.fixture.large_inventory` with timings for the
15,941-file render, 50 heading lookups, and a disjoint PR and stash update.
The fixture excludes repository I/O and terminal input latency.

For slow stage, unstage, or discard, compare `status.action.response` with
`status.inventory.applied` and the physical `ui.buffer.patch` timing. A small
number of text edits can hide thousands of metadata edits. The
`discard_section_and_stage_do_not_touch_unrelated_staged_rows` fixture in
`tests/integration/views/status/status.test.lua` exercises a 15,941-file list
and checks the actual edited block IDs. Its `status.fixture.discard_section`
timings measure editor publication, not Git write or redraw latency.

For bulk stage and unstage, match `operation_id` in `diff-perf.log` with the
operation in `:ForgeStartupLog`. With diff logging enabled, Status drains the
native writer trace on acceptance and settlement. `git.write.native.*` names
the phase being entered: `phase_ms` measures the time since the preceding
boundary. In particular, `status_queued` to `execution_wait` measures time in
the Status journal, and `settling_paths` to completion includes the post-write
repository read. `git.write.timing.group_validation` and `group_execution`
sum per-group precondition checks and write execution separately. Within
execution, `bulk_git_command` times the Git processes for whole-file actions.
`git.write.native.root_pathspec` identifies a write using `-- .`. `settlement_read`
includes `initial_status`, `initial_metadata`, `verification_status`, and
`verification_metadata`. Those four metrics describe the successful attempt.
For successful root stage and unstage, the second status and metadata passes
are skipped. For subscribed inputs the response is an acknowledgement, so use
the action redraw, not the response time, for keypress-to-display latency.
`settlement_first_failed_attempt` is present when the first read was retried.
`projection` includes
`reconcile_paths`, so do not add them together. `router_serialization_us`
in the startup log's `status.action.response`
measures conversion to the router's JSON value, not encoding, transport or
Lua decoding.

For keypress-to-first-predicted-redraw latency, open `:ForgeStartupLog` with
`diff_logging` enabled before host startup. Match `document`, `operation`,
`phase` (`accepted` versus `settled`), and `revision` across these records:

- `status.delivery.host`: `message_bytes` is the encoded logical update including its newline.
  `wire_bytes` and `frames` include any multipart wrappers and completion frame.
  `subscription_wait_us` precedes `enqueue_total_us`. Within the latter, `value_us` builds the
  JSON value. A single-frame update is encoded once under `frame_encode_us` and has
  `size_probe_us: 0`. Only an oversized update records a failed bounded encoding in
  `size_probe_us`. `transfer_encode_us` prepares its transfer, `frame_encode_us` serializes the admitted frames,
  and `capacity_wait_us` waits for queue space. Enqueue completion does not mean stdout has flushed.
- `status.delivery.received`: `receive_span_us` runs from the first observed stdout chunk
  to the last complete frame in Neovim. `max_queue_us` is the longest wait for a scheduled decode.
  `json_us` and `normalize_us` separate parsing from the walk that removes JSON nulls.
  Both are included in `frame_decode_us` and, for multipart updates, `inner_decode_us`.
  `assembly_us` measures joining the parts. Receive and decode can overlap across frames.
- `status.delivery.apply`: `callback_wait_us` measures the handoff from the document subscriber,
  `generations_us` captures prior file generations, and `buffer_apply_us` measures editor
  publication. A queued diff-view batch reports one duration for the batch, keyed to its last
  revision. Use `status.action.redraw` for the end-to-end measurement.

Host and editor durations use separate monotonic clocks. Do not subtract their timestamps
or sum overlapping phases. The advisory host record can arrive after the update has painted.

For a slow file expansion, compare the `demand` request and response with
`status.file.applied` and `status.body.first_redraw` in the same startup log.
`status.file.applied` reports the number of blocks in the selected file region,
not the number of files in the inventory. A cached toggle does not request the
diff again.

## Performance logs

The repository's plugin configuration selects `log_level = "info"` and enables
`diff_logging`. Detailed Harness performance logging runs at Trace; Info retains
sparse slow-UI and queue-edit diagnostics. Diff performance logging remains
independent. The former `harness_logging` Lua boolean migrates to
Trace or None when `log_level` is absent. Lua writes
`stdpath("cache")/forge/harness-perf.log` and `diff-perf.log`; each rotates at
100 MiB and retains ten older segments.

These streams include render and patch timings, request/queue metadata, and
event-loop delay observations. Trace spans record begin/end boundaries; timed
spans record durations, with the default sample rate retaining fast spans too.
The host's `future.started` and `future.finished` trace records include elapsed
time, time spent polling, poll count, phase, and completion status when tracing is
enabled. These are operation timings, not a CPU profile or a stack trace of a stall.

The existing metadata collectors bound field counts and strings. The Lua collector
also drops records beyond its record or pending-queue budgets. Those limits mean
these performance logs are diagnostic samples, not a lossless execution history.
Info records renders and buffer patches taking at least 100 ms, event-loop delay
of at least 250 ms, and queue reservation failures, pending-removal rejections,
and missing-entry draft recovery. These editor-local records use the same
`harness-perf.log`, independently of host responsiveness; `/log open` continues
to show the host log. The loop watcher runs only while a Harness transcript is
displayed. Changing `/log` updates both detailed and sparse recording.

For a slow `/sessions` preview, enable `/log trace` and highlight a saved session.
`session.preview.response` in `harness-perf.log` measures from the picker highlight
handler through the response callback, including editor queuing and transport.
`session.preview.shown` measures through float placement and records time before
buffer application, time applying the buffer, time placing the float, and the
row count. Match the request ID and saved session ID to `session.preview.phase`
in the saved session's host log. The host phases cover read queue wait, obtaining
the history reader, loading session metadata, reading settings, projecting history,
building the snapshot, and converting it to the response value.

For a slow plan open, look for `plan.review.open_ready` in `harness-perf.log`.
Info records opens taking at least 100 ms. Trace records every completed attachment.
`elapsed_ms` runs from opening the review through installing its commands.
`retained_buffer` identifies reopens that reuse a loaded review. Compare records
for the same session and row count. `open_setup_ms` covers setup before the request,
`response_ms` measures the host round trip, and `response_setup_ms` includes draft
recovery before rendering. `render_ms` covers applying the first projection in
Neovim. Its phase timings measure delivery, snapshot validation, fold projection,
comment layout, the text diff (`text_diff_ms`), buffer writes and their synchronous
callbacks (`text_ms`), comment marks (`comment_buffer_ms`), painting, and view
restoration. `commands_ms` measures the final setup after rendering.

At Trace, the host session log breaks
preparation down into `plan.review.capture`, `plan.review.syntax`, and
`plan.review.projection` for declaration designs. Capture measures loading the saved revision and checking its identity. `plan.review.syntax` counts the analyzed sides of expanded files. Within projection, `plan.review.narrative_symbols` measures the declaration lookup used to color visible references. `plan.review.file_body` measures the host response to a file unfold.

The host reports its own scheduling delay. `src/runtime_lag.rs` asks the Tokio
runtime for a wakeup every 100 ms and logs `runtime.scheduling_lag` at Warn, at most
once per second, when a wakeup arrives 50 ms or more late. A record means a worker
thread blocked on a disk, a lock, or a long computation while other tasks waited.
The alarm is coarse: another worker can run the timer on time, so a short stall of
one worker passes unseen.

At Info, each fixed event category emits immediately, then at most once per
ten seconds per editor. The next emitted record includes the suppressed count
and maximum duration from the preceding interval; a final quiet interval has no
forced summary. Suppressed counts can span sessions; the emitted record's IDs
identify that individual occurrence. Metadata is allowlisted and strings are
bounded to 256 bytes; drafts, attachments, and raw error text are excluded.
Pending writes are bounded by 4,096 records and 1 MiB per scope, with drop counts
available as `rejected_record_count`. Detailed Trace timing replaces the sparse
render, patch, and lag records rather than duplicating them.

Queue saturation is checked before metadata collection and JSON encoding, so
discarded records do not pay that serialization cost. Trace still records every
begin/end boundary and can produce substantial traffic; use Info for routine work
and enable Trace for a bounded reproduction. Timing records identify the slow
boundary but do not identify native buffer callbacks, CPU stacks, or lock owners.

## Streaming cadence

Choppy streamed text has three possible sources: the provider delivering in bursts, the host's 16 ms delta window, or slow editor work per update. Telling them apart needs one Trace capture. Run `/log trace`, stream a long response, then restore the previous level.

The host's `provider.event.consumed` record carries `bytes`, the UTF-8 length of an output delta batch, and never its text. The `sequence` gap between consecutive delta records counts the native positions that one batch absorbed, including any interleaved non-delta events. `timestamp_ms` is wall-clock time with millisecond resolution. The following Nushell pipeline prints each batch's gap, position count, and size from the session file that `/log open` shows:

```nu
open --raw $log
| lines
| each { from json }
| where {|record| $record.event? == "provider.event.consumed" and $record.payload?.bytes? != null }
| each {|record| { time: $record.timestamp_ms, sequence: $record.payload.sequence, bytes: $record.payload.bytes } }
| window 2
| each {|pair| { gap_ms: ($pair.1.time - $pair.0.time), positions: ($pair.1.sequence - $pair.0.sequence), bytes: $pair.1.bytes } }
```

Batches that absorb many positions and arrive well over 16 ms apart point upstream. A median gap near 31 ms between dense batches means the host window rounds up to the Windows tick. Editor cost appears in `harness-perf.log` as `ui.request` gaps for the `sync` operation, `ui.buffer.patch` phase timings, and `ui.render`. A `ui.buffer.patch` time that rises over the course of one long response means that per-update cost grows with message length.

## Streaming investigation, 2026-11-12

One Trace capture of a Codex response measured the path after the editor stopped delaying displayed transcripts. The response streamed 18,467 bytes in 363 host batches over 27.4 seconds and filled 262 transcript rows. No Claude response was captured.

Codex delivers in bursts. The median gap between host batches was 77 ms (p10 21 ms, p90 126 ms), and 196 of 362 gaps were 60 ms or longer. A median batch absorbed 9 native positions and 47 bytes. A host window that merges nine positions and then waits 77 ms for the next delta is idle, not limiting, so the gaps originate before Forge: in the Codex CLI or its service.

The host window does not consistently round to the Windows tick. No gap fell below 15 ms, 28 fell between 15 and 19 ms, and 46 between 30 and 35 ms, so the 16 ms timeout often fires on time.

The editor adds little. Each `sync` round trip took a median 0.80 ms (p90 1.14 ms), a patch 0.48 ms, and `ui.render` 0.34 ms. Patch time did not grow over the response: its median was 0.54 ms in the first quarter and 0.46 ms in the last. Neither a transcript-only render path nor narrower message patches would change what a reader sees at this size.

Smoother display therefore needs an editor-side reveal that spreads each burst over the following gap, which trades some latency for continuity. These figures come from one response from one provider and do not establish how other providers or longer messages behave.

## Queue-edit investigation, 2026-11-10

The retained foreground session `8dcba1ee-f6df-49cd-b6e4-48990555e14b`
in state version 17 records a successful removal at input revision 481, followed
by a reservation for the same removed entry at revision 482 (`input_missing`).
The editor allowed reopening the entry while its removal was in flight; the
deferred reservation then ran after deletion. The queue editor now blocks that
reopening and converts a missing edit target to a normal draft, preserving text
and attachments and requiring a separate submit to send it.

The removal RPC took 5.64 seconds and the stale reservation took 10.60 seconds.
For the reservation, 7.53 seconds elapsed before owner intake, 2.21 seconds before
command execution, and 0.86 seconds during execution. Publication continued in
the interval. These timings establish latency, but do not identify a SQLite lock
owner or prove database contention.

Editor performance logging was already enabled. It recorded buffer patches of
1.53, 1.80, and 2.37 seconds, almost entirely inside the native buffer API, with
zero editable-callback time for those patches. Markdown parse time in the
surrounding 50-second window totaled approximately 75 ms. A later read-only
inspection found 1,001 undo entries in the transcript buffer; this is a lead,
not evidence that undo caused the earlier stalls. Native stack profiling remains
necessary to attribute that time. The available Samply installation could not
record because Windows Performance Toolkit/xperf was unavailable.

The `exchange_profile` example accepts the current version's history database
path and an exchange ID. It opens the database read-only and measures history
loading, serialization, and timeline updates in memory.

## Session log

An editor that vanishes leaves no error to read. The Neovim configuration therefore installs `session_log` after startup, and each process writes a timestamped JSONL file under `stdpath("log")/sessions`. Logs survive restarts, and concurrent editors write separate files. Print the current path with `:lua print(require("session_log").path())`.

The log records Normal-mode input and its effective mapping, command names without arguments, error notifications, changes to `v:errmsg`, one-second heartbeats, UI attachment events, and `QuitPre`, `ExitPre`, `VimLeavePre`, and `VimLeave`. Heartbeats include the current Harness session and its busy state when available. It does not record prompt text or Insert-mode input.

The writer rotates before a record crosses 2 MiB and retains one previous segment
as `.1`; a single oversized diagnostic remains intact. Writes stay synchronous so
exit observers do not depend on a later event-loop callback to save their evidence.
Rotation bounds each stream, not the whole directory: separate session IDs and
editor process IDs retain separate files, with no age-based directory cleanup.

Reproduce the failure in a fresh editor, and keep that process's file before starting another investigation.

An exit-event sequence shows an orderly shutdown. A file that ends without exit events shows an abrupt stop, but it cannot tell a native crash from a forced termination or a power loss. Compare it with the operating system's crash reports and the shell's exit status. The logger does not cancel exits or recover from native faults.
