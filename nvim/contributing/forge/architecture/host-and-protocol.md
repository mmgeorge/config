# Host and protocol

An editor that blocks on its host, or a host that keeps running after its editor disappears, loses work in both directions. Forge therefore runs one local Rust host per editor process, carries document and operation identity on every request, and keeps each worker's ownership until its result or cancellation settles.

The host embeds [protocol-version.txt](../../../forge/protocol-version.txt) at compile time. Lua reads the same file from the runtime root that supplied `lua/forge/protocol_contract.json`. Keep the version as a single unsigned decimal integer followed by LF. Rebuild the host and restart the editor after a version change. A version-only edit leaves the shared Rust protocol library and its generator unchanged. [Building and testing](../building-and-testing.md) covers executable selection, and [Debugging](../debugging.md) covers logs.

## Ownership split

The host keeps connection failures in `HostError`. When a request fails inside Harness, the host passes the underlying `HarnessError` to the service and broker to select the response code and any structured details. Adding a diagnostic description must preserve that decision. For example, a session lease conflict still carries the lease details, and a transcript projection failure still produces `invalid_state`.

The Rust host serves repository operations, GitHub operations, generated documents, analysis, and Harness sessions. Lua owns Neovim buffers, windows, editing callbacks, and editor effects. The [Lua client API](../api/lua-client.md) has one request-object entry point, and each request carries explicit session context. The host reader admits each request into its own tracked task before waiting on normalization or provider preparation, so a waiting request never blocks other requests or transport credit.

## Executable

The `forge` package builds a library and a thin executable. `src/main.rs` parses arguments and calls `forge::run`, and `src/lib.rs` owns the host, router, runtime, and shutdown modules. The entry point installs one Rust `tracing` subscriber; it routes diagnostics to the live Harness data-root writer rather than standard output. No freshness or fingerprint check ever triggers a build. Tokio worker threads use an 8 MiB stack so foreground provider settlement fits within the Windows host runtime.

Windows launches an immutable cached copy under `executables/<source>/<identity>/` in the sidecar cache, so Cargo can replace the build output while an editor runs. Concurrent launchers can share a cache directory once the cache verifies it exists. Each host pins its image with a read handle until exit. macOS and Linux launch the build output directly, because running processes keep the replaced file. A running host never adopts a rebuild, so verification needs a fresh host.

Each host uses the `state/vN/` directory selected by its compiled `storage::state::VERSION` and retains that version's lease while using its files. New hosts can start while older hosts retain their own leased state. Persistent settings and permissions live outside those version directories.

## Handshake and validation

The client sends `protocol_version` during initialization, and the host requires the exact current `forge::WIRE_VERSION` before feature initialization. Any other value returns `protocol_mismatch` and exits, because no alternative decoder exists. Rebuilding and restarting is the only recovery. This handshake is separate from `session.initialize`, which lazily constructs Harness.

`RuntimeMethod` enumerates Harness runtime operations. The outer router handles
initialization and live documents. It validates the method and envelope before
touching Harness state.

`forge-harness-service` normalizes the request before looking up its owner.
It preserves the command envelope across task translation and carries typed
question answers and the selected session handle through transport admission.
The provider catalog and preferences with an explicit data root can be read
before initialization. Both preference routes use the same selection check
and store.

`forge-harness` owns the controller map, admission guards and command receipts.
It combines saved session rows with live queue state and reads usage and
performance reports. The service converts these results and settings outcomes
to wire responses while Harness holds admission. A request with a command
identity always passes through the coordinator so its response observer can
record the result before publication.

Wire version 72 declares session ownership independently of the envelope's
`session_context`. The host admits `session.active.*` against an existing local
controller and carries that controller through command preparation and dispatch.
Initialization, New, and Resume can acquire a lease. Shared reads route to
storage and shared services. Session-opening initialization and explicit resume
both encode a lease conflict as `session_lease_conflict` with `data.session_id`.
An active request addressed to a missing or closing local controller returns
`session_not_active`. The live transcript ends polling that document when it
receives this error.

Wire version 71 adds `session.performance.get`. A history read worker compares
completed turns across the selected session and its subagents, the last 24 hours,
the last seven days, and the last 30 days. The host computes timing medians from
saved text and tool timestamps, and TPS medians from normally completed turns.
It groups by provider, model, reasoning effort, and the optional tier in
`turn.requested_service_tier`, which the admission writer records.
Supported provider groups add `native_timing_supported` and include `native_tps` for periods with eligible native timing samples. The editor uses these additive fields for the Health timing tabs.

Wire version 63 adds `session.active.turn.interrupt` and removes the `staging`
operation from `session.active.document`. The editor submits each composer draft via
`session.active.input.apply`. The receipt wakes document sync, which can read admitted
commands and committed inputs while the exchange owner handles earlier work.
`session.active.document` open and sync include `can_interrupt_steering: true` when
the root turn has pending steers available to interrupt. Lua uses that field
for the hint. The parameterless interrupt command checks the current turn and
its pending steers again when it runs.

The editor lets a pending paste finish before sending submit and Stop requests
in keypress order. The host records both at the same session input boundary.
Stop can interrupt a send as soon as it reaches that boundary, with the
provider's acknowledgment still outstanding. The owner publishes stopped
activity immediately. After collection and any early rewind,
`session.active.turn.cancel` returns ordered `restored_drafts` and their matching
`restored_draft_ids`, which let the editor remove the saved copies after
it merges them into the composer.

Wire version 77 extends `markdown.preview` with optional suggestion page
demand and a release operation. A continuation supplies the previous
generation in `suggestion.base` and the next extent in `suggestion.pages`.
The host consumes the previous generation once, after validating the edit
and preparing the result. A release sends only `id` and `release_generation`.
Older hosts reject these fields. Saved session records are unchanged.

Wire version 76 adds an optional `suggestion` parameter to the host-scoped
`markdown.preview` request. It carries `request` and `opening` context, which
are the prompt bodies that hold the linked source fence. The host resolves a
single `suggestion START-END` fence in the reply against that context and
returns a suggestion result beside the rendered block. Older hosts reject the
parameter under `deny_unknown_fields`, so the version changes with it. The
transcript gains the `suggestion` action kind, which the editor routes to
confirmation and a verified apply rather than to a link.

Wire version 75 adds the host-scoped `markdown.source_style` request. The editor
sends authored Markdown with an identity and a generation. The host returns the
source rows unchanged with `source_highlight`, `conceal`, and `source_overlay`
marks in source byte columns, and a failed syntax analysis is an error. The
editor draws a row's marks only while that row still holds the styled text.

Wire version 62 adds `session.prompt.history.recall`. Indexed session snapshots
advertise `prompt_recall: true`. Recall seeks one authored draft across all sessions
and reads only its text and attachment metadata. The editor omits `before` to load
the newest draft and passes the returned opaque `cursor` as `before` for the next
older draft. The host returns `entry: null` at the end. Recording a draft returns
`recorded: true` after storage commits. The legacy history backend still includes
the recall list in session snapshots and returns the list after recording.
When the editor transforms a user prompt for delivery, the submit message carries
the original `authored` draft with its own attachment spans. The indexed owner
commits both projections under the same prompt identity. Recall opens the original
draft, and delivery uses the transformed text and spans.

Wire version 61 removes the unused exchange comment write route. Plan Review
keeps its comment protocol and plan-file storage.

Wire version 60 adds the host-scoped `markdown.preview` request. The editor
sends authored Markdown, a display width profile, and the preview generation.
The host echoes the generation with the rendered block, link destinations, and
source mappings. The editor checks the preview's owner and generation before
publishing either a progress result or the final response.

The host handshake accepts an optional `math_converter` argv with an absolute
executable path. The host sends formulas on stdin and reuses each settled result
for the life of the process. For a preview that awaits conversion, a
`markdown.preview.progress` frame can carry readable formula source while the
host prepares the final response. Converter failures preserve readable source
and the host logs the failure.

Wire version 58 carries linked excerpt context as ordinary block rows with
source targets and syntax captures. It retires version 57's virtual-line field.

Wire version 59 lets a document text edit extend an existing row. An edit with
`append_column` supplies the previous row's byte length and sends only the new
text. Its first text row continues the previous row, and later rows begin on
new lines. It replaces one row in the patch's row accounting.

Status and PR review `call_diff` requests may supply a numeric `timing` operation ID. Only those requests receive best-effort `status.call_timing` document events with the operation ID, phase, language, count and elapsed microseconds. The transport consumes these events without updating document state. Successful timed pages include a `timing` object with host, adapter and revision measurements in microseconds.

Wire version 54 supports base-relative moves between Status sections and lets a client request `status_delivery_timing` at initialization.
After enqueueing an accepted or settled Status update the host can send one advisory
`status.delivery_timing` record. It contains counters and durations, not the update.
The transport consumes it without notifying document subscribers. Saturation may drop it.

Wire version 52 adds steering input identities to status blocks and allows a Stop request to prioritize selected steering after its native interrupt.

Wire version 51 adds the `input_received` event. Forge sends this receipt
through reserved output capacity after admitting the command to the owner queue.
With indexed history, Rust first commits the original prompt, its attachment
references, and its queue position in the prompt table. The live owner still
applies the command in session order. A replacement owner recovers a draft
that was still pending as paused queued input so a host exit cannot silently
lose it or submit it again.

Wire version 50 makes `session.preview` a runtime read with no session envelope.
The host projects the named session's saved timeline on a read worker and returns its display lines.

## Wire records

Rust clients bind each typed request to its wire method and successful response through `forge_protocol::RpcRequest`. The owning feature supplies the request type. Harness operations live in `forge_harness::protocol`. Keep the method registry and recovery policy in the shared contract. The router retains the request identity through validation so a rejected operation can receive its own error.

For a method with several action-specific replies, such as `session.active.document`, use `HostRequest` and select the reply type at the action call site. Read typed parameters through `Request::decode_params` or move them with `Request::take_params`. The transport keeps success payloads, error details, and event bodies private. Callers use `Response::decode_result`, `ProtocolError::details`, or the event’s `decode_payload` method. Producers pass typed bodies to the corresponding constructors. This keeps routing, event validation, and serialization in the protocol crate.

Lua uses `forge.json` for decoding. `forge.protocol` validates identities and required fields before removing null object fields. Null array entries retain their positions. Reassembled snapshots can omit null object fields during decoding because the transfer has already identified the document and revision.

`forge-protocol::message` owns `Request`, `Response`, `ProtocolError`, `SessionEvent`, and `Message`. A `Response` holds exactly one result or error, and a successful JSON null stays an explicit result. Deserialization rejects missing or duplicate IDs, unknown fields, and records that mix response and event fields.

`forge/protocol_contract.json` defines the event vocabulary, routing policy, required payload fields, and node enum spellings. Rust embeds it at compile time, and Lua loads it at runtime. Serialization rejects undeclared events and missing fields. Lua validates frames through the same contract, and unknown variants, conflicting identities, or invalid counters stop the connection. Any contract change requires a wire-version change. Provider events remain an internal typed boundary: the host resolves them to durable session/timeline records before translating them into this editor protocol. Host permission and retry events never become adapter publication authority. Wire version 46 removes the cancellation progress field from session snapshots.

`session.fork.turn.list` returns settled turn options with
their exchange IDs, turn IDs, and any boundary refusal. Historical `session.fork`
requests send both `exchange_id` and `turn_id`. A fork at the current head omits
both fields.

A saved Agents row activates an `agent_exchange` action with `session_id` and
`exchange_id`. The editor forwards them as the child `run_id` and exact
`exchange_id` in the transcript's `select_agent` operation. Exchange IDs travel
as decimal strings so the editor preserves the full integer identity. The
ordinary `agent` action selects the run by its ID.

Wire version 64 adds `session.active.plan.freshness`. It reads the working review named by `plan_id`
and `digest` and returns the stale `paths`. The `plan_stale` acceptance error carries the same
path list in its error data.

Wire version 65 adds `session.active.provider.usage.get`. The response carries the
plan, account quotas and native session consumption that the selected binding
reports. A successful null response means the binding has no usage reading.

Wire version 66 adds `session.active.provider.context.get`. A snapshot request
returns the session's window report and read evidence. A server request
carries the snapshot's binding and MCP resource revision and returns tool
names and any catalog size estimate for that server.

Wire version 67 adds the control request `session.active.stop`. The request envelope
names the target session. The response reports its ID as `stopped` and the
retired owner's `runtime_epoch` after cleanup releases the lease.

Wire version 83 adds `show_sticky_prompt` to configuration, session snapshots,
and saved transcripts. Expanded opening blocks supply their folded row as
`prompt_preview` so windows can pin it without a request while scrolling.

Wire version 82 adds local checkout revisions to `worktree_list` and the
`worktree_remove` request with confirmation for dirty checkouts.

Wire version 81 adds `worktree_copy` for optional file copies before checkout setup.

Wire version 80 adds worktree listing, creation and verification to
[`repository.status.context`](../api/repository.md#repositorystatuscontext).

Wire version 79 adds the `show_exchange_timestamps` display setting to configuration, session snapshots and saved transcript views. The opening block carries `exchange_opened_at_ms` independently of visibility so the editor can toggle timestamps without reloading history.

Wire version 78 adds `session.active.terminate` with the same session address
and response as `session.active.stop`. It forces collection of the selected
session and its managed children. Both requests bypass ordinary owner admission
so cleanup can be retried while the controller rejects new input.

Wire version 68 adds `session.usage.tokens.get`. The response groups input and
output token counts under `total`, `main`, and `subagents`. Counts are decimal
strings to preserve integer precision, and a partial measurement omits `count`
when no subtotal is known. The provider usage response is unchanged.

The usage breakdown request selects one view. Wire version 72 splits the
committed measurements from the live billing request. Unavailable billing
categories remain unavailable in the picker.

Irrecoverable transcript publication failures are classified as `invalid_state`. Lua then stops automatic retries, keeps the last applied transcript, and reports that reopening is required. Admission failures report `not_admitted`. A request naming a durable session that does not exist reports `session_not_found`; Lua treats it as terminal, stops retrying, and marks the view because a deleted session never becomes readable again. Other failures report `request_failed`. `forge_harness::broker::request_failure_code` owns this classification for both the host and broker responses.

## Error handling

The component that owns an operation classifies its failures with concrete error types. Callers use that classification to decide whether to retry, cancel, reject a request, or retain resources for later cleanup. Carry underlying errors as sources and add the operation and resource identity where they are known. Keep recovery decisions independent of message formatting.

When the operation and its cleanup both fail, retain the operation failure as the primary cause and attach the cleanup failure alongside it. When cleanup is the only failure, report it directly. Collection across several resources retains each independent failure and identifies the affected resource or phase. If a retry also fails, retain both distinct causes with their attempt context. A retry that succeeds confirms collection. Any earlier failure still relevant to the operation outcome remains available.

For example, a failed child shutdown can leave the child holding its execution slot. The diagnostic identifies whether the shutdown fence, provider shutdown, or execution collection failed and gives the underlying reason. The child releases the slot when Forge confirms collection.

At the protocol and presentation boundaries, use the typed classification for stable error codes and render the safe cause chain with the independent failures. Preserve the same diagnostic facts in live and saved history when the owning records carry them. Show both the turn failure and the finalization failure when both occurred. Redact secrets and restrict provider details according to the existing boundary policy before exposing or persisting a diagnostic.

Exercise the normal entry point with deterministic failures. Cover the operation and cleanup failing separately and together, and cover a retry that fails differently when the path retries. Verify the recovery decision and the diagnostic the caller receives. When the failure is durable, reopen the record and verify that its diagnostic still contains the relevant causes.

## Flow control

All host output passes through `forge-protocol::outbound`, which reserves storage before encoding. Ordinary frames are chunked to at most 512 KiB encoded and control records to 4 KiB. Queue admission allows 4096 frames, with 32 records reserved for control traffic and no aggregate byte ceiling. Serialization failure or a closed channel poisons the connection, and the first failure stays the diagnostic for every later sender. Saturation is not a failure: the non-waiting `send` returns `WouldBlock` and leaves the connection open, the waiting senders wait for frame capacity, and `send_progress` discards an advisory progress frame. Request tasks therefore send responses and lossless events through the waiting senders, so an editor that stops draining delays them rather than ending the host.

A nonwaiting session event offer validates the event before reserving an
ordinary frame and serializes it by reference after admission. A sequenced
offer writes the durable publication stamp into the outgoing payload while
borrowing the retained event. Saturation or an oversized frame leaves the
event available for ordinary outbox delivery, which supports multipart frames.

The indexed history backend keeps its outbound queue in the live session owner.
Queue admission assigns an owner-local sequence to each notification. A reconnect
snapshot captures that sequence behind the publication barrier. The editor applies
updates after the snapshot boundary and requests another snapshot after a gap or
owner replacement. Plan answers commit their result and retry receipt before
entering this queue. The reconnect response carries the live boundary without a
publication replay page.

Ordinary `document_changed` notifications use a per-session slot that merges
revisions and preserves the newest status metadata. The 64 ms presentation
window controls when that slot becomes ready. A document sync or an ordered
transition can make the batch ready early. The notification carries the
revision and optional status metadata, and `session.active.document` sync returns the
patch chain or a replacement snapshot. The hand-off notification retains its
position among sequenced events so the next exchange keeps its established
presentation order.

The request reader cannot wait for output, because it also reads the `host.transport.consumed` acknowledgements that let the writer drain. Failures the reader produces itself, such as undecodable requests, `busy`, and generation admission rejections, use the reserved control lane and queue in order while that lane is full; the reader admits them as capacity returns, and shutdown delivers the remainder before its terminal response. A request whose response cannot be delivered is logged and affects only that request, and a request task that panics is answered with a failure response instead of closing the connection.

`ReceiveCredit` gates the stdout writer, so at most 4096 unconsumed frames may be outstanding. The host and Lua receiver impose no aggregate byte ceiling. `forge/receive.lua` drains complete frames in FIFO batches on one scheduled callback, ends a batch after four milliseconds, continues from a timer after a batch that used its whole budget so redraw and input run between slow batches, then sends cumulative counts through `host.transport.consumed`, so credit describes completed client work rather than bytes accepted by the pipe. Regressing or mismatched counts reject the connection.

A receiver failure while the process is running, such as an undecodable frame, stops the host through `host_stop`. A failure after the process has exited, such as stdout that ends inside a frame, passes the exit result to the client, which finishes the exit directly: pending callbacks fail, subscribers receive `host_stopped`, and the next start launches a new host. Draining a process that has already exited would wait on a forced collection that cannot succeed.

Process stdin uses a dedicated reader thread, so an idle pipe cannot stall teardown. `JsonLineReader` assembles each complete request without an aggregate size cap.

## Large transfers

A session event above the 512 KiB frame limit travels as parts plus a completion record. `forge-protocol::snapshot` splits document snapshots the same way. Each document keeps one incomplete transfer, a newer transfer cancels its predecessor, and only a completely assembled snapshot reaches `apply_snapshot`.

Responses above 512 KiB use request-correlated `result.part` events and one `result.complete` event. `JsonTransfer` splits encoded output into payloads of at most 128 KiB and waits for capacity rather than poisoning the connection. Parts never reach subscribers. A serialization failure after storage completes returns `result_encoding_failed` with `operation_completed: true`, because nothing was rolled back. No transfer has an aggregate size cap.

## Request tasks and shutdown

Each connection admits at most 64 request tasks. Ordinary requests can occupy 63, leaving one slot for cancellation, restart, approval resolution, or shutdown, and saturation returns a correlated `busy` response. `RequestTaskStore` rejects duplicate IDs while their tasks run.

The editor writes composer submissions and Stop in keypress order for each session. A Stop can pass unrelated requests in the editor's admission queue, while an earlier composer submission for the same session keeps its place. The host's per-session preparation order holds until each command enters durable intake, so receipt order agrees with the wire without serializing provider work behind an RPC response.

`ConnectionHost` owns the handshake, input loop, output task, receive credit, and shutdown. During explicit shutdown, the host closes admission, joins pending requests and waits for feature shutdown before enqueuing the terminal response. Draining has a two-second deadline that cancels and reports unfinished request IDs. A 500 ms cancellation deadline follows it, then a 100 ms writer deadline releases stdio.

On normal editor exit, Neovim closes the detached host's stdin without sending
`host.shutdown` or waiting for the process. Wire version 55 selects this
disconnect policy through `status_exit_log` in the handshake. On pipe loss
the host stops publishing to the editor and closes document admission. It
retains the Git reservations already owned by Status for stage, unstage and
submitted commit messages, cancels other reservations, and keeps repository workers available
until those journals settle. It appends a `status.detached.settled` receipt per
collected operation to the previous editor's startup log, then exits. A client
that does not select this policy retains bounded connection shutdown on EOF.

`HarnessService` is constructed lazily and owns session controllers and fork gates. Shutdown closes admission, signals controllers, waits for dispatches and forks, then releases every lease. Background generation shuts down concurrently under the same deadline, so a slow Background task reports its own timeout without skipping the session owners. Both executable entry points finish through `shutdown::run`, which bounds executor teardown to 100 ms. That timeout releases the thread but cannot stop native work, so feature owners must persist required outcomes before returning.

The exchange owner checks closed intake before advancing input preparation. After close, it joins preparation workers and commits evidence for work they already performed. A late catalog result or completed collection cannot start a new settings write, compaction, or prompt. Forge returns unsent input to the suspended queue and retires any prepared receipt. Work already admitted to the foreground settles through the shutdown cancellation path.

## Local text correction

The editor uses typed delimiters to identify a completed word. It changes `/` to `?` in eligible prose when an ASCII letter precedes the slash and a literal space follows it. A slash typed before an existing space is substituted at insertion. A space typed after a slash triggers a local edit before the next queued key, without waiting for the host. The editor sends the resulting prose context to the host and applies an accepted spelling correction only to the word range.

`forge-spelling` protects the union of configured terminology, SymSpell's frequency vocabulary, and the bundled expanded Harper 3.2.0 vocabulary before ranking spelling replacements. Harper's snapshot contains inflected forms exported by the upstream CLI and affects recognition only; SymSpell continues to own spelling candidates and frequency scores. Explicit contraction and capitalization rules still apply to recognized words.

For lower camel case in eligible prose, the host checks the whole name before splitting at uppercase letters. It skips sentence capitalization, contraction expansion and prose context scoring. It changes a single unknown part only when one letter edit gives a unique spelling, or removing a repeated letter gives the sole highest-frequency match. Lua receives a single replacement for the original word, so Backspace rejects the entire change.

The model validates the bundled vocabulary checksum during initialization, including profiles with custom frequency files, and includes its bytes in the dictionary revision. Profiles and editor occurrences carry that revision, so results from another vocabulary cannot apply to the current input. The snapshot is compiled into the executable, uses no runtime network or Harper process, and leaves persistent user settings and personal vocabulary untouched; see [text correction](../../../docs/forge/text-correction.md) and the [asset provenance](../../../rust/forge/crates/forge-spelling/assets/LICENSES.md).

## MCP endpoint


`forge mcp` is the stateless control-tool transport. It processes one request at a time and writes each complete response as one newline-terminated record. It creates no Harness session, launches no provider, and does not use Neovim's chunked transfer or receive credit.

## Opening a view

An opening keeps the existing buffer visible until a populated snapshot is ready, then replaces it only if the window still shows the original buffer. No loading placeholder replaces usable content.
