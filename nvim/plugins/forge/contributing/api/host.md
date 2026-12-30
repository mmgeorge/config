# Host methods

These methods configure or maintain the host and its shared services. The shared contract supplies their transport policy.

All calls inherit the [request lifecycle and failure contract](lua-client.md#requestspec-callback-progress). Method failures do not select another session or close an otherwise valid connection.

## `host.initialize`

Negotiate the client/host protocol and initialize host-owned storage paths.

- **Context:** Host connection.
- **Input:** `protocol_version` and optional host settings.
- **Result and effects:** Returns the negotiated version and provider registry.
- **Boundary:** A version mismatch prevents feature dispatch.
- **Inspected source:** [Handshake](../../rust/crates/forge-host/src/handshake.rs) and [host setup](../../rust/crates/forge-host/src/host.rs).

**Transport:** Session ID forbidden. Readiness: `host`. Admission: `control`.

**Parameter schema:** [HostInitialize](native-schemas.md#hostinitialize).

The first frame on a new connection must be this request. The decoder rejects unknown parameter fields.

| Field | Type and default | Meaning |
| --- | --- | --- |
| `protocol_version` | Required unsigned 32-bit integer | Must equal the [wire version](../../forge/protocol-version.txt) embedded when the host was built. |
| `history_data_root` | Optional absolute path | History root used by [`history.prune`](#historyprune). |
| `recovery_directory` | Optional absolute path | Directory for GitHub mutation recovery records. |
| `status_ignored_directory` | Optional absolute path | Directory for persisted Status ignore state. |
| `status_exit_log` | Optional absolute path | Log for Status writes that settle while the host shuts down. |
| `status_delivery_timing` | Boolean, default `false` | Record timing for Status updates sent to the editor. |
| `log_level` | Optional log level | Default level for Harness tracing. |
| `diagnostic_skip_line_stats` | Boolean, default `false` | Skip Git line counts for diagnostics. |
| `math_converter` | Optional array of strings | Executable and arguments for Markdown math conversion. |

Success returns `protocol_version` and `provider_registry`, which contains the default provider ID and provider descriptors. The host replies with `invalid_request` on invalid settings or `protocol_mismatch` with `data.expected_version` when versions differ. It closes the connection after rejecting the handshake. Wait for a successful response before sending feature requests.

An editor using version 94 starts with this frame.

```json
{"id":1,"method":"host.initialize","params":{"protocol_version":94}}
```

## `history.prune`

Reclaim obsolete history versions and unreachable current-version data in the history root configured at handshake. Send an empty object after initialization. Harness can handle this request before opening a session.

**Transport:** Session ID forbidden. Readiness: `host`. Admission: `ordinary`.

The response lists `removed_versions`, `skipped_versions`, and `version_failures`. `removed_objects` gives the number of objects removed from the current version when its sweep completes. `current_failure` reports a current-version sweep error when one occurs. Pruning requires exclusive access to a version. An open session or another process holding that version can leave work deferred.

[Pruning request and report](../../rust/crates/forge-harness/src/history/pruning.rs)

## `plan.diagram.render` and `plan.diagram.cancel`

Render Mermaid source as a PNG. Send the render `id`, Mermaid `source`, and
optional terminal `grid`. The result contains `png_base64`. Keep each ID
unique among renders still running on the connection.

Send `plan.diagram.cancel` with the same render `id` to request cancellation.
The empty result acknowledges the cancellation request. Observe the original
render's response to learn its outcome.

Both methods require host readiness and omit the session ID. Render uses
ordinary admission and cancel uses control admission.

[Diagram renderer and request types](../../rust/crates/forge-host/src/diagram.rs)

## `host.shutdown`

Stop accepting work and drain the shared host.

- **Context:** Host connection.
- **Input:** An empty parameter object.
- **Result and effects:** Returns shutdown acknowledgement after the host's shutdown path settles.
- **Boundary:** A lost connection does not establish the outcome of an unfinished mutation.
- **Inspected source:** [`nvim/plugins/forge/rust/crates/forge-host/src/connection.rs`](../../rust/crates/forge-host/src/connection.rs).

**Transport:** Session ID forbidden. Readiness: `host`. Admission: `control`.

There are no parameter fields or nested operations. The host stops admission, collects outstanding work and producers, and sends the terminal `shutdown: true` response before the connection exits. It may still require receive-credit frames while draining buffered output. Sending ordinary work after shutdown starts is invalid. A broken pipe or collection failure can prevent the acknowledgement, so the caller must also observe process exit and retain unresolved mutation receipts. The request emits no progress and does not delete session storage. It is a connection lifecycle operation, not a replayable service mutation.

A shutdown request, after which the caller verifies process collection:

```json
{"id":2,"method":"host.shutdown","params":{}}
```

```json
{"id":2,"result":{"shutdown":true}}
```

## `host.trace.configure`

Set whether tracing is enabled.

- **Context:** Host tracing.
- **Input:** enabled, with optional default_only for initial defaults.
- **Result and effects:** Persists/applies trace configuration and returns status.
- **Boundary:** default_only must not overwrite an established preference.
- **Inspected source:** [`nvim/plugins/forge/rust/crates/forge-harness/src/harness/sessions.rs`](../../rust/crates/forge-harness/src/harness/sessions.rs).

**Transport:** Optional explicit session ID. Readiness: `runtime`. Admission: `control`.

Without session context, `path` identifies `harness-trace.jsonl`. With explicit context, it identifies that session's log. Configuration still changes the shared tracing setting. An explicit unknown session fails validation rather than selecting another log.

| Field | Type and default | Meaning |
| --- | --- | --- |
| `enabled` | Required boolean | Desired shared tracing state. |
| `default_only` | Optional boolean, default `false` | Apply the preference only if no persisted trace configuration exists. |

Success returns `{enabled: boolean, configured: boolean, path: string}`. `configured` reports whether the preference file exists. The returned path is a location, not a promise that a log file already contains events. Applying an unchanged setting is valid. Configuration writes local trace preferences and may open the local log, with I/O failures returned to this request. It has no progress stream or provider/network work. Repeating the same desired state is safe. Concurrent callers share one trace store, so a later successful write can replace the earlier setting. Applying the returned status to UI still requires the caller's captured view/session to remain current.

With the runtime data directory `/tmp/forge`, a successful example is:

```json
{"id":3,"method":"host.trace.configure","params":{"enabled":true}}
```

```json
{"id":3,"result":{"enabled":true,"configured":true,"path":"/tmp/forge/harness-trace.jsonl"}}
```

The registry handles this operation while the session is running a provider turn. [Trace handler](../../rust/crates/forge-harness/src/harness/sessions/host_requests.rs)

## `host.trace.status`

Read tracing status and the selected log information.

- **Context:** Host tracing.
- **Input:** No mutation fields.
- **Result and effects:** Returns current trace configuration/status.
- **Boundary:** Reading status does not enable tracing.
- **Inspected source:** [`nvim/plugins/forge/rust/crates/forge-harness/src/harness/sessions.rs`](../../rust/crates/forge-harness/src/harness/sessions.rs).

**Transport:** Optional explicit session ID. Readiness: `runtime`. Admission: `ordinary`.

Without session context, `path` identifies `harness-trace.jsonl`. With explicit context, it identifies that session's log. An explicit unknown session fails validation rather than selecting another log.

There are no parameter fields or nested operations. The result has the same three fields as `host.trace.configure`. This read does not write preferences, invoke a provider, or emit progress. The local preference can change immediately after the response, so it is an observation rather than a lock. Retrying a failed read is safe. Keep the captured UI owner when displaying the path.

For an unconfigured runtime rooted at `/tmp/forge`:

```json
{"id":4,"method":"host.trace.status","params":{}}
```

```json
{"id":4,"result":{"enabled":false,"configured":false,"path":"/tmp/forge/harness-trace.jsonl"}}
```

The trace handler supports this read without an interactive session and validates any explicit session context. [Trace handler](../../rust/crates/forge-harness/src/harness/sessions/host_requests.rs)

## `host.transport.consumed`

Return receive credit for data already processed by Lua.

- **Context:** Host connection.
- **Input:** Cumulative bytes and frames counters.
- **Result and effects:** Updates outbound flow control without a normal feature result.
- **Boundary:** Counters belong to the current connection and cannot be reused after replacement.
- **Inspected source:** [`nvim/plugins/forge/rust/crates/forge-host/src/connection.rs`](../../rust/crates/forge-host/src/connection.rs).

**Transport:** Session ID forbidden. Readiness: `host`. Admission: `ordinary`.

| Field | Type | Meaning |
| --- | --- | --- |
| `bytes` | Required unsigned integer | Cumulative bytes in the processed prefix of output frames, including newline delimiters. |
| `frames` | Required unsigned integer | Number of frames in that same prefix. |

Both counters start at zero on each connection. They must be nondecreasing and identify an exact published prefix. Duplicate acknowledgements are valid. An unknown field, a counter beyond the safe integer domain, a regression, or mismatched byte/frame totals is a connection protocol error. Credit never acknowledges business-operation completion and has no durable state, provider invocation, or network activity.

This frame has **no response or progress event**. The Lua transport owns it and does not register a normal request callback. The zero-prefix example is valid immediately after handshake and grants no new credit:

```json
{"id":0,"method":"host.transport.consumed","params":{"bytes":0,"frames":0}}
```

[Receive-credit validation](../../rust/crates/forge-protocol/src/credit.rs) verifies exact prefixes; a client grants the real handshake byte count before shutdown. The [host reader](../../rust/crates/forge-host/src/connection.rs) intercepts this frame even while ordinary requests drain.
