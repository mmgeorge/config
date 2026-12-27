# Host and protocol

Neovim runs one local Rust host per editor process. Neovim owns windows, input and buffer updates. The host schedules requests and routes them to the services that own application state and render document content. The [host API](../api/host.md) describes the wire contract.

## Executable

The [executable](../../rust/src/main.rs) starts tracing and serves one editor over standard input and output. [Server startup](../../rust/crates/forge-host/src/server.rs) opens one [connection](../../rust/crates/forge-host/src/server/connection.rs) per editor. The connection validates the handshake. If the client closes input before sending a request, the host exits normally. For invalid settings the host flushes a rejection and exits with an error. Neovim reports the rejection once. On success it queues the acknowledgement and returns the configuration. The server then constructs services and connects event producers. Runtime setup failures end the process. The message channel validates session scope before delivery. The server handles shutdown and the router rejects repeated initialization. The server runs the [request loop](../../rust/crates/forge-host/src/server.rs) and passes its outcome to shutdown even when the connection fails. The connection uses a Tokio `JoinMap` keyed by RPC ID to track active requests, including tasks that panic. If the control channel fills, the message channel queues rejections in order and continues reading acknowledgements. On explicit shutdown the connection cancels outstanding request tasks with `JoinMap::shutdown`. The server stops services and finishes event forwarding. Request cancellation, service cleanup and output share one deadline. The channel queues the shutdown response behind pending replies and signals the writer to close both queues. The writer flushes accepted frames and exits even if a service retains a sender.

[Services](../../rust/crates/forge-host/src/services.rs) starts [Git Status forwarding](../../rust/crates/forge-host/src/services/status.rs) before the first request can publish an update. On explicit shutdown the [connection](../../rust/crates/forge-host/src/server/connection.rs) cancels outstanding requests before the server stops services. Services then finish event delivery. The [message channel](../../rust/crates/forge-host/src/server/connection/message_channel.rs) processes acknowledgements throughout both steps so a full output queue cannot prevent a producer from finishing. The writer flushes queued rejections before the shutdown reply.

Concurrent callers share one startup attempt. The [builder](../../lua/forge/builder.lua) locates the executable and acquires a lease. On Windows the lease pins an immutable cached copy so Cargo can replace the build output. The [client](../../lua/forge/client.lua) releases the lease if startup was cancelled, launch fails or the process exits. It starts the handshake as soon as the process launches and releases waiting callers when initialization succeeds or fails.

Opening Harness storage acquires a lease on its versioned state directory. The server can handle host requests before opening that storage. Settings and permissions live outside the leased directory.

## Handshake and validation

The host embeds [the wire version](../../forge/protocol-version.txt) at compile time. Lua reads it from the same runtime tree as the [shared method and event contract](../../forge/protocol_contract.json). A mismatch ends initialization with `protocol_mismatch` before any feature opens.

The [handshake request](../../rust/crates/forge-host/src/rpc.rs) checks the method, session scope and compatibility before decoding version-specific settings. Services apply the editor's history root and Status settings. After the handshake, Neovim sends `git.initialize` and waits for its reply before releasing queued work. The repository store configures Git discovery on its read pool. Cache failures produce warnings and leave normal discovery available.

The [message channel](../../rust/crates/forge-host/src/server/connection/message_channel.rs) sends encoded frames through the [writer](../../rust/crates/forge-host/src/server/connection/message_channel/writer.rs). On rejection it waits for the reply to flush before exiting. On success the channel queues the reply ahead of events and writes in the background so the server can read a shutdown request even if stdout blocks. [Diagram rendering and history pruning](../../rust/crates/forge-host/src/services.rs) can run before Harness initialization.

The handshake includes the registered providers and the default provider. Neovim merges these descriptors with its configuration and retains the registry for the host process. Harness initialization resolves the saved provider preference when the editor requests it, so the first attachment needs no separate provider lookup. One Harness operation starts the session, attaches the requested view and sends the reply. It reads the event position before the snapshot, so the editor still receives every change the snapshot missed. [Initialization](../../rust/crates/forge-harness/src/harness/sessions.rs)

The handshake carries a protocol version and a [service configuration](../../rust/crates/forge-host/src/services.rs). Its settings remain at the top level of the JSON parameters. Only the configuration reaches the service constructor.

## Command routing

At startup, [Services](../../rust/crates/forge-host/src/services.rs) installs each service into one [router](../../rust/crates/forge-host/src/router.rs). The router maps each wire name to a handler and rejects duplicate registrations. A handler shares its service with other commands for the life of the connection. The host retains those same services so it can shut them down together.

The [`#[commands]` macro](../../rust/crates/forge-rpc-macros/src/lib.rs) generates registrations from annotated methods. For example, the [repository store](../../rust/crates/forge-git/src/store.rs) declares revision queries. The [Git write handler](../../rust/crates/forge-host/src/services/git.rs) needs repository lookup and the write service, so it receives both at startup. [Harness](../../rust/crates/forge-harness/src/harness/sessions.rs) reads repository preferences and Harper settings even before a session opens.

The router looks up the handler and binds the request ID, session and output sender to a [request context](../../rust/crates/forge-protocol/src/typed.rs). The handler decodes parameters and reserves ordered work before the [connection](../../rust/crates/forge-host/src/server/connection.rs) spawns the task. Generated handlers pass a borrowed context to methods that need session information or progress delivery. They consume the context to send the typed result. If the command fails, the router sends a structured error. If delivery itself fails, the router logs the failure and stops.

Harness commands that unblock a session use reserved output capacity. Initialization, attachment and reconnect queue the baseline before starting a provider or releasing live events. The task completes after handling its reply, so the connection never has to decide whether a snapshot has already been sent. [Outbound messages](../../rust/crates/forge-protocol/src/message.rs) carry responses and events on the existing wire format.

Diagram rendering and commit generation register work before spawning so cancellation can find it immediately. Runtime handlers call [Harness](../../rust/crates/forge-harness/src/harness/sessions/request_queue.rs) before spawning each runtime request. Harness reserves a FIFO position for ordered requests with a session ID. This preserves arrival order across asynchronous session lookup and input recovery. Commands and question answers release their turn as soon as they enter the [session queue](../../rust/crates/forge-harness/src/session/session_queue.rs), before waiting for a receipt. Cancellation drops the reservation. Reads and other sessions proceed independently.

The registered handler calls `HarnessHost::enqueue_message` before spawning and `handle_message` in the task. Embedded clients call `handle_request` to do both. Harness routes saved transcript and preview requests directly to history. For live requests, Harness selects the session once and submits its typed commands or events. Session command records track work admitted by the session. A client that resends an input command with its original ID gets the recorded result instead of running it twice. [Session requests](../../rust/crates/forge-harness/src/harness/sessions.rs)

Clients initiate operations and send approvals and answers. Forge sends documents, progress and state changes. Harness's [LSP service](lsp.md) is the only service that requests work from the editor over this connection. It matches replies with pending requests and releases them on cancellation. The editor sends each result whole, and the host decodes it once as the type the pending request expects.

Git's interactive commit uses a separate process. The editor supplies a quoted command that includes its connection details. Git supplies the message path. One request runs a Git write and stays open until its receipt. Progress events carry the operation ID that the editor uses to cancel it.

## Wire records

The connection carries requests, correlated responses and asynchronous events over standard input and output. Diagnostics use a separate [log](../debugging.md#protocol-trace). Document IDs and revisions let the editor reject stale updates independently of request completion.

The [request reader](../../rust/crates/forge-host/src/server/connection/message_channel/reader.rs) keeps blocking stdin reads on a dedicated thread so the host can exit while the editor still holds the pipe open. A bounded channel queues up to two 64 KiB chunks. Tokio splits the stream at newlines and preserves partial requests when the server handles other work. The handshake, request loop and shutdown share the reader so bytes already buffered for the next request remain available. During normal operation, malformed JSON triggers an error response and the next request can still run. An input error ends the connection.

The event constructors check each payload against the shared contract as they encode it, so later queueing and sending never repeat the check. Lua checks events again as it decodes them.

Typed requests declare their response in the protocol module. For example, the usage breakdown request and report rows live together in the history protocol. The handler reads usage, groups it for the requested view and fills those rows. [Usage protocol](../../rust/crates/forge-harness/src/protocol/history.rs) · [Usage handler](../../rust/crates/forge-harness/src/harness/sessions/usage_breakdown.rs)

The session handler decodes an input operation once. The same selection and target reach provider recovery, provisional admission and the live queue. A batch of question answers retains its own method and one operation ID for the entire set. The single-answer method also accepts plan answers and releases its turn when the session accepts the answer. [Session requests](../../rust/crates/forge-harness/src/harness/sessions.rs) · [Input dispatch](../../rust/crates/forge-harness/src/harness/sessions/session_handle.rs)

The [RPC logging code](../../rust/crates/forge-host/src/server/connection/message_channel/logging.rs) opens a span for each decoded request, including the handshake, and skips transport acknowledgements. Spawned tasks and queued responses retain that span so replies can finish out of order. The output task reports the outcome of each flush. Only an editor acknowledgement establishes that Lua processed the reply.

## Flow control

The Lua client limits concurrent requests to 256 and reserves four slots for control operations. Lua assigns unique request IDs. The host uses them to track running tasks. Lossless responses wait for output capacity. Advisory progress can be dropped.

The writer reserves one of 4,096 permits per output frame, including the handshake. After Lua handles a batch, it sends `host.transport.consumed` with the number of frames in that batch. The writer releases that many permits. A zero count or a count above the outstanding total ends the connection. The request loop keeps reading acknowledgements even when the writer is waiting for capacity.

The [control queue](../../rust/crates/forge-protocol/src/outbound.rs) carries reserved frames and pending rejections in arrival order. Rejections have no fixed queue limit. The receiver encodes each one on demand so the reader can still reach the acknowledgement that frees a blocked writer. Ordinary and reserved encoded frames retain their existing budgets.

Large responses, events and snapshots travel in parts. Only a completed snapshot reaches the renderer. A newer snapshot supersedes an incomplete transfer for the same document. The [rendering layer](buffers-and-rendering.md) keeps the existing view visible until its replacement is ready.

## Session events and reconnect

Harness sends live session events through the connection writer attached to that session. The session keeps required events in order and can replace older pending copies of a complete snapshot, such as agent status. Coalesced document events tell Neovim which revision to request. If the writer may have sent part of an event before failing, it keeps the event's position and does not send it again. [Session editor](../../rust/crates/forge-harness/src/session/editor.rs) · [Document revisions](timeline.md#live-updates)

A reconnect waits for a send already in progress. The session then pauses event output and captures a fresh snapshot with the input revision and event cursor. After the snapshot response reaches the connection writer, the handler attaches the requesting writer and releases the reservation. The editor restores its view from the snapshot. The cursor identifies the last ordered event the session offered to transport. If the reservation expires or the session closes, the reconnect handler loses its right to attach the writer. [Snapshot capture](../../rust/crates/forge-harness/src/session/reconnect.rs) · [Reconnect response](../../rust/crates/forge-harness/src/harness/sessions/reconnect.rs)

## Error handling

The owning service classifies each failure. The protocol maps that classification to a stable error code and safe details, so recovery does not depend on message wording. If an operation and its cleanup both fail, the operation remains the primary cause and the cleanup failure identifies which resource may still be held. A child that fails to shut down retains its slot until collection completes.

## Request tasks and shutdown

Forge reads the initialization request and validates the wire version, request context and configured directories before constructing services. Closing stdin before the first request ends startup quietly. A rejected request receives an error reply with its original ID, then the host exits with an error after flushing the rejection. A transport error propagates to the executable. After startup, the server stops reading new requests before cancelling outstanding tasks and flushing queued output.

An explicit `host.shutdown` keeps the client connected. The host cancels unfinished requests without sending individual cancellation replies. It flushes already queued responses and sends the shutdown reply last. The client can still acknowledge output while this happens.

Neovim closes stdin on exit. Its handshake supplies a Status receipt path, so the host stops output immediately, settles accepted [Status](status.md) writes and records the results before cancelling remaining tasks. Without a receipt path, the host cancels outstanding requests and flushes already queued output on EOF. An input error follows the same cleanup policy as EOF.
