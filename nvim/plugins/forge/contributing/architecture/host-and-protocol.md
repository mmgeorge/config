# Host and protocol

Neovim runs one local Rust host per editor process. Neovim owns windows, input and buffer updates. The host schedules requests and routes them to the services that own application state and render document content. The [host API](../api/host.md) describes the wire contract.

## Executable

The [executable](../../rust/src/main.rs) starts tracing and serves one client over standard input and output. [Server startup](../../rust/crates/forge-host/src/server.rs) opens one [connection](../../rust/crates/forge-host/src/server/connection.rs) per editor. The connection validates the handshake. If the client closes stdin before sending the handshake, the host exits with an error and sends no reply. For invalid settings the host flushes a rejection and exits with an error. Neovim reports the rejection once. On success it queues the acknowledgement and returns the configuration. The server then constructs services and connects event producers. Runtime setup failures end the process. The connection validates session scope before delivery. The router rejects repeated initialization.

[Host](../../rust/crates/forge-host/src/host.rs) starts [Git Status forwarding](../../rust/crates/forge-host/src/status.rs) before the first request can publish an update. The connection owns the writer, one task for forwarding rejections and the active request tasks in a Tokio `JoinSet`. A handler error produces an RPC response. A task panic ends the connection and triggers service cleanup. The writer owns stdout and serializes each typed message as one JSON line.

Concurrent callers share one startup attempt. The [builder](../../lua/forge/builder.lua) locates the executable and acquires a lease. On Windows the lease pins an immutable cached copy so Cargo can replace the build output. The [client](../../lua/forge/client.lua) releases the lease if startup was cancelled, launch fails or the process exits. It starts the handshake as soon as the process launches and releases waiting callers when initialization succeeds or fails.

Opening Harness storage acquires a lease on its versioned state directory. The server can handle host requests before opening that storage. Settings and permissions live outside the leased directory.

## Handshake and validation

The host embeds [the wire version](../../forge/protocol-version.txt) at compile time. Lua reads it from the same runtime tree as the [shared method and event contract](../../forge/protocol_contract.json). A mismatch ends initialization with `protocol_mismatch` before any feature opens.

The [handshake request](../../rust/crates/forge-host/src/handshake.rs) checks the method, session scope and compatibility before decoding version-specific settings. Services apply the editor's history root and Status settings. After the handshake, Neovim sends `git.initialize` and waits for its reply before releasing queued work. The repository store configures Git discovery on its read pool. Cache failures produce warnings and leave normal discovery available.

The connection sends typed messages through the [writer](../../rust/crates/forge-host/src/server/connection/writer.rs). On rejection it drops its senders and waits for the writer to drain the queue before exiting. On success the connection queues the reply ahead of events and writes in the background so the server can detect EOF even if stdout blocks. Diagram rendering and [history pruning](../../rust/crates/forge-harness/src/history/pruning.rs) can run before a session opens. Harness uses the history root from the handshake and signals pruning to stop during shutdown.

The handshake includes the registered providers and the default provider. Neovim merges these descriptors with its configuration and retains the registry for the host process. Harness initialization resolves the saved provider preference when the editor requests it, so the first attachment needs no separate provider lookup. One Harness operation starts the session, attaches the requested view and sends the reply. It reads the event position before the snapshot, so the editor still receives every change the snapshot missed. [Initialization](../../rust/crates/forge-harness/src/harness/sessions.rs)

The handshake carries a protocol version and a [service configuration](../../rust/crates/forge-host/src/host.rs). Its settings remain at the top level of the JSON parameters. Only the configuration reaches the service constructor.

## Command routing

At startup, [Host](../../rust/crates/forge-host/src/host.rs) installs each service into one [router](../../rust/crates/forge-host/src/router.rs). The router maps each wire name to a handler and rejects duplicate registrations. A handler shares its service with other commands for the life of the connection. The host retains those same services so it can shut them down together.

The command macro registers typed handlers on the services that own them. The repository store handles initialization, revision queries and writes. Status owns navigation, document operations and discussion anchors. Harness handles session documents directly. The host coordinates saved transcript diffs by asking Harness to resolve the selection and Source to open it in the shared registry. GitHub registers metadata, notifications and both issue and review document commands through one service. [Command macro](../../rust/crates/forge-rpc-macros/src/lib.rs) · [Host handlers](../../rust/crates/forge-host/src/host.rs) · [Caller reference](service-callers.md)

The Markdown service owns preview generations and source styling. Harness uses the same Markdown crate to render transcripts, and both consumers share the host's math conversion cache. The diagram service owns render and cancel requests. It reserves each job before the router dispatches the render so a cancellation can reach queued work. [Markdown service](../../rust/crates/forge-markdown/src/service.rs) · [Diagram service](../../rust/crates/forge-diagram/src/lib.rs)

The router looks up the handler and binds the request ID, session and output sender to a [request context](../../rust/crates/forge-protocol/src/typed.rs). The handler decodes parameters and reserves ordered work before the [connection](../../rust/crates/forge-host/src/server/connection.rs) spawns the task. Generated handlers pass a borrowed context to methods that need session information or progress delivery. They consume the context to send the typed result. If the command fails, the router sends a failure response. Host and Harness errors convert to `ProtocolError` with a code, message and optional recovery details. `Response::failure` attaches the request ID. If delivery itself fails, the router logs the failure and stops.

Initialization, attachment and reconnect queue the baseline before starting a provider or releasing live events. The task completes after handling its reply, so the connection never has to decide whether a snapshot has already been sent. The sender accepts replies and events through `send()` and carries the originating span alongside each reply.

Diagram rendering and commit generation register work before spawning so cancellation can find it immediately. Harness registers runtime handlers using the protocol's method policies. Before the connection spawns a task, its handler reserves a FIFO position for an ordered request with a session ID. This preserves arrival order across asynchronous session lookup and input recovery. Commands and question answers release their turn as soon as they enter the session queue, before waiting for a receipt. Cancellation drops the reservation. Reads and other sessions proceed independently. [Request ordering](../../rust/crates/forge-harness/src/harness/sessions/request_queue.rs) · [Session queue](../../rust/crates/forge-harness/src/session/session_queue.rs)

The production router and embedded test client both install the registrations supplied by `HarnessService`. The initialization handler sends its own reply. Saved transcript and preview handlers read history. For live requests, the service selects the session once. A handler can read the timeline directly or submit a typed command to the session's inbox. Each opening keeps its own command records. When a client retries identical work with the original command ID during that opening, the session reuses its admission or retained result. [Harness registration](../../rust/crates/forge-harness/src/harness/sessions.rs) · [Command records](../../rust/crates/forge-harness/src/session/command_records.rs) · [Embedded client](../../rust/crates/forge-test/src/client.rs)

Clients initiate operations and send approvals and answers. Forge sends documents, progress and state changes. Harness's [LSP service](lsp.md) is the only service that requests work from the editor over this connection. It matches replies with pending requests and releases them on cancellation. The editor sends each result whole, and the host decodes it once as the type the pending request expects.

Git's interactive commit uses a separate process. The editor supplies a quoted command that includes its connection details. Git supplies the message path. One request runs a Git write and stays open until its receipt. Progress events carry the operation ID that the editor uses to cancel it.

## Wire records

The connection carries requests, correlated responses and asynchronous events over standard input and output. Diagnostics use a separate [log](../debugging.md#protocol-trace). Document IDs and revisions let the editor reject stale updates independently of request completion.

The [request reader](../../rust/crates/forge-host/src/server/connection/reader.rs) keeps blocking stdin reads on a dedicated thread so the host can exit while the editor still holds the pipe open. A bounded channel queues up to two 64 KiB chunks. Tokio splits the stream at newlines and preserves partial requests when the server handles other work. The handshake and request loop share the reader so bytes already buffered for the next request remain available. An input error or a frame that cannot be decoded as a request ends the connection. If the request decodes but its parameters are invalid, the host replies with the request ID and continues.

The event constructors check each payload against the shared contract as they encode it, so later queueing and sending never repeat the check. Lua checks events again as it decodes them.

Typed requests declare their response in the protocol module. For example, the usage breakdown request and report rows live together in the history protocol. The handler reads usage, groups it for the requested view and fills those rows. [Usage protocol](../../rust/crates/forge-harness/src/protocol/history.rs) · [Usage handler](../../rust/crates/forge-harness/src/harness/sessions/usage_breakdown.rs)

The session handler decodes an input operation once. The same selection and target reach provider recovery, provisional admission and the live queue. A batch of question answers retains its own method and one operation ID for the entire set. The single-answer method also accepts plan answers and releases its turn when the session accepts the answer. [Session requests](../../rust/crates/forge-harness/src/harness/sessions.rs) · [Input dispatch](../../rust/crates/forge-harness/src/harness/sessions/session.rs)

The [RPC logging code](../../rust/crates/forge-host/src/server/connection/logging.rs) opens a span for each decoded request, including the handshake, and skips transport acknowledgements. Spawned tasks and queued responses retain that span so replies can finish out of order. The connection records `ipc.connection.established` when it queues the successful handshake response. The output task reports the outcome of each flush. Only an editor acknowledgement establishes that Lua processed the reply.

## Flow control

The Lua client limits concurrent requests to 256 and reserves four slots for control operations. Lua assigns unique request IDs. The host uses them to correlate replies. Lossless responses wait for output capacity. Advisory progress can be dropped.

The writer starts with 4,096 permits and spends one per output frame, including the handshake. After Lua handles a batch, it sends `host.transport.consumed` with the number of frames in that batch. The connection restores that many permits and trusts Lua to count each frame once. Duplicate acknowledgements increase the available capacity. The request loop keeps reading acknowledgements even when the writer is waiting for capacity.

The [Tokio output queue](../../rust/crates/forge-protocol/src/outbound.rs) holds 4,096 messages. The writer takes messages in FIFO order, releasing a slot on each read. Lua acknowledges frames separately after processing them. If the queue fills, LSP cancellation and rename cleanup wait for space in a background task. The connection hands rejected requests to a single forwarding task through an unbounded channel. The task queues the replies in rejection order while the reader continues processing acknowledgements.

Producers encode payloads and send [typed messages](../../rust/crates/forge-protocol/src/message.rs) through a Tokio channel. In-process clients read these values directly. The writer encodes the outer message, appends a newline and flushes stdout. A result encoding failure before writing produces a correlated `result_encoding_failed` reply because the command may already have run. A failed write or flush ends the connection through the writer task. No producer retries a failed reply.

The [Lua receiver](../../lua/forge/receive.lua) collects stdout fragments until a newline and decodes each complete line once. The protocol imposes no message size limit. A large line can delay the next message, and queue capacity limits message count without bounding total bytes. Lua yields between batches and always admits the first complete line in a batch. Provider streaming still delivers successive updates as separate events.

## Session events and reconnect

Harness sends live session events through the connection writer attached to that session. The session keeps required events in order and can replace older pending copies of a complete snapshot, such as agent status. Coalesced document events tell Neovim which revision to request. If the writer may have sent part of an event before failing, it keeps the event's position and does not send it again. [Session output](../../rust/crates/forge-harness/src/session/output.rs) · [Document revisions](timeline.md#live-updates)

A reconnect enters the session inbox. Session output finishes an in-flight send, then holds later events while it captures a snapshot with the input revision and event cursor. It queues the snapshot reply on the requesting connection before making that connection the destination for subsequent events. A failed or expired reply leaves the prior attachment in place and releases later events. The cursor identifies the last ordered event offered to transport, so Neovim can reject stale events and refresh on gaps. [Snapshot capture](../../rust/crates/forge-harness/src/session/reconnect.rs) · [Ordered output](../../rust/crates/forge-harness/src/session/output.rs)

## Error handling

The owning service classifies each failure. The protocol maps that classification to a stable error code and safe details, so recovery does not depend on message wording. A child that fails to shut down retains its slot until collection completes.

## Closing the connection

After initialization, Neovim stops Forge by closing the host's stdin. A client that needs a reply must read it before closing stdin. EOF ends the connection normally. Broken pipe errors propagate like other I/O failures. The connection drops its tasks and writer before the server shuts down services. If both request processing and service shutdown fail, the server reports the shutdown error. Queued replies and partial frames may be lost.

[Host](../../rust/crates/forge-host/src/host.rs) cancels event forwarding and asks each service to stop. Harness closes sessions, generation jobs and providers under one deadline. [Status](status.md) keeps Git reservations for accepted writes. It has two seconds to collect their outcomes and records completed results when Neovim supplies a receipt path. A timeout leaves the write unconfirmed. Diagram workers also have two seconds to respond to cancellation.

The host keeps repository and analysis workers available through this first phase, then stops both pools. It traces service failures and reports the first error in service order after both phases finish. The executable separately limits how long Tokio waits for remaining work after the server returns.
