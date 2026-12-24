# Host and protocol

Neovim runs one local Rust host per editor process. The editor owns windows, input and rendering. The host schedules requests and connects each one to the service that owns its state. The [host API](../api/host.md) describes the wire contract.

## Executable

The [executable](../../rust/src/lib.rs) selects the command and sets up tracing. Its default command, `forge editor`, calls `forge_host::serve` to run a `Server` with one stdio `Connection`. The server keeps the runtime services, request tasks and status subscription. The connection holds the reader, writer and receive credit through shutdown. The CLI also accepts `forge nvim`. History maintenance, diagram rendering and MCP run independently of the editor connection. [Server](../../rust/crates/forge-host/src/server.rs)

Neovim launches a built executable. On Windows it runs an immutable cached copy so Cargo can replace the build output. A running host retains its executable and a lease on its versioned state directory. Settings and permissions live outside that directory.

## Handshake and validation

The host embeds [the wire version](../../forge/protocol-version.txt) at compile time. Lua reads it from the same runtime tree as the [shared method and event contract](../../forge/protocol_contract.json). A mismatch ends initialization with `protocol_mismatch` before any feature opens.

The handshake includes the registered providers and the default provider. Neovim merges these descriptors with its configuration and retains the registry for the host process. Harness initialization resolves the saved provider preference when the editor requests it, so the first attachment needs no separate provider lookup.

The router validates the method and envelope and retains the request ID for the response. Ordinary document requests can run without initializing [Harness](harness.md). Harness adds session ownership and command admission when a request needs those services.

The server classifies each incoming request before spawning it. For a mutation that requires ordered admission, it reserves a per-session request ticket in wire order. The request gives up its ticket when the session accepts it or routing ends. An answer or skip counts as accepted after its event enters the session queue. Reads and requests to other sessions can proceed while a ticket waits. [Request queue](../../rust/crates/forge-host/src/server/request_queue.rs)

The router and embedded clients use the same Harness service entry point. The service handles saved transcripts through history. For live requests, Harness selects the session once and submits its typed commands or events. A transport receipt retains the response used for request retries. The session command journal tracks work admitted by the session and can retain its outcome after the request ticket has been released. [Service entry](../../rust/crates/forge-harness-service/src/lib.rs) · [Session dispatch](../../rust/crates/forge-harness/src/harness/sessions.rs)

Clients initiate operations and send approvals and answers. Forge sends documents, progress and state changes. Harness's [LSP service](lsp.md) is the only service that requests work from the editor over this connection. It matches replies with pending requests and releases them on cancellation.

Git's interactive commit uses a separate process. The editor supplies a quoted command that includes its connection details. Git supplies the message path. The host forwards progress and receipts while Git owns the prepared operation until submission, cancellation or shutdown.

## Wire records

The connection carries requests, correlated responses and asynchronous events over standard input and output. Diagnostics use a separate [log](../debugging.md#protocol-trace). Document IDs and revisions let the editor reject stale updates independently of request completion.

The host keeps each request's session, method and arrival time with the response in the output queue. This lets the writer correlate replies even when commands finish out of order. The trace measures elapsed time through the final flush. Only an editor acknowledgement can establish that Lua processed the reply. Transport credit updates stay out of the request trace.

## Flow control

The host limits concurrent requests and reserves capacity for control operations so cancellation and shutdown can proceed under load. The reader continues to process acknowledgements while the writer waits for receive credit. Lossless responses wait for output capacity. Advisory progress can be dropped.

Large responses, events and snapshots travel in parts. Only a completed snapshot reaches the renderer. A newer snapshot supersedes an incomplete transfer for the same document. The [rendering layer](buffers-and-rendering.md) keeps the existing view visible until its replacement is ready.

## Error handling

The owning service classifies each failure. The protocol maps that classification to a stable error code and safe details, so recovery does not depend on message wording. If an operation and its cleanup both fail, the operation remains the primary cause and the cleanup failure identifies which resource may still be held. A child that fails to shut down retains its slot until collection completes.

## Request tasks and shutdown

Before the writer starts, the server flushes any handshake rejection and shuts down the runtime under a deadline. A failure to open input or decode initialization follows the same cleanup path. After startup, the server closes request admission before draining request tasks and the connection writer.

Shutdown closes admission before collecting active work. Harness discards unsent queue entries when their owner exits and settles admitted operations. Under Neovim's disconnect policy, the host can finish reserved [Status](status.md) writes after the editor exits and record their outcomes for the next startup. Other clients can use bounded shutdown on disconnect.

## MCP endpoint

The separate `forge mcp` entry point serves stateless control requests one at a time. It writes each response as a complete record and requires neither a Harness session nor a provider process.
