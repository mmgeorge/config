# Host and protocol

Neovim runs one local Rust host per editor process. The editor owns windows, input and rendering. The host owns native work, persistent state and the lifetime of each request. The [host API](../api/host.md) describes the wire contract.

## Executable

Neovim launches a built executable. On Windows it runs an immutable cached copy so Cargo can replace the build output. A running host retains its executable and a lease on its versioned state directory. Settings and permissions live outside that directory.

## Handshake and validation

The host embeds [the wire version](../../../forge/protocol-version.txt) at compile time. Lua reads it from the same runtime tree as the editor protocol contract. A mismatch ends initialization with `protocol_mismatch` before any feature opens.

The handshake includes the registered providers and the default provider. Neovim merges these descriptors with its configuration and retains the registry for the host process. Harness initialization resolves the saved provider preference when the editor requests it, so the first attachment needs no separate provider lookup.

The router validates the method and envelope and retains the request ID for the response. Ordinary document requests can run without initializing [Harness](harness.md). Harness adds session ownership and command admission when a request needs those services.

## Wire records

The connection carries requests, correlated responses and asynchronous events over standard input and output. Diagnostics use a separate [log](../debugging.md#protocol-trace). Document IDs and revisions let the editor reject stale updates independently of request completion.

The host keeps each request's session, method and arrival time with the response in the output queue. This lets the writer correlate replies even when commands finish out of order. The trace measures elapsed time through the final flush. Only an editor acknowledgement can establish that Lua processed the reply. Transport credit updates stay out of the request trace.

## Flow control

The host limits concurrent requests and reserves capacity for control operations so cancellation and shutdown can proceed under load. The reader continues to process acknowledgements while the writer waits for receive credit. Lossless responses wait for output capacity. Advisory progress can be dropped.

Large responses, events and snapshots travel in parts. Only a completed snapshot reaches the renderer. A newer snapshot supersedes an incomplete transfer for the same document. The [rendering layer](buffers-and-rendering.md) keeps the existing view visible until its replacement is ready.

## Error handling

The owning service classifies each failure. The protocol maps that classification to a stable error code and safe details, so recovery does not depend on message wording. If an operation and its cleanup both fail, the operation remains the primary cause and the cleanup failure identifies which resource may still be held. A child that fails to shut down retains its slot until collection completes.

## Request tasks and shutdown

Shutdown closes admission before collecting active work. Harness discards unsent queue entries when their owner exits and settles admitted operations. Under Neovim's disconnect policy, the host can finish reserved [Status](status.md) writes after the editor exits and record their outcomes for the next startup. Other clients can use bounded shutdown on disconnect.

## MCP endpoint

The separate `forge mcp` entry point serves stateless control requests one at a time. It writes each response as a complete record and requires neither a Harness session nor a provider process.
