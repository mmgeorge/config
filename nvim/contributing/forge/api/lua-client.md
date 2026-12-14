# Lua client

`forge.client` owns one native host connection. Requests carry their own session context. Changing the active Harness view does not change an admitted request's target.

## Named operations

Use `require("forge.rpc")` in features. The module groups active-session, session and GitHub operations under `active`, `session` and `github`. Repository and settings operations use names such as `repository_revision_list` and `settings_get`. Each binding declares its parameters and callback result. Pass the session ID first when the contract requires or allows one. Pass nil for an optional session when the operation has no owner.

`rpc.active.stop` collects a selected session before releasing its owner. `rpc.active.terminate` force-ends that session's provider binding, delegated children, and owned work. Both return `{ stopped, runtime_epoch }` after the host retires the session. Termination is scoped to the selected session and leaves other sessions on the same host available.

The binding reads the session policy from `protocol_contract.json` and calls the existing client. The client handles admission and command recovery. `forge.protocol` frames requests and validates inbound envelopes before normalizing JSON nulls. The callback receives a decoded result or a failure. Method-specific LuaLS types describe the result and do not add runtime validation. Initialization, shutdown and transport credits belong to the connection lifecycle.

## Input queue

Use `require("forge.rpc.input")` for queue operations. Call `get(session_id, callback)` to read the queue. Build an operation with `operation(queue, action, target, id)` and submit it with `apply(session_id, operation, callback)`. The operation captures the control revision and copies the action and target. Reuse that operation if delivery is uncertain so a retry preserves its identity.

## Internal transport `request(spec, callback, progress)`

Send one asynchronous operation. Requests without session-command recovery return their transport correlation ID after admission. Validation or admission failure, and session commands managed by recovery, return nil. The function supplies no generic cancellation handle.

| Argument | Contract |
| --- | --- |
| `spec.method` | Required exact method name from `lua/forge/protocol_contract.json`. |
| `spec.params` | Optional object with string field names. Omission sends an empty object. Method handlers own field validation. |
| `spec.session_id` | Nonempty string when supplied. The method policy requires, permits, or forbids this field. |
| `callback` | Optional `function(result, failure, detail)`. Omission discards the result. |
| `progress` | Optional `function(payload)` for the selected method's request-correlated progress. Progress does not complete the request. |

Additional specification fields, unknown methods, array parameters, and invalid session context fail before host startup. The callback receives `nil`, an error message, and `{ code = "invalid_request" }`.

Lua allocates a correlation ID, reserves admission capacity, ensures the required service is ready, and sends the envelope. The wire contains `id`, `method`, `params`, and optional `session_id`. Lua functions never appear in the envelope. The pending record is removed before a terminal callback runs. Responses can complete in a different order from submission. Callback exceptions produce diagnostics without preventing another request's completion.

Host readiness starts the process and negotiates the wire version declared in [protocol-version.txt](../../../forge/protocol-version.txt). Runtime readiness additionally opens shared storage and services through `session.initialize` with `services_only = true`. Shared initialization creates no session and selects no active session. A mismatched host fails startup and drains the connection. Build, launch, serialization, initialization, and admission failures reach the callback.

The client admits at most 64 pending requests, with four slots reserved from ordinary requests for control traffic. This limits concurrent work, not valid content size. Admission failure reports `not_admitted`. Actual native admission can also reject a request.

On success, `callback(result, nil, nil)` receives the method's result. A service failure supplies `callback(nil, message, detail)`, where `detail` preserves the native error code and fields. A method error completes its own request. A malformed transport message or lost process affects the connection. Replies from a replaced host generation cannot complete requests in the new generation.

Empty parameters encode as `{}`, including an explicitly supplied empty Lua table. The decoder removes JSON null object members, retains null array entries as `vim.NIL`, and delivers a top-level null result as nil without an error. Wire examples preserve null fields even when the corresponding Lua result omits them.

### Session-independent requests

`:ForgeCache` requests `cache.usage` with empty parameters after the host handshake. The response groups resident counts under `syntax`, `diff`, `git`, and `plan`. Git counts span cached repositories and plan counts span live sessions. The request opens neither repositories nor sessions. Each owner samples its own cache, so concurrent work can change counts between samples. A single parsed source can contribute to several categories. Captures count individual matches and outlines count completed outlines, including empty ones.

Repository operations omit `session_id`. Keep the workspace captured from the initiating action rather than rereading it in a delayed callback.

```lua
local rpc = require("forge.rpc")
local workspace = vim.fn.getcwd()
rpc.repository_revision_list({ workspace = workspace }, function(result, failure)
  if failure then
    vim.notify(failure, vim.log.levels.ERROR)
    return
  end
  vim.print(result)
end)
```

The result is owned by `repository.revision.list`. It is not a session snapshot. Shared operations such as `permissions.document.open` also omit session context and do not need an interactive Harness session.

### Existing-session requests

Capture the ID from the view that owns the action. Session-prefixed names do not by themselves determine context requirements. Creation and discovery explicitly permit calls without an existing ID.

```lua
local rpc = require("forge.rpc")
local owner_session_id = owner.session.id
vim.schedule(function()
  rpc.active.state_get(owner_session_id, {}, function(snapshot, failure)
    if failure then
      vim.notify(failure, vim.log.levels.ERROR)
      return
    end
    assert(snapshot.session.id == owner_session_id)
    owner.snapshot = snapshot
  end)
end)
```

When the target has a registered Harness presentation, the callback runs in that presentation's context and then restores the previous active presentation. Unregistered targets still retain the explicit wire ID. The transport never substitutes the active presentation's ID.

The composer uses `session.active.input.apply` to submit ordinary prompts and
queued operations. A queued model change carries `action.message.config`
with any prompt that should run under those settings. Queued compaction uses
an action with `kind = "compact"` and its queue entry `id`. The request
envelope carries a separate operation identity and the observed queue
control revision. On `input_received`, the editor
refreshes `session.active.document` with the usual `sync` operation. Lua retains the
captured draft on intake failure and restores it when the composer is free.

### Creation and discovery

Discovery has no target. Creation returns the new ID. Omitting `source_session_id` creates from configured defaults rather than inheriting from the active view.

```lua
local client = require("forge.client")
local rpc = require("forge.rpc")
rpc.session.list({ scope = "all" }, function(result, failure)
  if failure then
    vim.notify(failure, vim.log.levels.ERROR)
    return
  end
  vim.print(result)
end)
client.session_create({ name = "Investigation" }, function(snapshot, failure)
  if failure then
    vim.notify(failure, vim.log.levels.ERROR)
    return
  end
  rpc.active.state_get(snapshot.session.id, {}, vim.print)
end)
```

### Markdown previews

`forge.markdown_preview.request(id, source, width, apply, progress, suggestion)` requests a read-only
render of editor-owned Markdown. Pass a stable preview ID and a width profile
from `forge.width.capture(window)`. The callback receives the result with
`block`, `link`, and `source` fields. The optional `progress` callback receives
readable formula source while the host converts it. A terminal failure calls
`apply(nil, failure)`.

A discussion card can supply `suggestion = { request = prompt, opening = first_prompt }`.
When the returned block has a section matching `result.suggestion.target`
with `more` set, request the same source and context with `base = result.generation`
and `pages = section.revision + 1` inside the suggestion table. Invalidation
also releases the retained comparison.

Request again with the same ID when the text or width changes. Call
`forge.markdown_preview.invalidate(id)` to discard pending callbacks when the
surface closes or changes context. A preview needs only the host connection.

### Progress and cancellation

`generation_request` consumes `repository.generation.progress` and translates model/status events into `on_model` calls. A direct request can use its third argument to receive the same method-owned progress payload. Request progress is correlated by request ID. Session and document events use separate subscriptions below.

There is no transport-wide cancel handle. Cancellation uses a documented operation such as `session.active.turn.cancel` or a generation operation's cancel action. Cancellation is itself asynchronous. A request that reports cancellation can still have committed effects documented by its service.

When `session.active.turn.cancel` returns drafts, `restored_drafts` holds
ordered text and attachments. The matching `restored_draft_ids` hold the
identities and revisions of the host's recovery copies. The editor prepends
the drafts to the current composer and removes those copies through
`session.active.input.apply` after the merge succeeds. An editor that disconnects
before the merge can still recover the saved drafts from the queue.
When Stop interrupts active work, the owner publishes stopped activity
immediately. The draft reply follows provider collection and any early
conversation rewind. The opening draft comes first if Stop retracts it or
successfully rewinds its exchange.

`session.active.turn.interrupt` takes the session ID. Rust identifies earlier steers in command intake, queued steers, and steers waiting for a provider echo. The owner interrupts the root turn active when collection starts if any selected steers remain pending. The replacement carries steers still awaiting consumption after collection. The reply reports the command outcome. The status and timeline update through the session document publications.

### Mutation outcomes

Methods with `session_command` recovery and an explicit session ID preserve one command identity across reconciliation. The client checks `session.active.command.status.get` after an uncertain result. It replays only when the coordinator reports `not_admitted`. A host-generation change reports `outcome_unknown` and does not replay the command into the new host.

Repository, GitHub, and shared-service mutations retain their own operation identities and recovery contracts. A transport request ID is not a durable operation ID. Callers must not interpret connection loss as proof that a mutation failed to commit.

## Lifecycle and accessors

### `host_start(callback)`

Start or reuse the native host without opening a session. The optional callback receives `{ generation = integer }` or a failure. Concurrent startup callers share startup. This function can build/acquire the executable and launch the process. A draining process rejects startup. Wire-version mismatch, unavailable executable, or replaced generation fails explicitly.

### `host_stop(reason, on_stopped)`

Drain the shared host and settle pending callbacks. `reason` is an optional diagnostic string. `on_stopped` is an optional no-argument callback after process collection. Repeated calls share an ongoing drain. The function closes the LSP bridge and can force collection after the graceful deadline. Unknown mutation outcomes remain unknown.

### `host_get_generation()`

Return the current local integer generation without I/O. A new process advances the generation. The value guards delayed replies and is not a durable session identity.

### `host_is_accepting()`

Return whether a process exists and is not draining. This predicate does not promise initialized services or spare admission capacity.

### `provider_map()`

Return the effective provider map without I/O: the host's `provider.registry.list` descriptors merged with user `harness.providers` overrides. The client retains the registry for its process generation. `config.setup` replaces `config.options` and resets `harness.providers` to the user overrides, so this accessor and the startup paths re-derive the map from the retained registry whenever `config.options` no longer holds the adopted table. Read providers through this accessor rather than `config.options.harness.providers`. Before the first registry reply, it returns the configured map.

### `session_initialize(callback, options, startup)`

Ensure the runtime and requested initial-session workflow. `callback` is optional. `options` accepts `services_only`, `session_id`, and `new_session_name`. `startup` is an optional timing observer used by the Harness view.

`services_only = true` returns `{ initialized = true }` without a session. Otherwise the callback receives a session snapshot. An explicit `session_id` resumes that ID, including when another session is already initialized. An explicit new-session choice creates a new session. Concurrent callers retain their own choices. No explicit-target failure selects another session.

An interactive session snapshot can arrive before provider startup completes. Startup attaches provider observation and opens or resumes the conversation asynchronously. The provider thread identity appears in a subsequent session snapshot. The first input uses the established conversation and starts its first turn. Startup failures arrive as session `provider_event` errors and are also returned by MCP inspection. Service-only initialization prepares shared services without selecting a provider conversation.

The first interactive initialization with no options uses the configured initial-session workflow. This convenience belongs to opening the Harness UI. General requests use service-only initialization and cannot invoke it as a side effect.

### `session_create(options, callback)`

Create a persisted session and return its snapshot asynchronously. Optional `options.name` names the session. Optional `options.source_session_id` selects inherited context, including the source provider. Omission does not read the active session. Set `options.provider` to open a fresh chat with a specific provider. Set `options.wait_for_provider = true` to delay the callback until the provider opens or returns a failure. The host persists the session before waiting for that result. Read the new identity from `result.session.id`.

Pass `options.model` to select an exact provider model ID for the new session.
`options.reasoning_effort` is optional and requires a model. An unsupported
selection fails the creation request rather than submitting with a fallback.
Neither option updates the user's default model preferences.

## Event subscriptions

### `session_events_subscribe(callback)`

Register `function(event, payload, session_id)` and return a no-argument unsubscribe function. Registration performs no host request. The stream includes multiple sessions, so subscribers filter using their owned session IDs. Unsubscribe when disposing the owner. Subscriber failures are isolated from other delivery.

### `document_events_subscribe(document, callback)`

Register `function(event, update, generation)` for the supplied document identity and return an unsubscribe function. Registration does not initialize the host. The view validates document revision and generation before applying delayed updates, then unsubscribes when disposed.

For an open Status document, `status.changed` requests an ordinary refresh.
Its payload is an empty object or a `diagnostic` array in an object when the
watcher reports an error. It carries no revision or mutation acknowledgement.

## Background generation

### `generation_get_config(selection)`

Resolve backend launch data, model, reasoning effort, service tier, compaction preferences, and storage path without launching a provider. An explicit `selection` accepts optional `provider`, `model`, optional `reasoning_effort`, optional `service_tier` (`default`, `fast`, or `ultrafast`), and optional `auto_compaction`. Background consumers build it with `background_settings.selection(snapshot)`, which carries the saved Background provider. Omitting `provider` or the whole selection falls back to the initiating UI's selected backend and its configured background-generation preferences; only callers that need just the storage path rely on that fallback. Return values are `config` on success or `nil, failure` for an unknown backend or invalid model selection.

### `generation_request(params, callback, on_model, selection)`

Resolve generation settings and send `repository.generation`. `params` retains the generation operation's fields. The helper adds `generation`, calls optional `on_model(text)` before dispatch and on model/status progress, and delivers the terminal outcome to `callback`. Configuration failure reaches `callback` without launching a provider.

The returned idempotent function cancels only this request. Before dispatch, cancellation removes the queued request and calls `callback` with a cancellation error. After dispatch, it sends the original request ID to the generation cancellation operation. The original callback reports the eventual terminal outcome, and further progress is suppressed. Cancellation does not stop the shared host. Provider invocation and local writes depend on the selected generation operation.

The client implements the source contract using the protocol's context policy. Editor integration cases cover publication replay, command reconciliation and multipart replies. [Client](../../../lua/forge/client.lua) · [Protocol contract](../../../lua/forge/protocol_contract.json) · [Client editor tests](../../../lua/forge/tests/integration/client/client.test.lua)
