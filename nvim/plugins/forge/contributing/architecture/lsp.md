# Agent LSP tools

Forge can answer questions about a source file directly or ask a language server about the wider project. The Rust host owns access policy and filesystem changes. Neovim owns language-server configuration, running clients and unsaved buffers. The [tool reference](../../docs/lsp-tools.md) lists available operations.

## Request flow

Harness ties each request to the calling turn and its permissions. It authorizes source paths before the editor reads them and checks paths returned by the server before exposing results. Cancelling a request prevents a late reply from reaching a later turn.

The workspace owns one [LSP service](../../rust/crates/forge-harness/src/session/tools/lsp/service.rs) for routing replies. Each live session registers its own LSP selection. Opening a provider scope captures that selection’s generation. Disabling tools invalidates existing scopes, even if the user enables them again. Closing the session revokes its selection. Reopening the same session creates a fresh selection, so a late reply cannot grant an old scope access.

Pending editor requests share the calling scope's access policy and cancellation state. The calling scope holds the service connection, and releasing its lease revokes access for both the caller and the pending request. [LSP service](../../rust/crates/forge-harness/src/session/tools/lsp/service.rs)

Source queries use the current editor text when available and otherwise read the file. The shared syntax service extracts declarations, signatures and nesting without requiring a language server. This supports local navigation even when project analysis is unavailable.

## Editor adapter

Forge installs the LSP request handler during plugin setup. The handler checks the host generation before doing work or sending a reply. On disconnect it cancels pending requests and releases staged edits for that host. [Plugin setup](../../lua/forge/init.lua) · [LSP bridge](../../lua/forge/lsp/bridge.lua)

Workspace discovery identifies project roots without launching servers. Semantic requests select a workspace by path and language. Forge uses Neovim's enabled configurations and reuses a matching client or starts the selected configuration. Ambiguous selection fails so that a single request cannot silently combine answers from different projects or servers.

Each request waits for the selected client to initialize and report readiness. Concurrent requests can share startup work. Cancelling one request leaves editor-owned clients running.

## Result accuracy

The adapter checks document versions because a file can change while a server is working. A name lookup also needs enough evidence to identify a unique target. An ambiguous name, an incomplete search or a server failure can prevent a reliable answer.

Workspace diagnostics combine authorized project findings with refreshed reports for changed files. A failed refresh remains visible as a failure. Querying diagnostics leaves the server settings unchanged and does not launch a separate compiler check.

## Rename ownership

A server proposes a workspace edit. Neovim checks the affected buffers for unsaved changes and version drift. Rust stages the complete change with the original contents needed for recovery, then asks for write access to every changed file through the [approval path](permissions.md#evaluation-order) that provider edits use.

The editor hold and the rename lock last through the prompt, so another rename on the same host waits for the answer. The repository write reservation does not. The commit acquires it after approval and compares every file with the staged originals before writing.

Once the commit starts, the host retains responsibility for completion or recovery even if the caller stops waiting. After a successful commit, Neovim updates buffers and notifies the server. Harness attributes the committed changes to the originating tool call.
