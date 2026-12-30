# Forge architecture

Forge separates the lifetime of a view from the work it displays. Neovim owns windows, buffers, drafts and input. The Rust host connects those views to Git, syntax and Harness services. Each service owns the state and lifetime of its operations. Closing a window can retire a view while a request is still running.

## Request and update lifecycle

A Status action illustrates the boundary. Neovim sends the selected change and the revision the user saw. The Status service checks that the selection still identifies the intended edit before writing to Git. The resulting document reflects the repository state after the operation.

When a reply arrives, the editor checks whether it still belongs to the current view. A user who switched files during the operation can keep working without a late reply replacing the new buffer. The host remains responsible for finishing or cancelling the operation.

## Ownership boundaries

The [editor](../../lua/forge/init.lua) connects to the [host](../../rust/crates/forge-host/src/lib.rs) through a typed protocol. Feature services in the [Rust workspace](../../rust/Cargo.toml) own their state and send documents. The editor turns those documents into buffer text, highlights, folds and navigation targets.

Harness runs sessions and controls permissions and tool access. Providers own native delegation. Harness links child events to the parent exchange and reports [main-only tool isolation](child-agents.md#provider-boundaries) separately from spawning. Tree-sitter supplies syntax for captured source, while Neovim's language servers answer semantic questions about a live project.

The host server owns request tasks and runs one editor connection. The production router and embedded test client install the same commands from `HarnessService`. The service looks up open sessions by ID and sends live work to their inboxes. The host composes features that need sibling services, such as opening a saved session diff as a source document. [Server](../../rust/crates/forge-host/src/server.rs) · [Harness service](../../rust/crates/forge-harness/src/harness/sessions.rs) · [Host composition](../../rust/crates/forge-host/src/host.rs)

Each open session runs one loop that owns mutable execution, including the active exchange. It schedules input and applies provider events and worker results. Document handlers can read the session's timeline while execution waits on the provider. The transcript renders live records, saved rows and detail pages into a revisioned document. Saved previews read the same stored records without opening a live session. [Harness](harness.md#process-and-session-ownership) · [Timeline](timeline.md)

## Subsystem documents

Each chapter follows one part of this flow.

| Document | Scope |
| --- | --- |
| [Buffers and rendering](buffers-and-rendering.md) | Physical documents, atomic updates, editable regions, and folds |
| [Diff presentation](diff-presentation.md) | Shared diff rows, compact views, and the analysis engine |
| [Languages](languages.md) | Tree-sitter assets, syntax analysis, declaration extraction, and source coordinates |
| [Agent LSP tools](lsp.md) | Semantic queries, authorization, and result coverage |
| [Host and protocol](host-and-protocol.md) | Executable ownership, transport, admission, cancellation, and worker shutdown |
| [Service ownership decisions](decisions.md) | RPC ownership and the dependencies between feature services |
| [Services and callers](service-callers.md) | Host command owners, session components, functions, direct callers and Lua request routes |
| [Harness](harness.md) | Sessions, exchanges, input queue, tasks, recovery, and compaction |
| [Permissions](permissions.md) | Access scopes, approval modes, saved rules, and shell command analysis |
| [Child agents](child-agents.md) | Native execution, provider limits, events, and historical assignments |
| [Timeline](timeline.md) | Transcript updates, paging, check results, status, and metrics |
| [Providers](providers.md) | Provider adapters, capabilities, normalized activity, and cancellation |
| [Provider configuration](provider-configuration.md) | Settings, role preferences, MCP servers, skills, and models |
| [Planning](planning.md) | Plan documents, planning tools, validation, acceptance, and conformance |
| [Plan review](plan-review.md) | Review document, navigation, edits, annotations, and decisions |
| [Project checks](project-checks.md) | Check definitions, selection, execution, evidence, and repair |
| [Git repositories](git-repositories.md) | Repository identity, read admission, change tracking, and source content |
| [Status](status.md) | Status documents, index writes, and mutation admission |
| [Checkpoints](checkpoints.md) | Capture, change attribution, the object store, and restoration |
| [Commit messages](commit-messages.md) | Commit context, excerpts, and isolated generation |
| [GitHub services](github-and-review.md) | The GitHub HTTP client, storage, issues, and the remote queue |
| [Pull request review](pull-request-review.md) | PR creation, review documents, comments, and batched review |

[Contributor references](../README.md) cover builds, tests and debugging.
