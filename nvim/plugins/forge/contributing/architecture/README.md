# Forge architecture

Forge separates the lifetime of a view from the work it displays. Neovim owns windows, buffers, drafts and input. The Rust host connects those views to Git, syntax and Harness services. Each service owns the state and lifetime of its operations. Closing a window can retire a view while a request is still running.

## Request and publication lifecycle

A Status action illustrates the boundary. Neovim sends the selected change and the revision the user saw. The Status service checks that the selection still identifies the intended edit before writing to Git. The resulting document reflects the repository state after the operation.

When a reply arrives, the editor checks whether it still belongs to the current view. A user who switched files during the operation can keep working without a late reply replacing the new buffer. The host remains responsible for finishing or cancelling the operation.

## Ownership boundaries

The [editor](../../lua/forge/init.lua) connects to the [host](../../rust/crates/forge-host/src/lib.rs) through a typed protocol. Feature services in the [Rust workspace](../../rust/Cargo.toml) own their state and publish documents. The editor turns those documents into buffer text, highlights, folds and navigation targets.

Harness coordinates conversations, permissions and tools. Providers own native delegation. Harness links child observations to the parent exchange and reports [main-only tool isolation](child-agents.md#provider-boundaries) separately from spawning. Tree-sitter supplies syntax for captured source, while Neovim's language servers answer semantic questions about a live project.

The connection owns request tasks and sends each admitted operation to its service. The Harness service provides the same entry point to the connection and embedded clients. Harness sends registry operations to the registry and selects a session owner for live operations. A session runner coordinates live work, records it through history and publishes it through the timeline. The exchange, history, transcript and timeline crates serve saved reads and rendering independently of the session runner. [Connection](../../rust/crates/forge-host/src/connection.rs) · [Harness service](../../rust/crates/forge-harness-service/src/lib.rs) · [Session runner](../../rust/crates/forge-harness/src/session/runner.rs)

## Subsystem documents

Each chapter follows one part of this flow.

| Document | Scope |
| --- | --- |
| [Buffers and rendering](buffers-and-rendering.md) | Physical documents, atomic publication, editable regions, and folds |
| [Diff presentation](diff-presentation.md) | Shared diff rows, compact views, and the analysis engine |
| [Languages](languages.md) | Tree-sitter assets, syntax analysis, declaration extraction, and source coordinates |
| [Agent LSP tools](lsp.md) | Semantic queries, authorization, and result coverage |
| [Host and protocol](host-and-protocol.md) | Executable ownership, transport, admission, cancellation, and worker shutdown |
| [Harness](harness.md) | Sessions, exchanges, input delivery, tasks, recovery, and compaction |
| [Permissions](permissions.md) | Access scopes, approval modes, saved rules, and shell command analysis |
| [Child agents](child-agents.md) | Native execution, provider limits, observation, and historical assignments |
| [Timeline](timeline.md) | Transcript publication, paging, check results, status, and metrics |
| [Providers](providers.md) | Provider adapters, capabilities, normalized activity, and cancellation |
| [Provider configuration](provider-configuration.md) | Settings, role preferences, MCP servers, skills, and models |
| [Planning](planning.md) | Plan documents, control tools, validation, acceptance, and conformance |
| [Plan review](plan-review.md) | Review document, navigation, edits, annotations, and decisions |
| [Project checks](project-checks.md) | Check definitions, selection, execution, evidence, and repair |
| [Git repositories](git-repositories.md) | Repository identity, read admission, observation, and source content |
| [Status](status.md) | Status documents, index writes, and mutation admission |
| [Checkpoints](checkpoints.md) | Capture, change attribution, the object store, and restoration |
| [Commit messages](commit-messages.md) | Commit context, excerpts, and Background conversations |
| [GitHub services](github-and-review.md) | The GitHub HTTP client, storage, issues, and the remote queue |
| [Pull request review](pull-request-review.md) | PR creation, review documents, comments, and batched review |

[Contributor references](../README.md) cover builds, tests and debugging.
