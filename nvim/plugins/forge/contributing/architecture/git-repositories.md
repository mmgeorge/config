# Git repositories and content

The Rust repository service gives [Status](status.md), [checkpoints](checkpoints.md) and review documents a shared way to identify a checkout and read a particular version of a file. A later worktree edit must never silently replace a captured revision.

## Repository identity

A linked checkout has its own worktree, private Git directory and index, but shares objects and references with other checkouts. Forge tracks worktree and storage identities separately so reads and writes coordinate at the right scope. Repository paths retain their original Git bytes alongside a display label.

## Repository store and read admission

The host shares one repository store across commands and services. The store reuses repository handles and admits native reads through a bounded worker pool. Active readers hold leases. Invalidation advances the repository generation, so a result from an older read cannot become the new snapshot. Shutdown closes admission and requests cancellation of outstanding reads.

## Status scans

Status combines HEAD-to-index and index-to-worktree changes with untracked paths and submodule state. Each repository serializes scans and checks its generation before returning a snapshot. A live Status document can refresh as changes arrive. The [worktree picker](status.md#linked-worktrees) uses a single snapshot for each preview. Metadata stamps avoid reading unchanged files. Edits that preserve the sampled metadata can escape detection.

BranchDiff resolves the merge base of the requested revision and `HEAD` on
open and refresh. The repository service compares that commit with saved
tracked files, so upstream-only edits do not appear as reversals. It reports
an error rather than comparing unrelated histories.

## Content acquisition

A read names its source explicitly, whether a Git object, index stage, working file or supplied snapshot. Worktree reads can preserve raw bytes or apply Git's canonical conversions. Missing, binary and unsupported content remain distinguishable from an empty text file.

LFS previews use hydrated bytes or verified local objects. They never download missing objects or run external filters. The preview is display-only because the index stores a pointer. Whole-file staging, unstaging and discard use Git's path operations so Git handles the configured filters.

## Statistics and caches

Line counts and display hunks use the shared [diff engine](diff-presentation.md). A repository can reuse counts based on object identities, modes and file stamps. Counting keeps the number of changed lines and discards the sources and hunks. Opening a file rereads both sides and rejects the result if the working file, index, attributes or configuration changed during the read. Every displayed comparison therefore comes from a verified read, at the cost of diffing a counted file again when it opens. Cached counts never authorize a write.

## Linked checkouts

The shared root and linked checkouts expose the same branch and worktree list. Creation pins a base commit and adds a new branch without switching the source checkout. Copying selected paths checks the destination registration and HEAD and publishes each completed path by rename.

The checkout picker reads registered HEADs without enumerating branch choices. Only the branch pickers need all local and remote branches. The host retains commit subjects and dates by object ID for the last checkout list. It rereads each registration, HEAD and upstream because a checkout or tracking reference can change without changing the commit.

Removal protects the invoking checkout and any nested checkout. The writer rechecks the observed HEAD, index and changed files under reservation. If they match the confirmed preview, the writer forces removal even when Forge lists no changes, because Git can still detect local files.

The worktree and branch pickers share a deletion dialog. When the user chooses both, the editor waits for worktree removal to succeed before requesting branch deletion. The writer checks the branch tip again. If it moved, Git keeps the branch but the worktree is already gone.

## Revision completion

The repository service refreshes local and remote branch names together. Neovim completes revision arguments from the cached list so typing never waits on Git.

## Commands

The repository store handles editor Git commands and admits writes from Status and worktree operations through the same queue. It orders overlapping operations by the resources they can change, such as a checkout's index or shared Git references. A write intent holds the reservation from admission until the caller submits or drops it. [Repository store](../../rust/crates/forge-git/src/store.rs)

An editor write reserves its queue position, then captures source preconditions after earlier overlapping writes settle. Status can also reserve immediately and attach checks tied to the edit the user saw. At execution, the worker verifies the applicable checks before changing the repository. Once submitted, the worker retains its reservation through process collection and settlement, even if the editor stops waiting. [Write execution](../../rust/crates/forge-git/src/writer.rs)

Native reads and writes run on blocking workers. The command runner drains both output streams and collects the process on completion, cancellation or timeout. One progress sink belongs to the write intent, so each output stream keeps its own sequence across all native commands in the operation. The sink awaits each send with a two-second deadline. Progress carries the originating request ID and the operation ID used for cancellation. The final receipt describes the outcomes after collection and distinguishes a write that never started from one with an uncertain outcome. [Command runner](../../rust/crates/forge-git/src/command.rs) · [Progress delivery](../../rust/crates/forge-git/src/rpc/write.rs)

## Harness operation ownership

Harness roots coordinate through shared per-user locks keyed by canonical repository identity. Each operation also keeps a journal in its own versioned state directory. Live locks determine admission. An interrupted journal records past work without implying that the previous process still owns the repository.
