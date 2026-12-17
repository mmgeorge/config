# Git repositories and content

A review or restoration that reads the current worktree when it meant the captured one silently acts on the wrong bytes. Rust therefore owns repository identity, observation, and source acquisition, and every consumer keeps immutable source identities instead of re-reading files.

[Status](status.md) covers the Status view and index writes, and [Checkpoints](checkpoints.md) covers capture and restoration. Host workers and cancellation are in [Host and protocol](host-and-protocol.md).

## Repository identity

`forge-git` discovers worktree roots, private Git directories, common Git storage, and index paths. `WorktreeId` and `GitStorageId` are distinct opaque types: linked worktrees share storage but keep separate worktree identities and indexes, bare repositories have storage without a worktree, and unborn repositories need no index. A directory outside any repository becomes an untracked workspace, while configuration and I/O errors propagate.

`RepositoryPath` keeps raw Git bytes separately from its display label, and rejects empty, NUL-containing, absolute, and dot-component paths. Argument conversion preserves exact bytes on Unix, rejects unrepresentable Windows paths, and produces one argument without shell quoting. Code that runs Git must still disable pathspec interpretation explicitly.

On Windows, the initialize handshake loads a cached Git system prefix from `stdpath("cache")/rust-sidecar/forge/git-config-location.json`, which avoids a `git --exec-path` subprocess at startup. A miss uses gix discovery and saves the result, and cache failures warn without blocking startup. Explicit Git environment overrides bypass the cache. `:ForgeGitConfigCacheReset` clears the file, and Neovim must restart to take effect.

## Repository store and read admission

`ForgeRuntime` builds one `RepositoryStore`, which keeps at most 32 repository handles and admits four native reads through `BlockingReadPool`. The pool counts queued jobs, running jobs, and completed results awaiting collection, and rejects over-capacity requests immediately. It tracks declared input bytes without a byte ceiling. A worker keeps its reservation through caller cancellation until its result is collected. Dropping a `ReadTask` requests cancellation, but it cannot interrupt a native call already blocked in the operating system.

Clients hold `Arc<RepositoryState>` leases. Discovery deduplicates by worktree identity, or by storage identity for bare repositories. At capacity, the store evicts the least recently used unleased handle or returns an error.

Each read creates worker-local gix state, and its result carries the repository generation. Invalidation advances the generation and expires the shared gix handle, so the next worker reopens it. This matters because gix's timestamp-based index cache would otherwise keep stale staged entries when Git replaces the index with an equal or older timestamp. Storage invalidation advances every linked worktree's generation.

Shutdown closes admission, requests cancellation, waits up to two seconds, and reports unfinished reads as a host error.

## Observation

`StatusReader::status` combines HEAD-to-index and index-to-worktree events, requests every untracked path, evaluates submodule state, and tracks staged renames. It never writes gix's optional index refresh. A rename affects its removed origin, while a copy affects only its destination.

`RepositoryState::observe` serializes collection per repository and adopts only the latest requested result for the current generation, with no I/O under the state mutex. The collector reads HEAD and an index stamp, enumerates status twice, and rejects the result unless both enumerations, the stamp, and HEAD agree. Collection observes cancellation, invalidation, and a 30-second deadline.

Stamps sample metadata, such as file kind, size, and modification time, so an edit that preserves every sampled field goes undetected until later source verification. Index stamps read only the final 32 bytes of the index and each `sharedindex.<hash>` file.

## Call changes snapshots

All comparisons capture supported sources and project metadata at every directory depth. Metadata includes Cargo manifests and locks, `tsconfig*.json`, `jsconfig*.json`, `package.json`, and npm, pnpm and Yarn lockfiles. The maps preserve these files for configuration and dependency comparisons without treating them as source moves. `Snapshot::root` gives analyzers the worktree root for resolving relative paths. A bare repository uses its Git directory as the virtual root.

Branch comparisons retain the resolved base commit, checkout identity, index stamp and Git rename pairs from the ordinary comparison read. A single-file view keeps rename evidence for dependencies outside the selected path. Opening Call changes triggers the first source map read.

`revision::call_diff::Snapshot` walks the base tree and freshly opened index on the repository read pool. It records regular files by repository-relative path and blob ID, expands sparse directories from their tree objects and skips intent-to-add entries. A conflict excludes the path from both maps so that a missing stage-zero entry cannot create a false deletion. Conflicted and non-UTF-8 paths produce diagnostics.

Capture checks the checkout and index stamp before and after discovery. Status rechecks them before publishing graph rows or opening a definition. Source reads use the captured object IDs and Git-canonical representation shared with source diffs. Editing an unstaged file cannot change either side. Missing or binary blobs produce errors instead of empty source.

Status compares HEAD (empty for an unborn branch) with the combined local changes. A detached status scan identifies unstaged and untracked sources supported by Call changes to overlay on stage zero. The read worker computes Git blob IDs over canonical working bytes and retains those sources in memory without writing Git objects. Verification checks HEAD, index and the observed working paths' metadata before each delivery. Status refresh discovers newly changed paths and new untracked dependencies. Opening a child or jumping to a definition does not rescan the worktree.

Pull request reviews supply two resolved commit IDs. The snapshot walks those two trees directly and remains valid across local checkout and index changes. Where no Git rename record is available, Status and commit comparisons pair a deleted and added path only when the same blob has one unambiguous destination and origin.

## Content acquisition

Linked diffs in main chat resolve local revisions through `RepositoryStore` at
settlement. File comparisons read immutable tree blobs by the recorded commit
IDs and compare the file at each tip. A single revision selects its first parent
or an empty base for a root commit.

`RepositoryState::content` acquires a Git object, an index stage, a worktree file, or a supplied source on the shared read pool, and returns distinct ready, binary, missing, unavailable, and failed outcomes. `FileContent` wraps `forge_syntax::source::SourceVersion` with its provenance. `forge_git::content::acquire_source` maps absent sides to empty canonical source and reports unavailable content to standalone viewers and Status. Status selects the comparison sides and applies its LFS rules. No content request has a byte or line limit.

Object reads check hash format, blob kind, and advertised size, disable replacement refs, and verify bytes against the requested object ID when an exact identity is required. Worktree reads check metadata before opening, after opening, after streaming, and at the path afterward, and they reject growth or shrinkage instead of returning a partial source. Leaf opens do not follow symlinks, so a symlink's content is its target text. Directories and special files return unavailable.

Worktree requests select `Raw` or `GitCanonical` bytes. Canonical reads run the native gix conversion pipeline (line endings, text attributes, ident, and UTF-8 or UTF-16 encodings) before UTF-8 validation. Other encodings return unsupported. Configured clean or process filters return external-filter unavailable, because no filter process can start. Attribute resolution applies `$GIT_COMMON_DIR/info/attributes` after nested worktree rules, which corrects the precedence in the pinned gix-worktree.

`RepositoryState::diff_content` classifies the two selected sides as text, binary, or locally unavailable payloads. For LFS it reads hydrated worktree bytes directly or expands v1 pointers from local storage, verifying their advertised size and SHA-256. Storage defaults to `lfs` beneath the common Git directory, including linked worktrees. `lfs.storage` can select an absolute path or a path relative to that directory. Reads check generation, cancellation, deadline and attributes. They do not execute external filters or download objects. Missing LFS objects retain their declared size. Invalid pointers and corrupt objects remain errors.

LFS display sources carry `Representation::DisplayOnly`, so their analysis identities differ from canonical Git pointers. Status passes these sources to the shared diff engine for review only. Whole-file stage and unstage use Git's path-based writer rather than constructing edits from a pointer or payload.

## Statistics and caches

Statistics compare only changed sides with the pinned `gix-imara-diff` histogram algorithm, and counts and display hunks come from the same comparison. Each repository keeps a count cache of at most 8,192 entries and 4 MiB, keyed by object IDs, modes, and worktree metadata, so an edit that preserves time and size can leave stale counts. `RepositoryStore` and `DiffEngine` share one `AnalysisStore` of at most 4,096 entries, 128 MiB of sources, and 64 MiB of results. Explicit analysis may exceed those budgets and returns a live handle without caching. Cache entries never authorize a mutation.

## Linked checkouts

`forge_git::worktree` accepts a linked checkout or its shared root, whose
`.git` file points to the `.bare` store. The read pool lists full branch
refs with their object IDs and live checkouts by canonical path. A picker
opened at the shared root uses that root as its source. Verification
rediscovers the source and compares the selected registration, branch and HEAD.
Creation and copying require a registered linked checkout.

Listing reads each HEAD's committer time and subject and resolves the configured
tracking ref locally. The response keeps these details separate from checkout
identity so verification and writes can skip commit reads.

Removal inspects the selected checkout on demand. It refuses the invoking
checkout and directories containing another registered checkout. For a dirty
checkout, the read pool returns path descriptions and a digest of HEAD, index,
paths, change descriptions and file contents. The writer reserves the target's
index, files and shared refs and repeats the checks before running
`git worktree remove` from the shared root. Only a matching confirmation
enables `--force`. The operation leaves branch refs intact.

The Git writer reserves shared refs for creation. At execution it checks the
captured layout and base ref, validates the branch and rejects overlapping
registrations, existing destinations and unsafe ancestors. Git adds a linked
checkout at the pinned commit with a new branch. It never switches the source.
The host verifies the resulting registration before returning it to
[Status](status.md#linked-worktrees). Git hooks and setup can leave files on
failure, so the workflow reports errors without attempting destructive rollback.

`worktree::CopyPaths` reserves the destination through the Git writer and
checks its registration and HEAD before copying. The live worktree list
selects a different checkout of `main` or `master`. The native copy accepts
only relative paths and rejects links and Git metadata. For each configured
directory, `gix::parallel` distributes immediate entries among workers up to
the available parallelism. Workers walk their subtrees independently and
use native file copies that preserve modification times. A temporary directory
beside the destination holds each path until publication by rename. A failure
drops the temporary directory, and a retry skips previously published paths.
The host verifies the destination again before returning it to Lua.

## Revision completion

`RepositoryState::refresh_revisions` enumerates local and remote branches and keeps the complete list. Two equal enumerations fence detected ref changes, and a failed refresh keeps the accepted snapshot. `repository.revision.list` returns that snapshot in pages of at most 128 KiB, and later pages read the same snapshot without re-enumerating.

`revisions.lua` serves revision arguments for `ForgeBranchDiff`, `ForgeBranchDiffFile`, and `ForgeFileRevision` synchronously from cached strings, with no Git execution in the callback. A cold or stale lookup schedules one refresh, and stale refreshes run after ten seconds while keeping the previous list.

## Commands

`forge_git::command::read_command` owns one child and drains both pipes concurrently, preserving binary output and exit status. Cancellation, timeout, or reader errors terminate the child, wait for it, and join both readers. `file_command` streams large blob output into a temporary file with a 30-second deadline. Only diagnostic commands keep bounded output tails.

The synchronous command boundary enters `block_in_place` when called from a multithreaded Tokio runtime, handing its worker's queued tasks to another thread before collecting the command. Calls from a current-thread runtime fail before dispatch and require a blocking worker. Calls outside a runtime use the shared command runtime. This keeps synchronous checkpoint verification from nesting `block_on` on an async worker.

The repository read pool and Git writer enter the shared command runtime inside their admitted blocking workers. A blocking worker otherwise inherits its caller's runtime handle, including a current-thread handle; that inherited handle does not mean the worker is an executor thread. Explicit entry keeps these workers independent of the caller's scheduler while preserving rejection of direct synchronous calls on a current-thread executor.

## Harness operation ownership

Harness keeps repository access and admission locks in the shared per-user reservation directory, including an explicitly configured override. Separate Harness roots therefore contend on the same canonical repository identity. Each operation retains its Harness state lease and writes its journal beneath `state/vN/repository-operations/`.

Admission uses live locks for exclusion. Interrupted operation records remain evidence, not proof that a process still runs. Forge does not look for or terminate a previous host's processes when admitting repository work. Explicit history cleanup checks live leases before removing retired metadata. It preserves shared lock files and unrelated directories.
