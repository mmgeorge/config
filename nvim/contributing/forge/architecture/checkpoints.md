# Checkpoints and restoration

Undoing an agent's work is only safe if Forge knows exactly what the files contained before it started, and an interrupted restore must not leave a truncated file. Harness therefore captures content before the first provider turn, keeps it in a verified object store, and journals every restoration so a restart can finish it. Capture never creates commits, changes refs, stages files, or writes the user's index.

[Git repositories](git-repositories.md) covers source reads, and [Harness](harness.md) covers the exchange lifecycle.

## Capture

A session with Git checkpoint capture enabled records a baseline before the exchange's first provider turn and a terminal checkpoint when the exchange completes, fails, or cancels. On normal completion the finalizer waits for checks and their repair turns before capturing the closing state. Goal and Implement use that exchange comparison to assess progress for automatic continuation. Managed children and read-only Plan Review answer sessions skip both workspace snapshots. The parent session keeps its own Git checkpoint policy, and providers still record native conversation positions for forks.

If a host exits mid-exchange, recovery closes the exchange using its saved outcome or marks it interrupted. The next owner keeps committed checkpoints and excludes offline time from the exchange clock. File rollback requires a closing checkpoint for each baselined exchange in its range, since the current workspace may include edits made while Forge was offline.

The first baseline includes pre-existing staged and unstaged content. `CheckpointRecord` stores a Git tree ID, complete content overrides, deletions, modes, sampled checkout conversion rules, and Git LFS exclusions. Status refreshes a private index copy through `GIT_INDEX_FILE`. LFS paths are never opened, filtered, or restored.

The initial status inventory defines the candidate set, so a clean file edited afterward belongs to the next checkpoint. This is per-file capture, not an atomic filesystem snapshot. Each checkpoint references a Git tree and records deletions and overrides relative to that tree. For a staged-only regular file, Forge uses the stage-zero blob ID from Git status and checks that the file's metadata still matches the observation. Forge does not read the working file or decode the blob to compare their contents. The saved source uses Git's line endings, which can differ from the working file. Forge still captures the actual bytes for unstaged edits, untracked files, conflict markers, and paths with non-EOL conversions such as external filters, working-tree encodings, or `ident` expansion.

Forge remembers the content source and file stamp per worktree path across exchanges and restarts. An unchanged stamp reuses the previous Git or raw reference without hashing or reading the file's contents. The stamp includes size, modification time, file identity, and filesystem change time. Staging and unstaging alone do not invalidate it. Each new inventory drops stale overrides for paths that became clean or disappeared. File Undo never writes the Git index.

`forge-checkpoint` owns capture, manifests, object content, and restore calculations. Harness admits work, coordinates journals, and settles each checkpoint. `forge-harness-storage` selects the version directory and passes its lease into the object store. Every clone retains that lease, so cleanup cannot reclaim objects until the last handle drops.

Before publishing a checkpoint, Forge retains its base tree, the tree's contents, and referenced staged blobs in a private Git object database in versioned Harness storage. On one volume, it can hard-link immutable pack and index pairs rather than copy their contents. This can keep an entire pack on disk after the source repository repacks. For remaining objects, including loose objects and packs that cannot be linked across volumes, Git exports just the missing identities in a self-contained pack. Restoring a checkpoint therefore does not depend on the live repository keeping an unreferenced blob. The `checkpoint_latency` example reports cold and reused capture time and separates Git references from raw overrides.

Capture classifies filesystem entries before reading content. Symlinks retain their targets. Forge excludes sockets, pipes, and device files. Windows Unix-domain sockets are identified by their reparse tag rather than their regular-file metadata. During raw capture, a NUL byte in the first 8 KiB marks binary content for exclusion. The staged-blob path does not inspect bytes for this heuristic. Excluded paths are retained in the checkpoint exclusion set, so comparisons and restoration never treat skipped resources as deleted text files. Ordinary file-access errors remain failures.

Final checkpoint commit stages the changed checkpoint fields and settles an
already collected exchange in place. On failure it restores the prior clock,
activity, collection state, and pending input consumption. Settled messages
and tools retain their existing allocations.

## Tool barrier

An edit made before the baseline exists cannot be undone, so tools wait for capture. The broker commits the baseline and check owner on the existing exchange with the initial checkpoint, then releases the tool barrier. Codex waits on a temporary PreToolUse command that runs `forge checkpoint-wait`, Copilot uses its pre-tool hook, and providers without a hook wait before the model request. A resumed Codex thread with background terminals also waits before inference, because terminal stdin bypasses its hook.

The first workspace observation for Goal or the implementation baseline commits with the owning task update after capture. Session deletion keeps checkpoints named by surviving current tasks, retained task observations, and execution history visible through the surviving lineage.

The session owner loads a Goal's last observed workspace checkpoint on attachment
and keeps subsequent committed observations in memory. Result effects compare a
new capture with that resident checkpoint without reading SQLite.

Acquisition failure or the 25-second barrier deadline denies tool execution. If the deadline expires in the pre-send barrier, Harness reports that the prompt was not sent and that Forge made no edits. It treats this as a preparation failure, not uncertain delivery. If initial acquisition fails, finalization can retry, and because the closed barrier prevented edits, recovery records the current workspace as both boundaries. Capture runs on the shared read pool during provider reasoning, but it waits for intersecting mutation scopes first.

## Change attribution

At terminal capture, `forge_exchange::change::ProviderChangeIndex` collects paths from successful structured file changes in the main timeline and every child-agent turn. Storage retains the original operations and the normalized paths on both sides of a move. Live headings, saved agent summaries, and handoffs use the same workspace filter to exclude the current version’s plan authoring files. The reported operation diff still includes those edits.

The full comparison supplies **Checkpoint**, including changes from commands,
formatters, children and external writers. The path-filtered checkpoint diff
remains available internally. Filtering alone cannot separate two writes to
the same file. Capture and commit both require all delegated work to settle.
Non-Git exchanges retain provider reports without a workspace checkpoint.

**Edits** replays successful root, child and host operations in commit order
against the retained opening files. The broker deduplicates correlated effects.
Each read worker takes the preceding result before it reserves capacity. It
replaces the contribution of each affected path and publishes the latest totals
after the corresponding tool update. Missing preimages and uncertain ordering
make the comparison incomplete. The closing job waits for the frozen prefix
and verifies the revision again at commit.

The summary stores net counts, comparison status and an optional immutable
object containing the patch and per-path endpoint identities. Equality requires
the same changed paths, content and modes. Undo composes identities across
the selected exchanges and warns about discrepancies, including changes
between exchanges. Only the checkpoint pair determines the restore paths.

Saved history shows **Changed** for a successful provider file-change tool
with a saved patch. The tool's display row supplies the heading counts and the
stream of reported operations for its owning exchange.

The host stores each root or managed file callback as an artifact reference
keyed by exchange and callback ordinal. The reference identifies the original
admitted invocation and retains the changed path identities for saved agent
summaries. A patch notice points to the same artifact. Native correlation
updates the callback's attribution in place. The callback commit releases the
mutation reservation while the turn keeps its own checkpoint and timing facts.

## Comparison

Undo reads each exchange's saved comparison and uses the same display patch
statistics as the timeline's **Checkpoint** heading. A completed empty patch provides
a confirmed zero, while a pending, failed, or unreadable comparison supplies no count.

The exchange summary stores the displayed file and line counts and both
checkpoint IDs. The writer commits these facts with the closing checkpoint.
When the user expands **Checkpoint** or opens its diff, the timeline resolves those
IDs to their saved manifests directly. A fork carries the exact comparison
available at its selected turn in the sealed timeline snapshot.

Checkpoint comparisons run on the runtime `DiffEngine`. `forge-diff::raw` uses histogram comparison with `imara-diff`, and its hunk identities include both source hashes, representations, and exact byte ranges. `SourceVersion` keeps complete bytes with a lazy SHA-256 identity. Saved patch presentation compares LF and CRLF lines by text and reports line-ending conversions separately, while the raw patch and restore keep the original bytes.

The checkpoint writer compares bytes and modes before emitting a file section.
Committing a dirty file changes where the checkpoint reads it from, not what the
file contains, so equal bytes and modes produce no edit. File mode changes and
empty-file additions or deletions retain Git metadata even without line hunks.

Check source identities hash each selected path's working-content digest and file mode. Git-backed files use the object store's cached digest after applying the captured checkout conversion; captured overrides already carry the same content digest. Committing unchanged bytes therefore preserves verification, while content or mode changes invalidate it. These identities never include the storage variant or commit identity.

Gitlinks identify submodules by their recorded commit pointer and mode. Identity comparison never loads the referenced commit from the parent repository, where that object need not exist. A changed submodule pointer invalidates verification, and checkpoint diffs render it as `Subproject commit <id>`. This does not inspect uncommitted content inside the submodule; restoration still rejects changed gitlinks before writing. Missing ordinary file blobs remain errors.

Finalization commits the terminal checkpoint and exchange together. Standalone and task-owned closes use the same checkpoint writer inside their respective transactions. The broker stages checkpoint evidence and settles outstanding execution in place. If the write fails, the broker restores the prior checkpoint fields and the exchange restores the changed turn, tool, and input lifecycle records and their indexes. An empty patch shows no Edits row. **Edits unavailable** explains a capture failure or a missing closing checkpoint. A managed child delegates workspace evidence to its parent exchange.

If the closing checkpoint cannot be prepared, captured, or committed, the
broker closes with the original outcome and the checkpoint diagnostic when the
history writer can still commit the exchange. It does not recapture the failed
comparison to admit another prompt. The opening checkpoint remains intact, and
file rollback still requires both boundaries.

When the last invocation has a durable native terminal result, entry into
finalization stores the new phase and frozen clock in the existing exchange.
The terminal checkpoint transaction also settles pending input consumption.
Both writes release occupancy for any active background tool while retaining
that tool's execution and output. Synthetic execution settlement still uses
the full exchange write. Admission publication follows the durable commit.

An in-progress finalization may change its intended outcome to Failed when capture or cleanup fails. Each close fixes the outcome and closing checkpoint for its execution cycle. An addressed review decision or required answer can start a new cycle in the latest completed exchange, with its own subsequent close. Comparisons opened through the original close still use its checkpoint. The current cycle uses the original baseline and records a new closing checkpoint when it settles.

## Object store

`ObjectStore` owns the content-addressed checkpoint directory independently of SQLite. Publication writes and syncs a same-directory temporary file without replacing an existing identity, and reads verify content hashes. `ObjectStore::get` has no content-size threshold, so file size alone never yields `Diff unavailable`.

Plan captures share the same store. The idle collector marks declaration and optional editable object IDs from each plan, fork, and amendment. It also marks pending capture records and refresh undo records so recovery can still read their objects after an interrupted write.

Indexed history can reclaim unreferenced SHA-256 files while the version is idle. Session deletion prunes history under the affected session leases and saves a reclamation request before it commits. A detached editor shutdown attempts the pending work after the host releases its own state handles. The collector acquires the version's exclusive lease under the state admission lock, then releases admission before reading roots. An owner already using that version defers collection. When a new opener holds admission while it waits for the version, the collector drops its lease at the next admission check. A completed pass retires the pending request before it releases the version lease.

An artifact row has a SQLite-assigned ID and a separate content key. A direct
owner saves that row ID in the same transaction. An ordered reference uses the
owner, role, and ordinal to reuse an identical recorded artifact. Distinct
artifacts can address the same bytes.

The deletion sweep follows checkpoint IDs from the owning exchange, retained plan
execution, and current task. It keeps admitted inputs and authored prompts
through the rows that own them.
A pending native fork pins its selected turn until the provider copy commits.
Once the copy commits, the fork keeps its own history and refers to its source
by session ID. The sweep can remove the deleted source's display rows and pending
inputs while preserving that ID.

The collector marks the object keys of all surviving artifact rows. It also
follows checkpoint manifests, check baselines and evidence, task reports,
restore previews, and the checkpoint verification cache. A surviving owner
keeps shared bytes after another artifact row with the same key is reclaimed.
The collector keeps the marks in a temporary SQLite database. Once all roots
validate, it checks each unmarked file's content identity before deletion. Each
retry rebuilds the mark set, so a process exit between two deletions leaves the
remaining work discoverable. The deletion scope is the current version's
SHA-256 directory. Native Git packs have independent ownership.

## Restoration

`session.active.exchange.rollback.prepare` first collects active execution, because the expected checkpoint is the closing checkpoint of the latest retained exchange and a running or paused exchange has not written one. It then computes only the paths that changed between the expected and target checkpoints, saves recovery copies of the affected files, and stores an immutable preview outside the worktree. A changed HEAD or a later edit adds an overwrite warning. `session.active.exchange.rollback.apply` carries only the preview ID, and revalidates the paths and HEAD under the index, worktree, and shared-reference scopes. Unsafe paths, symlink ancestors, missing objects, and unsettled exchanges reject before mutation.

`ObjectStore::restore_file` replaces each destination from a verified same-directory temporary file, so an interrupted write cannot leave a truncated file. A separate progress journal records Applying, FilesComplete, or Complete, and each file operation compares its actual state with both original and target content, so a restart resumes correctly. A file in a third state stops the restore with a visible error. Checkpoints record files rather than directories, so deleting a file that the target state lacks also removes each ancestor directory the deletion emptied, stopping at the first one that still holds an entry, the same rule Git checkout follows. A pending restore blocks new workspace work until Harness undo offers to continue it or restore the pre-restore files.

Restoration covers file content only. Git's index, branches, commits, and ignored output stay outside its scope, and because it never writes the index, staging changes do not invalidate a preview.

Preparing a reversal transfers the rollback worker's loaded preview into a new recovery preview. The new preview links to the original journal ID and captures current file contents before reversing the targets. The original on-disk journal remains available until the reversal settles.

Forge opens checkpoint manifests only from the current state version.
`:ForgeHistoryClear` reclaims disposable version directories after their
owners release them and preserves the shared preferences.
