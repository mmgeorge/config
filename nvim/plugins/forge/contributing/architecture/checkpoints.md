# Checkpoints and restoration

[Harness](harness.md) records the workspace at both ends of an exchange so file undo can recover earlier contents without changing Git history or staging. A checkpoint describes what was on disk. Tool reports separately describe which changes Forge can attribute to the exchange.

## Capture

With Git checkpoints enabled, Harness captures a baseline before tools can edit the workspace and a closing checkpoint after delegated work, checks and repairs settle. Native child writes in the same checkout share the parent's workspace evidence. Read-only Plan Review answers skip capture. If the host stops before a closing checkpoint commits, file undo cannot infer that boundary from a later workspace.

The [repository service](git-repositories.md) identifies changed paths. Each checkpoint references a Git tree plus overrides for local content, deletions, file modes and checkout conversions. The initial baseline includes pre-existing staged and unstaged work. Capture observes files individually, so edits concurrent with capture can fall into the next checkpoint.

Unchanged file stamps let capture reuse earlier content. Staged-only files can reuse Git blobs, whose line endings may differ from the checkout. Unstaged and untracked changes generally require the working bytes. When a Windows sharing or byte-range lock prevents reading a source file, Forge records the path alongside other exclusions such as binary files, LFS paths and special files. Later captures can retry that path. Object store failures still stop capture.

Restore leaves out paths excluded by either checkpoint so a missing snapshot entry never implies deletion. The restore confirmation lists each excluded path once using the existing warning pages.

## Tool barrier

Providers with a pre-tool hook can start reasoning during capture. Others wait before sending the request. The exchange owner releases tools only after the baseline commits. If capture fails or the barrier expires, Forge denies the blocked operations.

## Change attribution

The timeline offers two accounts of an exchange. **Checkpoint** compares the complete snapshots, including changes from commands, formatters and external writers. **Edits** replays successful structured operations from the parent, children and host in commit order. A missing starting version or uncertain ordering can leave that replay incomplete.

Harness forwards a structured child edit under the child turn that produced it. An LSP operation can also supply host-side evidence. A shell command may change the checkpoint without reporting a structured edit. Overlapping activity and a later disk read cannot supply a missing original version or establish authorship.

A path alone cannot identify who wrote each part of a file. Undo compares each edit’s before and after content with the checkpoints and warns about discrepancies, including changes between exchanges. Only the checkpoint pair determines which paths it restores.

## Comparison

To build an exchange patch, the checkpoint service compares file modes and schedules exact text comparisons on the shared [diff engine](diff-presentation.md). The engine computes raw edits without parsing the source. A commit that merely changes where identical content is stored produces no edit. The display can summarize line-ending conversions separately while restoration retains the captured representation. Submodule comparisons track commit pointers, leaving changes inside the submodule outside the comparison. [Checkpoint comparison](../../rust/crates/forge-checkpoint/src/capture.rs)

Harness commits the closing checkpoint and summary with the exchange. A completed empty comparison has zero changes. If capture fails, the exchange can still close with a diagnostic, but a missing checkpoint leaves the comparison unavailable.

## Object store

Versioned Harness storage retains Git objects independently of the source repository and stores captured bytes by content hash. Checkpoints and plans can share objects. A version lease keeps those objects available to live owners.

Historical comparisons load checkpoints from the exchange that owns them, not from the session's current worktree. The manifests retain their original capture paths even when the session moves.

Session deletion records a tombstone. The editor requests pruning explicitly over RPC. The host tries to acquire an exclusive lease on each recognized obsolete version before removing it and reports busy versions separately. Newer versions stay available to the builds that own them.

The current-version sweep requires an exclusive version lease from the start of the scan through the last deletion. It follows surviving history, tasks, plans and recovery records before reclaiming unreferenced objects. A live owner can write an object before publishing its reference, so the host defers the sweep while an owner holds a shared lease. An interrupted sweep rebuilds its marks on retry. [Pruning](../../rust/crates/forge-harness/src/history/pruning.rs)

## Restoration

Once execution settles, Harness computes the paths that differ between the expected and target checkpoints. It saves recovery copies and an immutable preview outside the worktree. Later edits or a changed HEAD trigger overwrite warnings. Applying the preview rechecks the paths and HEAD under repository reservations. Unsafe paths, missing objects and changed submodule pointers prevent restoration.

File undo requires the affected exchanges and both checkpoint boundaries to belong to the destination repository. A legacy capture without a recorded repository identity can restore only in its original worktree. A restore using snapshots from a linked worktree names the destination in the preview and rechecks its repository identity before writing. Recovery stays tied to that destination.

Forge replaces each file from a verified temporary file in the same directory. A journal lets recovery resume across files or reverse the operation using the saved copies. A file matching neither the original nor the target stops recovery to protect intervening edits. Pending recovery blocks new workspace work. The index, branches, commits and ignored output stay outside file undo.
