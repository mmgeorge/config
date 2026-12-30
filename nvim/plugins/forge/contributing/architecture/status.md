# Status view and index writes

Status displays changes across three versions of a checkout. Staged changes compare HEAD with the index. Unstaged changes compare the index with the worktree. A single file can appear in both sections, so its path alone cannot identify the edit a user selected.

`forge-status` owns documents, selections and pending mutations. It handles document, context and navigation RPCs directly. Status stores and reads discussion snapshots through History. The host forwards document updates to Neovim. Status uses the shared Git repository store for reads and writes. Neovim owns the reader's position and local input. [Status requests](../../rust/crates/forge-status/src/rpc.rs) · [Git repositories](git-repositories.md)

## Status documents

Opening a live Status document builds the initial snapshot, registers its worktree watcher, and encodes the snapshot before sending request progress and the final reply. Watcher failures and missed subscription updates request resynchronization so the editor can recover the current document.

Neovim groups queued heading updates into one redraw. It checks each revision in order and rebuilds membership only for sections that changed. A body page ends the batch so it applies to the file generation that requested it.

Status captures the workspace’s `.forge/config.toml` with the linked issue
numbers. An issue edit changes only the top-level `issues` array. The Git writer
locks the same file as scoped settings edits and compares the captured bytes
before publishing, so a stale edit cannot overwrite a newer configuration.

Listing paths does not require parsing file contents. Expanding a file requests a comparison of the captured source pair. Counts and file bodies can arrive independently, and up to four distinct file demands can run concurrently. Each body delivery is bounded to 128 rows, and Lua requests continuation pages only when the viewport approaches the end of the loaded body. The service checks the file generation before attaching either result to the document.

The [diff presenter](diff-presentation.md) can group raw hunks under one heading, combine two sides of an edit or reveal more context. Each actionable row retains its original targets. This allows the reader to change the presentation without changing what a selection means.

## Refresh

Status compares each repository snapshot with the existing document. Unchanged entries keep their generation and prepared content. A changed source invalidates the old targets, counts and pending body work. If repository invalidation interrupts a read, an open file can request its body again. A terminal read error stays visible.

Lua maps surviving content to preserve the cursor, selection and viewport. Text similarity can help recover a reading position. Only the host's captured target identities can authorize a write.

## Mutations

A selection identifies a file generation, body revision and block position. Status resolves that position against the current body and verifies the target and its owner. This permits paging within a generation while rejecting a stale block or a target that now belongs to another row.

The write preconditions depend on what the reader selected.

- Whole-file staging takes the worktree content current at execution.
- Hunk and line staging preserve the selected raw edits. The writer verifies the index source and rechecks the displayed worktree metadata before writing.
- Discard retains the confirmed target and checks its content fingerprint and ownership.

Stage, unstage and discard resolve a Visual selection to changed lines with the same rule. Staging and unstaging also move the other half of a collapsed extraction. Discard leaves it alone because the confirmation counts only the selected lines.

The worktree journal orders pending writes. Status can display a predicted index while a write is pending. Reconciliation checks the actual outcome before reusing the prediction for subsequent work. Status returns the shared Git write receipt and reconciles discard against the original document and revision. A commit refresh failure has its own diagnostic because Git may have completed the write successfully.

## Mutation admission

The repository store coordinates writes by the resources they can change. An index belongs to one worktree. Shared references belong to the underlying Git storage. An operation waits for earlier operations with overlapping scopes, including those waiting on another resource.

Cancellation requests that a running operation stop. The repository store keeps its scopes reserved while the worker collects Git and reads back affected paths. If the worker cannot complete that read, the store quarantines those scopes. Status reconciles quarantined index and worktree scopes by refreshing the repository state before retrying a mutation.

## Status during concurrent edits

A status listing describes one repository scan. Later files and edits appear on refresh. A change that preserves all sampled metadata can escape detection, so metadata alone cannot establish byte equality. Mutations apply their own checks at execution. External Git processes and editors can still change the checkout after a check.

## Stashes

A stash captures the saved index, tracked worktree and any included new files. Expanding it opens immutable comparisons. The writer verifies the selected reflog position and object identity because another Git client can reorder the list.

For partial transfers the writer prepares both sides with temporary indexes. It saves the stash before removing edits from the checkout and preserves the original stash until a restore succeeds. A later failure can leave both copies reachable.

## Linked worktrees

The picker selects a revision and destination. The [Git backend](git-repositories.md#linked-checkouts) creates and verifies the checkout. Trusted local settings control optional copying and setup. A failed setup leaves the checkout available for a verified retry. Terminal launch follows successful preparation.

Neovim reads WezTerm panes alongside the Git listing to group active checkouts. Confirmation starts a fresh pane read alongside checkout verification. Both must succeed before Neovim reuses an editor or launches one. The picker snapshot never authorizes a switch.

The pickers share an open PR lookup for local and remote rows. They also batch closed and merged PR queries by local branch name. When no open PR matches, local rows show the newest historical PR with the exact original head commit. This recognizes squash merges without relying on ancestry. Pickers share pending requests and reuse results for 60 seconds. Changing the tip invalidates the historical match immediately.

The picker compares the highlighted checkout path with the source checkout, independent of which WezTerm workspaces are active. Selecting the source closes any preview and leaves the editor visible.

For another checkout, the picker sends `worktree_preview` through `repository.status.document`. Status reads the repository and includes pending index changes, then releases admission before returning the snapshot. The preview needs no live document, subscription or watcher. Neovim drops a late reply if the selection or host generation changed and requests the current selection. [Worktree preview](../../lua/forge/views/status/worktree_preview.lua)

The optional PR preview uses the repository and PR number from the matching GitHub result. It replaces the Status preview for that row without changing the checkout that the picker opens.

The standalone [WezTerm module](../../../../../wezterm/forge_worktree.lua) enables native mux access for new panes and owns pane discovery, launch and focus. Older panes use the CLI.

After confirmation, both pickers check live pane directories before closing a worktree workspace. For the current checkout, Forge moves the invoking pane into another open workspace so the editor can complete the Git request. The editor closes the remaining panes by ID through the WezTerm CLI and verifies that the workspace is gone before submitting the confirmed removal. An ambiguous workspace or a failed close stops deletion. A failed Git operation cannot restore closed panes.

In panes configured for the native mux, Neovim sends a random request identifier through the terminal. The WezTerm handler reads and consumes a private request file scoped to the sending pane before taking action. It returns the result by rename so Neovim never reads a partial response. Focus moves on spawn, but Neovim keeps the launch pending until the destination acknowledges startup or the request fails. A failed launch can leave the new pane focused.

## Source documents

Source opens commit messages and About text in the shared source document registry. Git reads the exact commit selected in Status, even if the branch has moved. The same registry serves repository source and saved session diffs. It prepares the document and its view settings, then checks admission, closure and duplicate identity under the registry lock before publishing. A saved diff whose structured comparison falls back to raw text carries its diagnostic from the first publication. [Host composition](../../rust/crates/forge-host/src/host.rs) · [Source documents](../../rust/crates/forge-source-view/src/source_document.rs)

## Diff questions

A discussion captures the selected source when its composer opens. Status checks the displayed file generation and side, then saves those exact bytes through the leased history object store. When the display changes, Status reads the saved object and maps its original ranges to the current source. Each submission records the receiving Harness session and input, then links the admitted exchange. Replies occupy their submission slots even when they arrive out of order. [Discussion requests](../../rust/crates/forge-status/src/rpc/discussion.rs) · [History object leases](../../rust/crates/forge-history/src/objects.rs)
