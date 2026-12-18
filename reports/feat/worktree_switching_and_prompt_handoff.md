# Switch between Git worktrees and move Harness drafts into new worktrees

## Use case

When I have multiple checkouts of a repository open, I want to use ForgeStatus to jump back to the editor I already have open for another worktree. Today the worktree picker requires Forge’s `.bare` layout, so it does not open from a standard Git checkout even when that repository already has linked worktrees. When I decide an unsent Harness prompt needs an isolated checkout, I also want to create the worktree and continue editing the draft there without copying it by hand or sending it from the wrong checkout.

## Requested interface

Keep the existing **Open worktree** picker in ForgeStatus available from both standard Git checkouts and `.bare` layouts. Show the current checkout and distinguish worktrees already open in WezTerm when that integration is available. Selecting an open worktree focuses its existing editor instead of opening a duplicate.

Add a Harness command that opens the worktree creation flow and carries the current unsent prompt to the destination.

**Proposed syntax:** With an unsent draft in Harness, run `/worktree`. Choose a base and enter `docs-refresh` as the new branch name. Forge creates the worktree, opens and focuses it, and shows the draft there ready to edit, without sending it.

## Expected behavior

- **Open an existing worktree.** The picker lists existing checkouts of the current repository, including its primary checkout when it has one. Opening or switching does not create a branch or worktree. If WezTerm focus is unavailable, the picker still opens and Forge makes clear how to open or reach the selected checkout without claiming it switched focus.
- **Create a worktree and move the draft.** `/worktree` uses the existing creation eligibility and base-selection defaults. The `.bare` requirement can remain for creation, but it does not block listing or opening existing checkouts. If creation is unavailable, Forge explains why before changing anything. After a successful handoff, the destination draft retains the text and selected attachments, sources, and skills. When the user sends it, Harness uses the new checkout. The command does not move conversation history, running turns, or uncommitted changes.
- **Keep the origin recoverable.** Leave the original tab open by default. If Forge offers to close it, make that opt-in and only close it after the draft is available in the destination, without discarding unsaved edits. Cancelling or failing before handoff leaves the original draft and tab intact. If the worktree was created but the destination could not open, report that it exists rather than silently deleting it or retrying creation.