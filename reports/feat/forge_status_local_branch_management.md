# Manage local Git branches from ForgeStatus

## Use case

When reviewing changes in `:ForgeStatus`, I want to switch to another local branch, rename a topic branch, or remove a merged branch without leaving the view. ForgeStatus can create a branch and open an existing worktree, but opening another worktree is not the same as switching branches in the current checkout. Switching, renaming, and deleting local branches still require leaving the Status workflow.

## Requested interface

Add a searchable **Branches** picker to ForgeStatus. List local branches for the repository shown in Status, mark the current branch and any branches checked out in other worktrees, and expose **Switch**, **Rename**, and **Delete** for the selected branch. Keep the existing branch creation and worktree actions available.

**Proposed syntax (UI example):** In `:ForgeStatus`, open **Branches**, search for `docs-refresh`, and choose **Switch**. Status stays open on the same checkout and shows `docs-refresh` as the current branch.

## Expected behavior

Opening or searching the picker does not change repository state. After a successful action, ForgeStatus refreshes the current branch, branch list, and working changes without requiring the user to reopen the view.

- **Switch** changes branches in the current checkout. If switching would overwrite staged or unstaged changes or untracked files, or if the target is checked out in another worktree, ForgeStatus reports the reason and leaves the checkout unchanged. It does not stash or discard changes automatically.
- **Rename** prompts for the new name and rejects invalid or duplicate names without replacing an existing branch. Renaming the current branch updates its name in Status without switching commits.
- **Delete** names the target in a confirmation prompt. It refuses to delete a branch checked out in any worktree or one that Git would reject without forcing. Cancelling leaves the branch intact.

These actions are local to the repository shown in ForgeStatus. They do not fetch, push, change remote branches, or create or remove worktrees. Force operations are out of scope.