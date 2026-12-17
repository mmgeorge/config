# Pin items in Forge diff views

## Use case

When reviewing a large worktree or branch diff, a reviewer may want to set aside a few changed files and return to them after inspecting related changes. Forge lists changed files, but there is no way to pin an entry in the diff itself. The reviewer has to find the same file again by scrolling or searching.

## Requested interface

**Proposed UI syntax:** On a changed-file heading in Status or BranchDiff, open `?` and invoke `Pin / unpin file`. The file moves into a **Pinned** group above the other changed files and shows a pin marker. Invoke the same action again to return it to its normal position.

## Expected behavior

Files start unpinned. A pin stays in effect when the same diff view refreshes. If a filter hides a pinned file, the file stays hidden and shows as pinned again when the filter allows it. A file that no longer has changes does not appear in the pinned group. With no visible pinned files, the view shows no pinned group and keeps its usual ordering.

Pins apply only to changed-file entries in the open diff view. They are not shared across comparisons or worktrees, and they expire when the view closes. Pinning does not change file contents, staging state, or which changes the diff includes. Pinning individual hunks or lines is outside the initial scope.
