# Forge diff shows a one-line replacement on two rows

## Context

This is a display issue in Forge’s diff view. The reported example shows a one-line replacement between unchanged lines. The affected Forge and Neovim versions, exact diff view, and display settings are unknown.

## Reproduction

Suggested steps, not independently verified:

1. In a disposable Git repository, commit a three-line text file containing `before`, `color = blue`, and `after` on separate lines.
2. Change only the middle line to `color = green`.
3. Open the file’s diff in Forge and inspect how it displays the replacement.

## Observed behavior

In the reported example, Forge shows the old line on a `-` row with only the old line number, then shows the replacement on a separate `+` row with only the new line number. The unchanged lines above and below each occupy one row with both line numbers. This behavior is reporter-observed and has not been independently reproduced. The cause is unknown.

## Expected behavior

Merge the corresponding deletion and addition into one displayed replacement row with both old and new line numbers. Make the removed and inserted text distinguishable within that row. This is a presentation change only and should not alter the underlying Git diff.
