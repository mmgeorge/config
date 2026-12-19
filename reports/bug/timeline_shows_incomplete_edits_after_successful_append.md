# Forge timeline shows “Edits · incomplete” after a successful end-of-file edit

## Context

Forge Harness in Neovim on macOS, using a local development build. The affected session used Ask approval mode, full read access and workspace write access. The exact Forge revision and Neovim version are unknown.

## Reproduction

**Unverified minimal reproduction** based on the recorded edit:

1. In a clean Git repository, commit a six-line text file ending in one LF with no trailing blank line.
2. In Forge Harness, use one `apply_patch` operation to change the first line and append a blank line followed by a new block after line 6.
3. Verify that both changes reached the file. Inspect the Edits row in the live timeline before making another edit.

## Observed behavior

The live timeline displayed `Edits · incomplete` without an expandable file summary. The appended content was present in the working file. The session recorded the operation as completed.

Minimal session evidence, in recorded order, with source text omitted:

```text
apply_patch  status=completed
normalized_changes  @@ -1,4 +1,4 @@
                    @@ -5,3 +5,24 @@
```

The second hunk describes three original lines starting at line 5, through line 7. The Git index version had only six lines. The exact pre-edit checkpoint was not independently verified. No inspected diagnostic identified a replay error code.

**Suspected cause:** The recorded patch may count the final LF as an extra empty context line. If the checkpoint matched the index, replay would run out of original lines while checking that hunk. This would explain the incomplete summary, but the failing replay step was not confirmed.

## Expected behavior

For a successful edit against a matching checkpoint, Forge should show an expandable Edits summary containing both changes. A final line terminator should not require an additional blank line in the original file.