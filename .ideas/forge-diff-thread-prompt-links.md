# Show diff thread context in Forge prompts

## Problem

A prompt sent from a diff comment can carry a selected hunk and an earlier question and answer. The timeline can still read as just `Why this change?` or `Fix this.`, leaving the reader to guess what the model saw or where the comment originated.

## Goals and scope

Make comment-originated prompts recognizable without expanding them. Let the reader jump to the original comment and inspect the context sent with the prompt. Leave ordinary chat prompts unchanged. This is a timeline and navigation feature, not a change to the prompt text sent to the model.

## Proposal

Render a compact source reference next to the comment text:

```text
@thread(diff:FeatureLayerParquet.ts:242-244) Why this change?
```

Pressing `.` or `Enter` on the reference opens the diff and focuses the original comment, not just the source file. Use the thread ID to resolve the target. The displayed path and line range describe the original selection, so they remain useful even when the live hunk moves.

An expandable section shows the context that accompanied the prompt: the captured diff excerpt and, when attached, the earlier question and answer. Keep that snapshot separate from the current diff so the reader can tell what the model saw at send time.

## Alternatives and failure cases

A file-and-line link is simpler, but it can land on the wrong hunk after edits and cannot focus the original comment. Showing the full context inline makes it visible without a keypress, but it interrupts the conversation with diffs that the reader may not need.

If the original thread or diff is unavailable, say so and leave the captured context readable when it was retained. Older exchanges without captured context still show their original prompt text. Do not reconstruct missing context from the current worktree.
