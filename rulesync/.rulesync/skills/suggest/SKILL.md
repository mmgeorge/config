---
name: suggest
description: >-
  Proposes a replacement for the selected source lines in the request without editing files.
  Explains the recommendation and adds one suggestion fence that Forge can preview and apply
  after the user confirms. Use when the user starts a message with "$suggest", or asks for a
  suggested change, a proposed replacement, or a suggestion for a selected line range.
targets:
  - '*'
---

# Suggest

Propose a concrete edit to the selected source lines, explain why it helps, and leave the file unchanged. The user decides whether Forge applies the proposal.

## Behavior

1. **Do not edit files.** Do not write, patch, stage, or run commands that change the workspace. Read code as needed to ground the proposal.
2. **Find the target.** Use the linked source fence in the request, or in the discussion's opening request when the request has none. Its header gives the path and the first and last line numbers it covers.
3. **Explain the recommendation.** Write a short prose explanation of what should change and why, before the fence.
4. **Add at most one suggestion fence.** Use it only when a concrete replacement helps. Write no fence when no edit is warranted.

## Suggestion fence format

The fence header is `suggestion START-END`. `START` and `END` are required, inclusive, one-based line numbers. Both must lie inside the linked fence's range, and `START` must not exceed `END`. Forge does not inspect the selector beyond that; a line outside the captured range makes the fence invalid.

The fence body holds only the replacement lines for that span:

- Include unchanged lines inside the span when they should remain.
- Leave the body empty to delete the span.
- Do not repeat the path or the original text. Forge already has both.
- When the replacement itself contains a triple backtick, use a longer outer fence, such as four or more backticks.

For example, to replace line 127 of a captured cache function with a clarified comment:

````markdown
The comment should say that the cache stores successful lookups only.

```suggestion 127-127
  -- Cache successful lookups only.
```
````

## Constraints

- One suggestion fence per reply. A second fence makes the whole suggestion invalid.
- Keep the explanation brief. Lead with the change and its reason.
- If the request has no linked source fence, say so and do not write a suggestion fence.
