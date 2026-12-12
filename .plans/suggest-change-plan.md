# Forge source edit suggestions

## Problem and scope

In ForgeStatus, `C` asks a session to make changes. The selected diff gives the session context, but it does not limit where the session can edit. **Suggest change** is for a different intent: show a possible replacement for part of the selected source and let the user decide whether to apply it.

Start with ForgeStatus discussion cards, but make the suggestion independent of the view that displays it. Source-buffer selections, chat attachments, and PR review can supply the same kind of source context later. Each request targets one contiguous selection in one source file and each reply can propose one contiguous replacement within it. Multi-file patches, disjoint edits, and automatic application are out of scope.

## Request and reply

Forge captures the source identity, the selected range, and its original text. The request shows the agent a numbered excerpt using **actual, one-based source line numbers** from that captured version, not ForgeStatus display rows or selection-relative offsets. In Status, derive the range from the source coordinates behind the diff rows. Do not treat a selection spanning multiple files, source versions, or gaps as one range.

The shared agent prompt briefly points to `$suggest` for proposals rather than edits. The skill describes the reply format and tells the agent to explain its recommendation without editing files. Status attaches the skill and source selection when the user chooses **Suggest change**. In chat, the user can invoke `$suggest` explicitly with a source selection. Without a captured range, the agent can still give advice, but Forge offers nothing to apply. Neither entry point grants the agent write access.

The agent replies with ordinary prose and optionally one `suggestion START-END` fence. Both endpoints are inclusive and required, even for one line or the whole selection. The body contains only the replacement text, preserving indentation and any unchanged lines inside the replacement span that should remain. An empty fence proposes deletion. No fence means no edit.

For example, if the user selects lines 120–145 and only the comment on line 127 needs to change, the agent replies:

````markdown
The comment should say that the cache stores successful lookups only.

```suggestion 127-127
  -- Cache successful lookups only.
```
````

Forge uses the captured text at line 127 to build the diff. The agent sends no path, original text, or patch markers, and the rest of the selected function stays untouched.

## Preview and apply

Forge interprets the fence only in a completed assistant reply to an explicit suggestion request with a captured range. A fence in ordinary chat, streaming output, or a reply without a range remains non-actionable. Reject malformed, reversed, or out-of-range coordinates and replies with multiple suggestion fences rather than guessing the intended edit.

The shared suggestion logic turns the captured old text and proposed replacement into a diff using Forge's existing diff rendering. Status shows it inline in the discussion card alongside the explanation. The card's location and the edit target are separate: a historical review can show the same preview without offering an apply action.

With the cursor on an actionable preview, **Enter** opens `Replace code? [y/N]`. Declining or dismissing the popup leaves the proposal available. On `y`, Forge resolves the captured target again and verifies that the original text still matches exactly, including any unsaved edits in the current buffer. The original line numbers describe the captured version, not necessarily the live location. If the range shifted, apply only if Forge can resolve it unambiguously. If the target is missing, ambiguous, read-only, or changed, leave the preview visible and explain why it cannot be applied.

On a match, Forge replaces just that span in one undoable buffer edit. It does not save or stage the file, and it does not send another agent request. The user can ignore a proposal or request a different revision. A follow-up can propose another replacement against the same captured selection without overwriting earlier replies or applying anything automatically.

## Alternatives and open questions

A dedicated proposal tool would carry structured arguments, but it would also introduce a callable action the agent might invoke outside the intended flow. A gated response fence keeps the reason and replacement in the same reply without exposing a tool. A bare replacement fence would be ambiguous when only one line of a selected function needs to change. An exact before-and-after pair would avoid that ambiguity, but it would repeat text Forge already captured and could match more than once. Explicit source coordinates identify the intended span in the captured version.

The first implementation needs to settle how Forge tracks a range after edits above it and what stays actionable when a thread is reopened. Prefer a preview-only result over guessing a live location. Existing discussion replies stay unchanged unless they have explicit suggestion request context. This proposal does not prescribe a history schema change.
