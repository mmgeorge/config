# Jump to comment blocks from a shared Forge picker

## Problem

When comments are spread across files or hunks, it takes scrolling to find a specific block. The same navigation need comes up in `ForgeStatus`, pull request review, plan review, and any other Forge view that displays comment blocks.

## Proposal

Add a common **Jump to comment** action that opens a searchable picker scoped to the current view. List one entry per comment block, with a short text preview and a location label such as the file and line range when available. As the highlight moves up or down, reveal blocks with live anchors in the file or review view without taking focus from the picker, like `/fork-at`. Confirming a live entry leaves the view focused on that block. Cancelling restores the original view and cursor.

Label each comment block **Active**, **Archived**, or **Resolved**, and let the user filter by any of those states or see **All**. Active blocks stay in the normal review flow. **Archived** means someone set the block aside. **Resolved** means the feedback was addressed. Both remain readable in the picker, and selecting either does not reactivate it.

Track anchor availability separately from review state. A diff anchor can disappear after feedback is addressed, but losing the anchor does not by itself resolve the block. When the user highlights an entry with no live anchor, render the saved comment block and any retained diff context directly above the picker. The preview follows the highlight without jumping in the file or requiring confirmation.

Provide an explicit **Archive** action for the highlighted active block without closing the picker. Once archiving succeeds, refresh the entry's label in **All** or remove it from **Active** and preview the next available entry. If archiving fails, report the error and keep the entry unchanged. Cancelling the picker restores navigation, not archive actions that already succeeded.

Share the picker, actions, and help text across views. Each view supplies the blocks and their states in its scope and handles reveal and archive requests. Address each block by its block or thread identity rather than by the displayed row number, so a redraw cannot redirect a preview or archive action to the wrong comment. If the block itself is no longer available, report that instead of acting on a nearby row.

The picker complements existing navigation. Selecting a block does not edit, archive, or resolve it.

## Session ownership

Save blocks that are not ready to send as drafts on the active Forge session, rather than in a view or on a diff hunk. Closing the view or reopening the same session restores those drafts. Switching sessions shows the drafts owned by the selected session. Keep readiness separate from review state so an unsent draft can be **Active** without being sent or published.

Save the block's identity, text, review state, and original anchor context independently of the current diff. The picker can then show a saved block even after its anchor disappears. Publishing remains an explicit action. The proposal leaves the storage schema and the ownership of published blocks open.
