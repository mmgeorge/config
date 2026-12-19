# Buffers and rendering

Forge displays host documents in ordinary Neovim buffers. The Rust host knows which source, edit or action each row represents. Lua knows where the user is reading and what they have typed since the last update. Keeping those responsibilities separate lets a document refresh without losing an unsent draft or redirecting an action to a different row.

## Document ownership

`forge-buffer` represents a document as ordered blocks with text, styles, folds, editable regions and action targets. `forge-markdown` lays out authored text and maps displayed ranges back to the source. Each service owns its document's lifetime and decides which blocks to publish.

Lua keeps a local replica with the applied revision, Neovim change counter and block metadata. The same publication path supports [diffs](diff-presentation.md), [transcripts](timeline.md) and review documents. Each view manages its own focus, windows and navigation.

## Atomic publication

A snapshot establishes a base. A patch describes changes relative to that base. Before applying a patch, Lua checks the document identity, revision, local edits and affected ranges. It commits text and metadata together on the main loop and advances the revision only after both succeed.

A partial Neovim API failure can leave the text and its action targets out of sync. Lua marks the replica invalid and recovers from a complete snapshot. Replacing the host revokes the old owner's authority even if the buffer remains visible during recovery.

A visible transcript allows one synchronization request in flight and combines further notifications into a trailing refresh. A hidden transcript refreshes less often to limit background work. Returning to the tab ends that delay.

## Editable regions

Generated content surrounds regions the user can edit. Lua tracks local draft changes and captures the text for a save or submission. Region revisions let the host distinguish the submitted draft from a newer edit. A delayed reply can acknowledge the submitted version without erasing subsequent typing.

## Folds

Collapsing a section removes its descendants from the visible buffer. Expansion uses the section's identity to recover its content. A document can therefore defer expensive bodies until expansion and retain the reader's choices across layout changes.

## Views

The editor restores the cursor and viewport relative to surviving content after publication. A buffer wipe revokes the replica so pending callbacks cannot act on a replacement. Opening a repository view does not require a Harness session.

## Conventions

Display decorations can represent information absent from the underlying text. A diff gap, for example, carries directions and an extent for expansion. It has no source edit target. Ordinary source selections skip the control.

Shared pickers preserve selection by item identity when asynchronous results reorder the list. A picker can retain its query, drafts and selection while a child editor is open. On return, it restores only identities still present in the current view.

The shared confirmation dialog builds its footer and mappings from the same actions so the keys stay visible while details scroll. The dialog closes before running one callback. The caller owns the selection and checks that it still applies before writing.

## Persistent questions

The session owns questions and answers. The picker presents the current snapshot and saves each confirmed answer independently. Closing the picker leaves required questions pending. Optional arrivals update the count without taking focus. Plan acceptance has a separate submission path.
