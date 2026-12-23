# Buffers and rendering

Forge displays host documents in ordinary Neovim buffers. The Rust host knows which source, edit or action each row represents. Lua knows where the user is reading and what they have typed since the last update. Keeping those responsibilities separate lets a document refresh without losing an unsent draft or redirecting an action to a different row.

## Document ownership

`forge-buffer` represents a document as ordered blocks with text, styles, folds, editable regions and action targets. `forge-markdown` lays out authored text and maps displayed ranges back to the source. Each service owns its document's lifetime and decides which blocks to publish.

Lua keeps a local replica with the applied revision, Neovim change counter and block metadata. The same publication path supports [diffs](diff-presentation.md), [transcripts](timeline.md) and review documents. Each view manages its own focus, windows and navigation.

Fragments index fold boundaries before visibility is known. After resolving folds, editable reviews prepare layout and highlight indexes on the visible entries in the active replica. A snapshot can replace these entries independently of the fragment cache. PlanReview reserves whitespace for gutter overlays before placing drafts. GitHub review uses inline gutters. Both map drafts against the current source rows after body updates.

Rust emits Forge style roles and syntax captures. The Neovim adapter links roles such as `ForgeText` and `ForgeMarkdownH1Bg` to local highlight groups at setup and after colorscheme changes. Compact and expanded spans share the same capture lookup.

The editor reports how many cells to leave for text after continuation indentation. Rust limits indentation to the remaining width after insets. Omitting the minimum disables continuation indentation. Neovim derives the minimum from each window's break indent options.

## Atomic publication

A snapshot establishes a base. A patch describes changes relative to that base. To bound retained patch history without serializing each patch to JSON, `OpenPresentation::retain_patch` estimates wire size in O(1) per edit via `estimate_patch_bytes`, summing inserted text lengths and fixed per-edit overheads before evicting older patches or falling back to a snapshot.

Before applying a patch, `buffer.lua` checks the document identity, revision, local edits, base row count, and base block count in a single `preflight` pass (`keep_sequence = true`) without deep-copying block metadata or running `change_sequence` twice. Normal streaming patches write exact descending row ranges directly with `nvim_buf_set_text` and `nvim_buf_set_lines`, skipping `vim.text.diff` (which remains reserved for whole-buffer replacements such as editable-region restores). Lua commits text and metadata together on the main loop and advances the revision only after both succeed.

A partial Neovim API failure can leave the text and its action targets out of sync. Lua marks the replica invalid and recovers from a complete snapshot. Replacing the host revokes the old owner's authority even if the buffer remains visible during recovery.

A visible transcript allows one synchronization request in flight and combines further notifications into a trailing refresh. A hidden transcript refreshes less often to limit background work. Returning to the tab ends that delay. In `SessionPresentation::sync`, the host returns `status: Option<BufferSnapshot>`, omitting the status snapshot when the client already holds the current status revision unless a full transcript snapshot is sent. `StatusView` composes its split directly from the latest status snapshot via `status_hint.lua` rather than keeping a hidden native buffer replica or scheduling timer-driven `sync` refreshes.

## Live elapsed clocks

Running elapsed-time and countdown labels tick locally in Lua without rewriting Rust document text or issuing clock-timer RPCs. For active headings, tools, tool groups, checks, and child agent rows, Rust attaches `LiveClock` metadata to `BlockMetadata.clocks` with the block-relative row, byte column, start timestamp or countdown deadline, accumulated base milliseconds, prefix, suffix, optional width, and highlight capture.

In transcript buffers, `buffer.lua` installs each clock as a `virt_text_pos = "inline"` extmark and refreshes visible clocks every second on `forge.infra.render_loop`. In the status split, `status_hint.lua` maps block clocks onto composed rows (reserving display cells before clipping inline thought previews) and `status_view.lua` updates changed clock labels as `inline` extmarks on the shared `render_loop` timer. Because clocks live in virtual text, Rust's document text and byte offsets stay unchanged, and unattended sessions generate zero clock-driven `sync` traffic. When work settles, Rust drops the `LiveClock` entry and writes the static final duration into the settled block text.

## Editable regions

Generated content surrounds regions the user can edit. Lua tracks local draft changes and captures the text for a save or submission. Region revisions let the host distinguish the submitted draft from a newer edit. A delayed reply can acknowledge the submitted version without erasing subsequent typing.

## Folds

Collapsing a section removes its descendants from the visible buffer. Expansion uses the section's identity to recover its content. A document can therefore defer expensive bodies until expansion and retain the reader's choices across layout changes.

## Views

The editor restores the cursor and viewport relative to surviving content after publication. Diff views capture each visible cursor's screen row just before changing the buffer. After resolving the new position, the shared buffer code corrects for changes in display height from wrapping and virtual rows. Status supplies a different anchor when a Git action removes or moves the selected change.

A buffer wipe revokes the replica so pending callbacks cannot act on a replacement. Opening a repository view does not require a Harness session.

## Conventions

Display decorations can represent information absent from the underlying text. A diff gap, for example, carries directions and an extent for expansion. It has no source edit target. Ordinary source selections skip the control.

Shared pickers preserve selection by item identity when asynchronous results reorder the list. A picker can retain its query, drafts and selection while a child editor is open. On return, it restores only identities still present in the current view.

The shared confirmation dialog builds its footer and mappings from the same actions so the keys stay visible while details scroll. The dialog closes before running one callback. The caller owns the selection and checks that it still applies before writing.

## Persistent questions

The session owns questions and answers. The picker presents the current snapshot and saves each confirmed answer independently. Closing the picker leaves required questions pending. Optional arrivals update the count without taking focus. Plan acceptance has a separate submission path.
