# Pull request review

A comment posted twice, or a description overwritten by a stale save, is visible to everyone on the pull request. Forge therefore keeps unsent text in Neovim, sends only explicit captures, and treats a lost response as unknown rather than failed. Lua owns unsent fields and local drafts until the host acknowledges their revisions, and Rust owns submitted state and reconciliation.

[GitHub services](github-and-review.md) covers the remote queue and uncertainty scopes. [Buffers and rendering](buffers-and-rendering.md) covers editable regions.

## Creating a pull request

Forge refreshes the selected base branch from `origin` when configured and stops if that fetch fails. The host prepares draft fields from the pinned base and head. It checks for merge conflicts with `git merge-tree --write-tree --quiet` and compares the merge-base and head trees to reject an empty comparison before push. The merge check can write unreferenced Git objects.

The title is the literal first line of the earliest commit in the pinned base-to-head range. The body is the contents of `.forge/templates/pr.md` in the worktree root, or an empty string if the template is absent. The creation capture retains both fields for confirmation and recovery. GitHub's null body confirms a captured empty body.

## Lifecycle and fields

`github.pull_request` binds each transition to the repository, number, and expected node identity. Rust reads current remote state before choosing at most two writes. Merged PRs reject lifecycle changes, an already satisfied target performs no write, and a proven second-step rejection returns the confirmed intermediate state. After an unknown result, Lua requests exactly one read-only reconciliation and reports the original failure.

Title and body edits are optional fields of the same route. Omitted fields stay unchanged, an empty body clears the description, and blank or multiline titles are rejected. Matching remote text is a confirmed no-op. Otherwise one `updatePullRequest` mutation must confirm identity and the submitted values.

## Review documents

The applied presentation determines the editor mode, buffer name, and bindings.
Acknowledging Start Review opens the local draft but does not rename the Overview
buffer before the diff arrives. A failed render leaves the visible mode unchanged.

Overview shares the [GitHub field editor](github-and-review.md#issue-details-and-metadata) with issues. The PR adds requested reviewers and the target branch. Head uses the same commit summary formatter as Status and keeps the full commit identity. The active review protects remote metadata and saves the local summary independently. Starting a review with unsaved fields offers save, discard and cancel.

The GitHub review and PR pickers open a temporary review document for the selected row.
They share the editor's header loader and render Overview at the preview width.
The first snapshot shows the description while the sections load. Lua closes the
host document after the final snapshot or when selection moves away. The preview
replica stays outside the retained editor cache, so selection never replaces local edits.

PR and commit gap controls address their retained file through the document's
internal target map. The published control has no comment or viewed target.
Splitting the bounding edits between Viewed and Unviewed removes their shared
control. Expanding the remaining controls only updates the local projection.

`forge-github-review` owns PR drafts, comments, threads, diffs and review submission. Its `ReviewService` holds at most 64 open PR documents and admits at most 32 asynchronous jobs, using the `GithubService` queue for every remote operation. Each `ReviewDocument` owns a `forge_buffer::edit::EditStore` of accepted field text and saved baselines. A region edit carries document, region, revision, and sequence identities, and a stale edit leaves the field unchanged. Document identities include a service UUID, so a request from an old host cannot reach a replacement host's document.

Typing sends no request. PR Markdown presents CRLF and LF as logical line breaks regardless of the editor OS. Reading a field preserves its original text. When saving an edit, Forge retains a uniform CRLF style and trailing empty rows. Edited mixed-ending fields use the editor's LF separators. Confirmation advances only the submitted baseline, so text typed after the capture stays dirty. An unknown outcome holds later publication until `github.review.document.reconcile` reads remote truth, and a failed observation keeps the capture and offers retry through `gR`. Lua runs one active publication and keeps at most one queued explicit action.

Rust uses the shared Markdown renderer for read-only descriptions, conversation bodies, review summaries, and threads. Thread bodies use the transcript's soft-wrap projection. Their visible link labels carry target ranges that the review document resolves using the captured destination. Editable description and comment fields keep their authored rows, so a styled preview leaves the save capture's delimiters and URLs intact. The description block carries only tree-sitter highlights. `forge.description_markdown` draws it as rendered Markdown from fresh `markdown.source_style` results, so the rendering follows local typing, and the cursor row shows its source.

Opening a PR keeps the current buffer until the title, metadata, and description are ready. If the invoking window pins its buffer, Lua opens or focuses a dedicated review tab without changing the pin or replacing that buffer. Closing the review closes its dedicated tab if no other windows share it. Files, checks, conversation, and commits load concurrently after the first display, and a failed section shows its diagnostic without hiding the others. Lua keeps at most eight PR documents with their buffers. Reopening shows retained text immediately, follows the same window placement rule, and refreshes clean fields while keeping local edits.

A PR open can start the local Forge host without opening a Harness session. If no host was running when Lua requested the document, it captures the serving generation when the transport delivers the reply. Lua still rejects the reply if that generation changes before the editor applies it.

Diff workers prepare owned blocks and transfer them into the canonical document. Each retained file records its published block count and keeps prepared rows when its heading is unavailable. A full reflow captures those rows or reads the published range from the document. This preserves expanded files and their action targets across section or width changes.

After thread placement, both PR modes use the same source-row painter as Status and Plan Review. Diff backgrounds and conceal marks follow visible source rows through reflow.

Commentable PR files use the line matcher. GitHub interprets inline targets against its patch for the reviewed revision. A declaration comparison could display a moved line as a removal and offer a left-side target where the remote patch treats that line as context. Changing the PR matcher would require validating the side and line of each target against that revision's remote patch.

The host checks that a picker save captures only the named region. A reviewer selection validates and submits only reviewer changes. Other pickers use the header mutation with the selected field's baseline. A document-wide save validates reviewers before the first field write. GitHub has no reviewer-operation identity, so recovery closes the unknown operation after observing the current reviewer set.

## Comments

The PR adapter uses the same boxed thread presentation as Status and Plan Review.
Cursor movement selects the comment for commands while keeping the card at its
rendered width. An explicit edit opens the authored text in the shared composer.
When a conversation already contains the GitHub node, Rust keeps the imported
comment's editable state without inserting a second body. Lua refreshes the
conversation after GitHub confirms an edit or deletion. A deleted comment
retains its identity and no longer counts as an unsynced edit.

`CommentStore` gives each comment or draft a stable `CommentId`, and each displayed copy a separate `CommentOccurrenceId`. Focus selects exactly one occurrence, and removing an occurrence never discards its body or reply draft.

A remote update that differs from local text keeps a conflict candidate beside the local text and baseline, and the user resolves it with KeepLocal or TakeRemote. Pending saves reject refreshes, and unresolved conflicts reject saves.

A save captures create, edit, reply, or delete intent, and one pending operation per comment prevents repeated posting. Edit and delete read the remote owner first and require its exact node, database identity, and PR-scoped URL. Creation verifies the parent PR, and confirmation requires the echoed receipt, the expected subject, viewer ownership, and the exact body.

A lost creation response stays unresolved, because neither an absent comment nor a matching body proves what happened. The `gR` picker offers remote observation, a linked confirmed comment ID, not-dispatched rejection, or close-unknown.

Browser actions resolve an explicit comment occurrence or source anchor, so adjacent code never inherits a nearby comment URL.

## Batched review

A `ReviewDocument` displays Overview or the files under review. Start Review replaces the Overview rows with a PR, Base, Head, and GitHub draft header above the Viewed and Unviewed changes. The draft row counts only GitHub-bound comments and replies. The shared diff commands, source-row painter, folds, and private discussion cards work against the PR document's pinned base and head rather than local worktree sources. Viewed marks update the local draft, not GitHub.

The Start Review mapping stays active in editable Overview fields. The host returns the current summary and viewed progress if it has already restored the review. Entering Batched mode switches to the review command set.

The draft stores hunk progress and its comparison under the top-level `review_progress_v2` key, separate from the batched summary and comments. A draft with only legacy viewed markers opens with no changes marked viewed. A malformed current-format marker is an error, not a reason to overwrite the draft.

Batched review uses the same file, raw-hunk, and changed-line targeting and section projection as PlanReview. The editor captures the blocks under the cursor or Visual selection, not the path of the last file opened. When a file appears in both sections the service retains its unsplit source body for pagination and reflow. Section pagination and loading state stay on the Unviewed section.

The host owns the local review draft: the summary, draft inline comments, and replies to published threads. `github.review.document.batch.draft.apply` saves the summary, upserts one comment or reply, or deletes one draft. Lua sends the draft revision it last saw, a SHA-256 of the stored summary, draft comments, and retained submission identity, so it survives host restarts and ignores viewed progress, PR metadata, published comments, and walkthroughs. The host checks that revision under the draft-file lock, writes only the authored fields, and changes its in-memory draft only after the write commits. A stale revision returns `conflict` with the stored draft, and the composer or summary keeps its unsaved text. Draft comments are not editable buffer regions: Review draws them as boxed cards from the materialization's `draft`.

Every writer of `review.json` replaces only the fields it owns. The shared draft envelope owns creation, issue, and recovery data. The review editor supplies `ReviewFields` for PR data, preserving the difference between an omitted field and a null that clears an earlier value. The issue editor uses the same review schema because an issue and a PR at the same repository number share the file. Writes retain all known fields and discard unrecognized top-level keys. PR fields and published comments, the authored draft, and viewed progress each write through `DraftStore::update`, which reads, validates, and publishes under the repository lease and draft-file lock, and `native_comments` merges entry by entry so a published-comment settlement cannot erase a draft.

Private AI threads live in `threads.json` beside `review.json`. The host
resolves the store by PR identity and retains the base and head reviewed by
each thread. The editor sends `A` to the active Harness session and records
the exchange reference in the thread. GitHub comments and their drafts stay
in `review.json` and use the existing publish lifecycle.

Overview posts top-level conversation comments. Its Reply action and activating an inline comment target enter Review and open the shared composer. `cc` opens the separate final comment editor. `Ctrl-S` saves the summary through the local draft operation, not a GitHub mutation. The verdict commands confirm a specific public draft before submitting it. Private discussions use a different store and never enter that capture.

Submission sends the verdict, the latest summary text, and the observed revision. The host waits for earlier draft writes, builds one `ReviewSubmit` capture from the committed draft pinned to the retained PR head, and writes the capture before any GitHub call. Drafts anchored to another head block submission as `stale_anchor`; a close-unknown requires a fresh Overview read first. The capture freezes the draft through its own `submission_running` state rather than the PR field `saving` flag.

A submission with replies creates a private pending GitHub review, attaches its replies, and verifies the exact comment and reply membership before publishing. The host verifies the pull request, head, and actor before submission. The initial response and `gB` settle through the same path: a confirmed review clears the summary and draft comments, a proven rejection unlocks the intact draft, and an unknown outcome keeps it frozen. The stored draft commits before the journal is acknowledged. If GitHub confirmed but the local write failed, the delivery reports `settlement_failed`, and the next `batch.begin` retries settlement from the journal; a committed settlement whose acknowledgement failed is acknowledged only after the stored draft no longer names the operation. If the outcome is unknown, `gB` can link the published review after checking its membership. After an explicit close of the unknown outcome, submitting the same capture can resume its private pending review once GitHub proves which replies already belong to it.

Overview adds Projects and each assigned project's inputs to the local comment
projection after Activity. The host owns the underlying source positions.
These inputs share the issue editor's pickers and save by project item ID.

`E` opens a prefilled composer for an authored GitHub comment in Overview or
a saved draft in Review. Confirming in Overview submits only that comment.
`C` in Overview creates a top-level comment through the shared conversation
check and durable mutation queue. For a conversation or thread edit, Overview
keeps the posted block visible until the Markdown renderer returns the new
rows and highlights. Each preview row points back to the same comment, so
reopening the composer or saving uses the complete authored Markdown even
when the rendered row count changes. Review updates the draft for later submission.
GitHub cards opt into per-message folding. For conversation and review thread
blocks, the heading and body share the host's message fold. Lua maps the
collapsed `...` row back to the body for navigation and excludes it from
editable ranges. AI discussions fold as a unit and keep their separate
input and storage.

Picker previews use the Overview comment projection for both the initial header and later sections. The read-only description resolves its physical rows after the projection inserts project inputs. The reference renderer reads the projected field ranges to show cached issue and PR titles. Editing guards and draft capture belong to the opened document.

## Walkthrough

A PR overview and its batched review share the same local AI discussions. Their
thread store belongs to the GitHub host, repository, and PR number. Each source
anchor also records the base and head it was written against. `A` opens a local
discussion on a diff line or walkthrough card and sends to the active Harness
session with that session's model and permissions. In the editable description,
the local `A` mapping uses the same line insertion as `o`. Forge retains the
generated walkthrough as the opening card and includes its text with the first prompt.
The anchor includes the generated walkthrough's content identity and step so
changing the walkthrough cannot attach an old reply to unrelated text.

`C` is bound in the batched review. It selects a GitHub comment anchor from
the published diff, keeping the selected range on a single side. The review's
draft capture reads editable comment regions. Private discussion records live
beside `review.json`, separately from anything Forge sends to GitHub. Each
entry references its own Harness session and exchange. `J` on a private card
archives its thread without changing any linked session or GitHub comment.

The Status view opens local walkthroughs through `forge-walkthrough`. That service reads the local artifact, resolves symbols and builds source excerpts using the shared repository store. It has no GitHub dependency.

A PR walkthrough is an ordered list of review comments that a Harness session writes for one pull request. It reuses the entry shape of a plan's `docs/walkthrough.json`, which is `path`, `symbol`, `title`, and `comment`, and nothing from the larger `.walkthrough.json` artifact that the Status view opens. The cards are local reading aids and never reach GitHub.

Lua runs generation because only Lua knows the active Harness session. `review_document.lua` requests the prompt from `github.review.document.walkthrough.prompt`, queues it in the active session through `prompt_answer.submit`, and sends the answer to `github.review.document.walkthrough.set`. Rust owns the prompt text and all validation, so the authoring rules and the checks that enforce them stay in `forge-github-review/src/service/walkthrough.rs`. A rejected answer returns its diagnostics, and Lua sends them back to the same session at most twice before reporting the rejection.

`walkthrough_set` resolves each entry once, against the source of the published comparison. `ParsedSource::symbols` lists the declarations of the head source, or of the base source for a removed file, and the walkthrough keeps only those a diff hunk touches. `forge_syntax::syntax::resolve_symbol` matches an authored name against them with the rule PlanReview uses: an exact qualified name, otherwise a final segment that names one declaration. An empty symbol comments on the whole file. Resolution needs source, so the host reads every referenced file that is not loaded and returns those rows with the result.

A resolved step stores zero-based source rows: the last row of the signature and the declaration's extent. The stored walkthrough therefore describes exactly one head commit and needs no source to show again. The host writes it under the `walkthrough` key of the pull request's review draft, through the same `review_draft_write` merge the batched review uses, and restores it when the pull request opens. A stored value that this build cannot read is dropped, because a session can write it again. When the comparison's head differs from the stored head, the presentation reports `stale` with no steps.

`ReviewMaterialization.walkthrough` carries the presentation to Lua on every render. Each step adds `scope`, the block identity prefix of its file's diff rows. `review_walkthrough.lua` matches a step's rows against the `source_anchor` metadata of the scoped blocks the buffer holds, and prefers the row that ends the signature, then the innermost declaration heading, then the first hunk that touches the declaration. A step whose file is not loaded has no card. The cards are transient `draft_comments` annotations, which captures and the buffer's modified state leave out, and `review_comments.lua` places them again on every render because loading, presentation, and visibility all change which rows exist.

Navigation selects the step in Lua and asks `github.review.document.walkthrough.reveal` for its rows. The host loads the file and continues its diff until a row or heading inside the declaration is published. Lua then opens the enclosing folds, which are a local projection, and moves the cursor to the card.

## Call changes

An active review can request Call changes through `github.review.document.file.get`.
The read uses the document's captured workspace and the same cached local
merge base and published head as file expansion. Opening a file prepares
only the comparison handle. Expanding Call changes starts analysis against
the two immutable commit trees, independent of the GitHub files page,
the local checkout and the stage-zero index. Unavailable commits surface
the existing local Git diagnostic.

The review owner shares the [Status call graph](status.md#call-changes-in-status-and-branch-comparisons)
implementation and the host's syntax cache. It checks the active review
mode, projection revision and published comparison before and after each
read. A page carries navigation handles only. Removed calls open the merge
base definition and added or unchanged calls open the published head
definition. A new comparison replaces the cached handles on its first read.

## Commit details

Opening an unloaded PR file keeps the heading closed until the first patch
arrives. The editor applies a file patch through the attached comment renderer
so unrelated drafts survive expansion. For a split file the host resolves both placements
against the same document revision and commits their edits together. The editor requests another page
when a continuation enters the visible area or the following window.

Commit detail reads resolve a full SHA to its first parent, and expansion compares those two commits. A root commit shows an explicit unavailable state. `CommitDiffStore` keeps at most 64 records and 16 MiB for reuse, and a larger diff still renders completely from its response.

Commit details retain each file's range and action targets separately. An expansion replaces only the selected file's range. Diff option changes prepare affected files together, then apply their ranges to a staged document before adopting the new options.
