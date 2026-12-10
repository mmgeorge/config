# Pull request review

A comment posted twice, or a description overwritten by a stale save, is visible to everyone on the pull request. Forge therefore keeps unsent text in Neovim, sends only explicit captures, and treats a lost response as unknown rather than failed. Lua owns unsent fields and local drafts until the host acknowledges their revisions, and Rust owns submitted state and reconciliation.

[GitHub services](github-and-review.md) covers the remote queue and uncertainty scopes. [Buffers and rendering](buffers-and-rendering.md) covers editable regions.

## Creating a pull request

The workflow pins two commits before generating anything: the selected base branch and the captured head. When `origin` is configured, it fetches only the base branch, and a failed fetch stops creation instead of reusing a stale ref. Git reads and the fetch share a 30-second deadline.

The `context` operation on `repository.generation` compares the merge base of the pinned commits with the head and reads committed objects only, so base-only changes and uncommitted work never enter the prompt. It first runs `git merge-tree --write-tree --quiet`. Exit status 1 returns `conflicts`, and Lua stops before any model request, push, or PR creation. The check changes no branch, index, or working file, although Git can write unreferenced merge objects.

Descriptions use the commit-message formatter, and the `pull_request` operation sends evidence to `HarnessService.background`, so PR and commit generation share a model and conversation. Generation rejects a HEAD that differs from the captured revision. Lua never launches a provider CLI for this. See [Commit messages](commit-messages.md).

## Lifecycle and fields

`github.pull_request` binds each transition to the repository, number, and expected node identity. Rust reads current remote state before choosing at most two writes. Merged PRs reject lifecycle changes, an already satisfied target performs no write, and a proven second-step rejection returns the confirmed intermediate state. After an unknown result, Lua requests exactly one read-only reconciliation and reports the original failure.

Title and body edits are optional fields of the same route. Omitted fields stay unchanged, an empty body clears the description, and blank or multiline titles are rejected. Matching remote text is a confirmed no-op. Otherwise one `updatePullRequest` mutation must confirm identity and the submitted values.

## Review documents

`ReviewService` holds at most 64 open PR documents and admits at most 32 asynchronous jobs, using the `GithubService` queue for every remote operation. Each `ReviewDocument` owns an `EditStore` of accepted field text and saved baselines. A region edit carries document, region, revision, and sequence identities, and a stale edit leaves the field unchanged. Document identities include a service UUID, so a request from an old host cannot reach a replacement host's document.

Typing sends no request. `<C-s>` or `:w` captures the exact native field text as an immutable save, including CR characters and trailing empty rows. Confirmation advances only the submitted baseline, so text typed after the capture stays dirty. An unknown outcome holds later publication until `github.review.document.reconcile` reads remote truth, and a failed observation keeps the capture and offers retry through `gR`. Lua runs one active publication and keeps at most one queued explicit action.

Rust uses the shared Markdown renderer for read-only descriptions, conversation bodies, review summaries, and threads. Thread bodies use the transcript's soft-wrap projection. Their visible link labels carry target ranges that the review document resolves using the captured destination. Editable description and comment fields keep their authored rows, so a styled preview leaves the save capture's delimiters and URLs intact.

Opening a PR keeps the current buffer until the title, metadata, and description are ready. Files, checks, conversation, and commits then load concurrently, and a failed section shows its diagnostic without hiding the others. Lua keeps at most eight PR documents with their buffers. Reopening shows retained text immediately and refreshes clean fields while keeping local edits.

Diff workers prepare owned blocks and transfer them into the canonical document. Each retained file records its published block count and keeps prepared rows when its heading is unavailable. A full reflow captures those rows or reads the published range from the document. This preserves expanded files and their action targets across section or width changes.

Commentable PR files use the line matcher. GitHub interprets inline targets against its patch for the reviewed revision. A declaration comparison could display a moved line as a removal and offer a left-side target where the remote patch treats that line as context. Changing the PR matcher would require validating the side and line of each target against that revision's remote patch.

Rust validates reviewer names before any field write, so a bad reviewer request cannot cause a partial save. GitHub has no reviewer-operation identity, so recovery closes the unknown operation after observing the current reviewer set.

## Comments

`CommentStore` gives each comment or draft a stable `CommentId`, and each displayed copy a separate `CommentOccurrenceId`. Focus selects exactly one occurrence, and removing an occurrence never discards its body or reply draft.

A remote update that differs from local text keeps a conflict candidate beside the local text and baseline, and the user resolves it with KeepLocal or TakeRemote. Pending saves reject refreshes, and unresolved conflicts reject saves.

A save captures create, edit, reply, or delete intent, and one pending operation per comment prevents repeated posting. Edit and delete read the remote owner first and require its exact node, database identity, and PR-scoped URL. Creation verifies the parent PR, and confirmation requires the echoed receipt, the expected subject, viewer ownership, and the exact body.

A lost creation response stays unresolved, because neither an absent comment nor a matching body proves what happened. The `gR` picker offers remote observation, a linked confirmed comment ID, not-dispatched rejection, or close-unknown.

Browser actions resolve an explicit comment occurrence or source anchor, so adjacent code never inherits a nearby comment URL.

## Batched review

A `ReviewDocument` is in `Overview` or `Batched` mode. Batched mode adds an editable summary and viewed progress to the durable review draft. Progress applies to one base and head commit pair. Marking changes reviewed updates the local draft, not GitHub.

The draft stores hunk progress and its comparison under the top-level `review_progress_v2` key, separate from the batched summary and comments. A draft with only legacy viewed markers opens with no changes marked viewed. A malformed current-format marker is an error, not a reason to overwrite the draft.

Batched review uses the same file, raw-hunk, and changed-line targeting and section projection as PlanReview. The editor captures the blocks under the cursor or Visual selection, not the path of the last file opened. When a file appears in both sections the service retains its unsplit source body for pagination and reflow. Section pagination and loading state stay on the Unviewed section.

Saving an inline comment or reply in a batched review updates the local review draft. Submission captures the summary, new inline comments, and replies to existing GitHub threads. The operation ID and complete capture reach durable storage before dispatch.

A submission with replies creates a private pending GitHub review, attaches its replies, and verifies the exact comment and reply membership before publishing. The host verifies the pull request, head, and actor before submission. If the outcome is unknown, `gB` can link the published review after checking its membership. After an explicit close of the unknown outcome, submitting the same capture can resume its private pending review once GitHub proves which replies already belong to it.

## Walkthrough

A PR overview and its batched review share the same local AI discussions. Their
source scope uses the GitHub host, repository, PR number, and base and head
commits in the published comparison. `A` opens a read-only Harness discussion
on a diff line or a walkthrough card. Forge retains the generated walkthrough
as the discussion's opening card and captures its text with the first prompt.
The anchor includes the generated walkthrough's content identity and step so
changing the walkthrough cannot attach an old reply to unrelated text.

`C` is bound in the batched review. It selects a GitHub comment anchor from
the published diff, keeping the selected range on a single side. The review's
draft capture reads editable comment regions. Discussion cards use transient
annotations and their prompts and replies live in Harness.

A walkthrough is an ordered list of review comments that a Harness session writes for one pull request. It reuses the entry shape of a plan's `docs/walkthrough.json`, which is `path`, `symbol`, `title`, and `comment`, and nothing from the larger `.walkthrough.json` artifact that the Status view opens. The cards are local reading aids and never reach GitHub.

Lua runs generation because only Lua knows the active Harness session. `review_document.lua` requests the prompt from `github.review.document.walkthrough.prompt`, queues it in the active session through `prompt_answer.submit`, and sends the answer to `github.review.document.walkthrough.set`. Rust owns the prompt text and all validation, so the authoring rules and the checks that enforce them stay in `forge-review/src/service/walkthrough.rs`. A rejected answer returns its diagnostics, and Lua sends them back to the same session at most twice before reporting the rejection.

`walkthrough_set` resolves each entry once, against the source of the published comparison. `SyntaxHandle::symbols` lists the declarations of the head source, or of the base source for a removed file, and the walkthrough keeps only those a diff hunk touches. `forge_diff::syntax::resolve_symbol` matches an authored name against them with the rule PlanReview uses: an exact qualified name, otherwise a final segment that names one declaration. An empty symbol comments on the whole file. Resolution needs source, so the host reads every referenced file that is not loaded and returns those rows with the result.

A resolved step stores zero-based source rows: the last row of the signature and the declaration's extent. The stored walkthrough therefore describes exactly one head commit and needs no source to show again. The host writes it under the `walkthrough` key of the pull request's review draft, through the same `review_draft_write` merge the batched review uses, and restores it when the pull request opens. A stored value that this build cannot read is dropped, because a session can write it again. When the comparison's head differs from the stored head, the presentation reports `stale` with no steps.

`ReviewMaterialization.walkthrough` carries the presentation to Lua on every render. Each step adds `scope`, the block identity prefix of its file's diff rows. `review_walkthrough.lua` matches a step's rows against the `source_anchor` metadata of the scoped blocks the buffer holds, and prefers the row that ends the signature, then the innermost declaration heading, then the first hunk that touches the declaration. A step whose file is not loaded has no card. The cards are transient `draft_comments` annotations, which captures and the buffer's modified state leave out, and `review_comments.lua` places them again on every render because loading, presentation, and visibility all change which rows exist.

Navigation selects the step in Lua and asks `github.review.document.walkthrough.reveal` for its rows. The host loads the file and continues its diff until a row or heading inside the declaration is published. Lua then opens the enclosing folds, which are a local projection, and moves the cursor to the card.

## Commit details

Commit detail reads resolve a full SHA to its first parent, and expansion compares those two commits. A root commit shows an explicit unavailable state. `CommitDiffStore` keeps at most 64 records and 16 MiB for reuse, and a larger diff still renders completely from its response.

Commit details retain each file's range and action targets separately. An expansion replaces only the selected file's range. Diff option changes prepare affected files together, then apply their ranges to a staged document before adopting the new options.
