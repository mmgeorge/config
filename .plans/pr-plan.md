# Keep GitHub review drafts local until submission

## User workflow

Keep one durable review draft per GitHub host, repository, and PR number. Opening the PR and entering Review resumes that draft. Drafts for different PRs remain independent.

- In **Review**, `C` opens the shared composer on a diff selection or an existing GitHub thread. Saving the composer writes the comment or reply to the local draft. `C` on a saved draft comment reopens it, and `J` removes it locally. Draft cards use the shared boxed thread presentation.
- `Ctrl+S` and `:w` save the review summary locally. Typing stays in the editor until an explicit save or submission. Keep the latest unsaved summary when switching to Overview and back in the same editor. Save it to survive an editor restart.
- In **Overview**, keep editing the PR title, description, and reviewers, and keep editing or deleting your published GitHub comments. A **Reply** action on a published thread opens the local draft composer in Review at that thread. Review displays PR metadata and published comments as read-only.
- `cc` is the publication action. Choosing a verdict captures the latest summary and all saved draft comments and replies. Once the host durably records that attempt, freeze the submitted draft until its outcome is settled. Other PRs remain editable.

## Local ownership and persistence

- Give the Rust review service one local draft update path for saving the summary, upserting a comment or reply, and deleting a draft comment. Add a typed `github.review.document.batch.draft.apply` request that takes the document, the last observed draft revision, and the operation. Return the committed draft revision and the saved state. Reuse the existing comment identities, anchors, edit validation, and shared composer.
- Keep `review.json` and its existing serialized layout. Use the existing draft-file lock and atomic publication. Read, validate, and update the owned records while holding that lock. A stale editor must receive a conflict and retain its text. Publish an acknowledgement and update the visible card only after the write succeeds. A failed save leaves the composer or summary editable and the last durable draft intact.
- Derive the draft revision from durable authored content and submission state so the check works across host restarts. Apply viewed-progress updates through the same local storage boundary while keeping them independent of the authored revision. PR metadata, published-comment settlement, and walkthrough writes must preserve the draft fields they do not own.
- Load the draft and its submission state on open, refresh, and host rebind. Treat the host’s committed list as authoritative for saved draft cards. Keep unsaved editor text separately. A confirmed deletion or submission removes the affected cards on the next publication, including after a reopen. Preserve comments whose source rows are unavailable. Surface stale anchors at submission and keep the saved text available for review or removal.
- Preserve existing drafts, reply targets, summary text, viewed progress, and recovery records. Keep the current file path and persisted compatibility version. Update the Lua and Rust wire contracts together.

## Submission and recovery

- On verdict confirmation, finish any earlier local draft write, apply the latest summary, validate the draft revision and source targets, and durably record one immutable submission capture. Pin it to the retained PR head. Keep the current requirement for at least one inline comment or reply. A failure to persist the capture leaves the draft editable and makes zero GitHub writes.
- Reuse the current GitHub submission paths. A batch with new inline comments uses one review write. A batch with replies creates or resumes a verified pending review, attaches replies, verifies its membership, and publishes it. GitHub’s remote queue still serializes writes for the PR. An unrelated unresolved mutation can block publication while local draft saves continue.
- Expose the retained submission ID and outcome to the editor on open and refresh. Use the same settlement path for the initial response and `gB` recovery. A confirmed outcome clears the submitted summary and draft comments. A proven rejection unlocks the intact draft and reports the reason. An uncertain outcome keeps the exact draft frozen and exposes recovery immediately, including after restarting Forge.
- Make settlement safe to retry. Persist the local result before acknowledging the remote journal. If GitHub confirmed publication and the local write fails, report that distinction and retry local settlement from the receipt. If the draft commit succeeds and journal acknowledgement fails, resume acknowledgement without clearing any newer draft. Keep verified review linking and explicit close-unknown recovery. Closing as unknown keeps the draft and requires a fresh GitHub observation before another submission.

## Code to remove

- Remove immediate creation of inline comments and replies from PR Overview, including the inline editor path that creates an empty draft before typing. Route every new comment and reply through the shared composer and local draft request. Delete the old native creation commands and mutation branches once their callers are gone. Preserve the ability to resolve already-journaled operations.
- Remove local-draft handling from the published-comment save pipeline. Delete the mode checks that decide whether `SaveDraft` writes locally or posts to GitHub, the editor queue branches for local draft saves, and the duplicated draft capture used to create comments during submission. Keep the published-comment edit, delete, and recovery paths.
- Replace the editor’s parallel draft representations with one projection of the committed host draft and one unsaved editor capture. Remove draft-specific numeric focus tracking and native editable comment rows where the shared composer replaces them. Give submission its own state so it no longer shares the generic PR save flag.

## Verification

- Use mock GitHub calls to prove that starting a review, editing and saving the summary, saving or deleting comments and replies, and recording viewed progress make zero remote writes. Reopen the draft and verify saved text, anchors, and reply targets. Cover stale revisions and write failure without losing editor text.
- Verify that `cc` captures the latest unsaved summary along with saved draft comments, uses one review write for new inline comments, and stages existing-thread replies only after submission starts. Cover changed PR heads, unrelated mutation conflicts, definitive rejection, and uncertain outcomes.
- Exercise restart recovery with prepared, uncertain, confirmed, and rejected journal records. Verify that `gB` can reach the restored attempt, a frozen draft rejects edits, another PR remains editable, and settlement retries never submit the batch twice.
- Drive the actual editor commands in integration tests. Cover Overview-to-Review reply routing, local save keys, stable card width on cursor movement, preservation of an unsaved summary across view switches, disappearance of submitted cards, and continued editing and deletion of published comments in Overview.
- Update the command and architecture docs, protocol contract, and affected recorded fixtures. Run the targeted Rust and Lua suites, then build Forge once for the final host-backed checks.
