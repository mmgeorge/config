# Pull request review

Forge separates three kinds of state. Neovim holds text still being edited. The host saves a local draft and records submitted operations. GitHub owns published changes. A lost response can leave a submission unresolved, so the editor keeps the capture until the [GitHub service](github-and-review.md#remote-mutations) can establish what happened.

## Comparing a file

Review compares the pinned base and head. An extracted helper can cause syntax alignment to classify a line as removed even when GitHub treats it as context. That distinction determines which side can receive an inline comment.

When the published patch validates against both sources, Forge checks its removed and added line numbers against the syntax-aware comparison. If they disagree, Forge uses a line comparison when it matches GitHub. If neither matches, Forge keeps the syntax-aware display and suppresses comment targets outside the published changes. Without a validated patch, Forge uses the local comparison.

## Creating a pull request

The review service prepares the form from the local repository. The earliest commit in the selected range supplies the initial title, and the workspace template supplies the body when present. The host pins the selected base and head, checks for merge conflicts and rejects an empty comparison before pushing. When Neovim submits the form, the review service uses shared GitHub storage to save it under the repository and record its sequence with the creation request. Settlement restores the captured form unless a newer form has been saved. [Creation drafts](../../rust/crates/forge-github/src/draft.rs) · [Remote mutations](github-and-review.md#remote-mutations)

## Lifecycle and fields

Status is a header field, so changing it needs the complete metadata read. When that read fails, the overview shows the section error and read-only fields until a refresh succeeds. The host checks the pull request identity and current state before applying a transition. A satisfied request needs no write. When a transition takes multiple steps, a later rejection can leave a confirmed intermediate state. An unknown outcome calls for observation before another write.

## Review documents

The review service binds a document to a local workspace and a pull request. It can decode a status snapshot supplied by Neovim. When the open request omits the snapshot, the service fetches the editable fields, overview and requested reviewers through its GitHub client. In both cases it restores the saved draft before publishing the document and retains the initial pages for the first header load. Later loads use the captured workspace, including when the service resolves a file or commit against local Git objects. [Review service](../../rust/crates/forge-github/src/documents/service.rs)

Overview opens when the header and description are ready. Files, checks, conversation and commits load independently. Each section keeps its last successful page data if a refresh or continuation fails. A new overview comparison invalidates the file and commit details tied to the previous comparison. [Section loading](../../rust/crates/forge-github/src/documents/service/section.rs)

Picker previews own separate read-only documents until selection. On confirmation, Overview takes over the selected buffer and host document together. An existing editor takes precedence to preserve unsaved work. Moving away or closing the picker releases any preview it still owns.

Code that the parser cannot analyze still renders. The reply that loads a file, commit or walkthrough step carries each distinct failure once as `syntax_diagnostic`, and Neovim shows it as a notice.

Overview shares [issue field editing](github-and-review.md#issue-details-and-metadata) and adds reviewers and a target branch. Entering Review protects remote metadata while the local summary remains editable. The applied presentation controls the editor mode, so a failed transition leaves the visible document and controls consistent.

## Comments

A comment has one identity even when it appears in several places. Each occurrence keeps its own navigation target. Removing a displayed copy leaves the underlying body intact.

For a new conversation comment, Neovim sends the body and parent identity. The host records the operation against the pull request and acknowledges the journal entry after settlement. An identical body alone cannot prove that an uncertain creation succeeded. The editor lets the user choose how to resolve a retained operation. [Conversation publication](../../lua/forge/views/review/document.lua)

The host captures one pending operation per comment. A save confirms only the submitted text, preserving later edits. A conflicting remote update keeps both versions for resolution.

## Batched review

The shared GitHub document draft holds the review summary and inline comments. An issue field save preserves review fields by applying an issue-only update under the draft revision check. A review save can update just the fields it owns, and the revision check rejects a stale update. The review document serializes draft writes and keeps a failed batched review start pending for the next attempt. Viewed progress is tracked separately against raw hunks, so filtering or rearranging display rows cannot change which edits have been reviewed.

Submission freezes a capture against the reviewed head. A stale anchor blocks submission. The shared [mutation service](../../rust/crates/forge-github/src/review_mutation.rs) saves the request before sending it, and the draft stays locked until that record settles. Confirmation clears only the summary and comments in the record, so a comment another document saved meanwhile survives. A rejection, or a failure before anything was sent, unlocks the intact draft. An HTTP client error counts as a rejection because GitHub refused the write. An unknown outcome keeps the lock. The record outlives the host, so a review opened after a restart is locked again. The user settles it by saying whether GitHub has the review, which matters only when the record does not already hold the answer. [Review submission](../../rust/crates/forge-github/src/documents/service/submission.rs)

## Walkthrough

A Harness session can generate an ordered set of local review notes. The host resolves file and symbol references against the pinned comparison. Neovim places cards as their source rows become available. A changed head makes the stored walkthrough stale.

Overview and Review share private discussions. Each thread retains its source revision and Harness exchange. Walkthrough discussions also identify the generated step so replacing the walkthrough cannot silently attach an old reply to new text. Private notes and discussions never enter the GitHub submission.

## Commit details

A commit detail compares the selected commit with its first parent. A root commit has no parent and shows an unavailable state. Expanding a file updates its own range and action targets, preserving the rest of the document.
