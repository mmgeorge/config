# Forge inline thread overhaul

## Interaction

ForgeStatus, Plan Review, and PR Review share [inline comment rendering](../nvim/lua/forge/draft_comments.lua). Give each discussion an opening message, a source anchor, and ordered replies. `A` opens a read-only agent discussion. ForgeStatus, Plan Review, and a started PR review also bind `C` for change requests or review feedback. Each available action works on a source selection, on a generated walkthrough card before anyone has replied, and within an existing discussion.

`ThreadView` owns placement, folding, focus, and navigation. Opening a composer on a source selection places it at that anchor. Opening it from a card places it beneath that thread. The rendered thread and composer share an outer width, including borders, of 80% of the owning split's usable text width, excluding gutters. When several splits display the same buffer, use 80% of the smallest usable text width so the shared projection fits each split. Recompute the width when those splits change. Opening or closing the composer keeps the thread's width.

## Read-only discussions

Each `AgentThread` owns one durable Harness fork. Status and both PR views require an active Harness session to start a discussion and capture its identity when the composer opens. Plan Review uses the session that owns the plan. First send reserves the source link and starts a native fork using [Harness fork admission](../nvim/contributing/forge/architecture/harness.md#durable-storage). Reopening a discussion resumes its fork. Switching the active session cannot redirect a follow-up.

First send uses the latest forkable committed boundary of the captured session. If Harness cannot use that boundary or the send fails, keep the text and attachments in the composer and show the cause. Retrying the same opening submission reuses any reserved fork and opening input IDs so the attempt creates one discussion.

Harness enforces read-only access throughout the fork's lifetime. The shared agent composer uses the standard popup border and shows **Read-only**, the selected model, and the thinking level when supported. It updates the model and thinking level in place. Omit the write-mode toggle from the inline composer and its help.

The first prompt carries the captured source excerpt. A `WalkthroughThread` starts with the generated card as its read-only head and includes that card with the excerpt. Later prompts continue the fork's conversation with the user's new text and attachments. Visual `A` inside a thread prefills the draft with the selected text as an editable Markdown quote. Asking from an earlier reply continues at the tip of the fork. The fork supplies conversation history, so the view sends the source context once.

`Ctrl+S` sends and closes the composer after Harness accepts the draft. A failed send leaves the draft open. Reopen with `A` to steer a running turn or start a follow-up in the same fork. `Esc` dismisses the composer.

## Change requests and review feedback

Where bound, `C` opens a composer that names its destination. In Status and Plan Review, a source selection supplies the excerpt, a walkthrough head adds the generated comment, and invoking `C` from a reply includes the discussion through that message as context for the request.

- **ForgeStatus.** Open **Request changes** for the originating session, or the active session when starting from a bare diff. On confirmation, send the authored request and its context as a new exchange under that session's ordinary permissions. If the agent is busy, queue it. Link the exchange from the Status thread.
- **Plan Review.** Save the authored feedback and its source and discussion context for the existing plan review submission flow. A successful draft save closes the composer and leaves the feedback visible.
- **PR Overview.** `A` opens a local AI thread, including on walkthrough cards. Forge leaves `C` unbound throughout Overview.
- **PR Review.** `A` opens the same local AI thread composer. `C` composes a GitHub review thread at the selected diff anchor, or a reply in the selected GitHub thread. Saving keeps the reviewer's authored comment in the pending review. Submitting the review publishes it to GitHub. The submission includes only GitHub review drafts and the review summary. All AI prompts, answers, and walkthrough discussion stay in Forge, including when they share the same anchor.

## Timeline navigation and restoration

`Enter` on a rendered prompt or response opens its timeline entry in the fork where it ran. Resolve each target by session and entry identity. Several steers may share one eventual response, which appears once. Unsent drafts and walkthrough heads without a recorded entry have no jump target. The composer keeps its own editing bindings.

Retain the association between the source anchor, fork, and opening input so the view can restore the inline discussion. Status attaches a thread only when its original worktree and base match and its saved anchor resolves uniquely. Staging or unstaging an intact hunk preserves the match. A committed, discarded, rewritten, or ambiguous hunk leaves the fork in history with its captured opening context. If the same anchor returns in the original scope, restore the card. Walkthrough discussions follow the same rule using the original walkthrough version and step.

Diff cards show the file's basename and captured line or range in the header. Plan Review cards show the rendered plan line or range. Walkthrough cards keep their step title. The saved range supplies the header while the placement anchor determines where the card restores.

List sent inline discussion forks in the existing Harness session picker with their original source label. This gives the user a way to open the read-only discussion after its source disappears. The saved anchor and excerpt refer to the original source. A new comparison receives its own threads.

Restored inline AI threads start collapsed. On open or a change of source scope, load the thread links and match them as source rows arrive. Render the collapsed card from its link. Refreshes preserve the fold choices made in the open view.

On expansion, batch-read the fork's saved exchanges from the opening input onward under one SQLite snapshot. Each completed exchange displays its opening prompt and the response selected by `exchange_summary.response_stream_id`. Read those bodies by identity from their owning rows and use the same identities for timeline jumps. The active exchange shows the fork's resident Harness status inside the card. Status refreshes read from memory. A detached or interrupted exchange without a saved answer shows its original prompt and **Interrupted**. This projection needs no turn IDs or reads from the event log. Individual steers and activity remain available in the full timeline. An explicit handoff through `C` reads the additional discussion context it needs.

## Proposed storage ownership

Unsubmitted composer text lives in the editor. Confirming an action saves it with the component that will deliver or reopen it.

- **Local AI discussions (`A` in every view).** The fork's Harness history in `state/v114/state.sqlite3` owns submitted prompts, steers, and answers. The `thread` table links that history to its source. Confirmed inputs wait in `pending_messages` until exchange admission or a steering claim takes ownership. PR Overview and PR Review share the same PR source scope.
- **Status change requests (`C`).** The originating Harness session owns the queued request and its resulting exchange. Capture the selected context at confirmation and retain the destination identity for the link from the inline thread.
- **Plan feedback (`C`).** Save the reviewer's text, attachments, revision anchor, and selected discussion context in `annotations-<digest>.json` in the plan root, beside `working.json`. The digest identifies the exact saved plan snapshot. The planner receives that saved feedback through plan review submission.
- **GitHub review comments (`C` in a started review).** The local draft belongs to `forge/github/<host>/repos/<owner>/<repo>/reviews/<number>/review.json` under Neovim's data directory. Explicit submission sends the reviewer's comments and summary to GitHub, which owns the published threads. This PR-scoped draft lives outside versioned Harness state.
- **Generated walkthrough heads.** The plan's saved walkthrough originates in `docs/walkthrough.json`. The PR walkthrough belongs to the local PR draft's `walkthrough` field. Asking about a card creates a Harness discussion anchored to that step. The card remains available even if nobody asks a question.

### Inline thread table

`thread` contains one row per discussion fork. Its fields are:

- `fork_session_id` is the primary key and references `session.id`. The session's existing parent identifies the originating session.
- `source_kind` identifies Status, Plan Review, or a pull request.
- `source_scope` is a canonical text key. Status encodes the worktree and base commit, Plan Review the plan and revision, and a PR the host, repository, PR number, base commit, and head commit.
- `source_anchor` is typed JSON validated by Harness. A live Status hunk uses the repository-relative path, raw hunk fingerprint, side, and offset. PR and plan anchors identify their target within the saved comparison or revision. Walkthrough anchors also identify the walkthrough version and step.
- `opening_input_id` identifies the first input in the inline discussion.

Index `(source_kind, source_scope)`. When Status opens or its scope changes, query all matches across originating sessions and match the anchors as diff rows load. The active session supplies the parent for a new discussion. Existing cards route `A` to their fork and `C` to that fork's parent.

## State version

Ship the finalized thread storage format with a bump from v113 to v114. The new host opens a fresh `state/v114/` directory. Listing, preview, inspection, fork, and resume see only v114 sessions and plans. This cutover covers all session history, including in-progress plans and Status discussions that ran in the main session. Omit migration and remove superseded readers and writers.

The Harness database goes from 28 to 29 application tables. `thread` is the sole table addition. Native fork preparation stays in `fork`, and `command_receipt` continues to store command outcomes. Remove the Status question link reader and writer that used receipts for anchor lookup.

Persistent settings stay outside versioned state. Running v113 hosts retain their leases and can finish existing work. Verify fresh initialization alongside a live v113 host, rejection of incompatible or incomplete stores, and cleanup that skips live owners and preserves settings.
