# Forge inline thread overhaul

## Interaction

ForgeStatus, Plan Review, and PR Review share [inline comment rendering](../nvim/lua/forge/draft_comments.lua). Give each discussion an opening message, a source anchor, and ordered replies. `A` opens a read-only agent discussion. `C` is the inline action for requesting a change or drafting review feedback. Both actions work on a source selection, on a generated walkthrough card before anyone has replied, and within an existing discussion.

`ThreadView` owns placement, folding, focus, and navigation. Opening a composer on a source selection places it at that anchor. Opening it from a card places it beneath that thread. The rendered thread and composer share an outer width, including borders, of 80% of the owning split's usable text width, excluding gutters. Both resize with the split and stay within its text area. The thread keeps its width when the composer closes.

## Read-only discussions

Each `AgentThread` owns one durable Harness fork. Status and PR Review require an active Harness session to start a discussion and capture its identity when the composer opens. Plan Review uses the session that owns the plan. First send assigns the fork using the [Plan Review question-chain lifecycle](../nvim/contributing/forge/architecture/plan-review.md). Reopening a discussion resumes its fork. Switching the active session cannot redirect a follow-up.

Harness enforces read-only access throughout the fork's lifetime. The shared agent composer uses a red border and shows **Read-only**, the selected model, and the thinking level when supported. It updates the model and thinking level in place. Omit the write-mode toggle from the inline composer and its help.

The first prompt carries the captured source excerpt. A `WalkthroughThread` starts with the generated card as its read-only head and includes that card with the excerpt. Later prompts continue the fork's conversation with the user's new text, attachments, and any explicitly selected quote. Asking from an earlier reply continues at the tip of the fork. The fork supplies conversation history, so the view sends the source context once.

`Ctrl+S` sends and keeps the composer focused. While the fork's turn is running, new input steers that turn. After it finishes, new input starts a follow-up in the same fork. `Esc` closes the composer while the discussion and any running turn remain available.

## Change requests and review feedback

`C` opens a composer that names its destination. A source selection supplies the excerpt. A walkthrough head adds the generated comment. Invoking `C` from a reply includes the discussion through that message as context for the request.

- **ForgeStatus.** Open **Request changes** for the originating session, or the active session when starting from a bare diff. On confirmation, send the authored request and its context as a new exchange under that session's ordinary permissions. If the agent is busy, queue it. Link the exchange from the Status thread.
- **Plan Review.** Save the authored feedback and its source and discussion context for the existing plan review submission flow. A successful draft save closes the composer and leaves the feedback visible.
- **PR Review.** Show the source and discussion as reference while drafting. Save the reviewer's authored text to the local review draft and close the composer after a successful save. The explicit review submission publishes the authored text to GitHub. The agent discussion stays local.

## Timeline navigation and restoration

`Enter` on a rendered prompt or response opens its timeline entry in the fork where it ran. Resolve each target by session and entry identity. Several steers may share one eventual response, which appears once. Unsent drafts and walkthrough heads without a recorded entry have no jump target. The composer keeps its own editing bindings.

Retain the association between the source anchor, fork, and opening input so the view can restore the inline discussion. Preserve [Status anchor matching](../nvim/lua/forge/views/status/diff_questions.lua) across refreshes. When a hunk disappears or a walkthrough is regenerated, keep the conversation accessible in Harness. Reattach a walkthrough discussion only to its original version and step. A reused step number alone cannot identify that card.
