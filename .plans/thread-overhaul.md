# Forge inline thread overhaul

## Problem

ForgeStatus, PR Review, and Plan Review share [`forge.draft_comments`](../nvim/lua/forge/draft_comments.lua) for inline rendering, but they use it for different things: agent questions and answers, human review comments, and generated walkthrough cards. The shared unit should be a thread with an opening message and optional replies, not just a rendered block.

## Proposed model

`Thread` owns the source anchor, opening message, and ordered replies. `ThreadView` renders the thread and shares placement, folding, focus, and navigation across views. A block is a visual element, not the conversation itself.

`AgentThread` and `ReviewThread` use the same thread model and view, but route submissions differently. An agent thread sends prompts to Harness and adds the answers to the thread. A PR review thread uses the existing GitHub review draft and submission flow. The view supplies the destination, and agent input uses Forge's shared prompt editor.

A `WalkthroughThread` specializes `AgentThread` by starting with a **read-only walkthrough card as its head**. The card is an agent-authored opening comment anchored to the diff, just as a person can open a thread with a PR review comment. The thread can start with no replies and uses the same agent composer and turn handling as any other `AgentThread`.

## Interaction

The thread action opens and focuses a composer at the selected anchor. On a new anchor, the composer appears as the first message in an inline thread. On an existing compatible thread, it appears beneath the existing messages as a follow-up. Saving a draft or sending a prompt updates that same thread rather than creating a neighboring block.

The rendered thread and its composer share an outer width, including borders, of 80% of the owning split's usable text width, excluding gutters. Both resize with the split and stay within its text area. Opening or closing the composer does not change the thread's width. This replaces the fixed 84-column interior cap.

### AgentThread

`A` is the only key for opening an agent prompt. In ForgeStatus, it replaces the separate `A` (Ask) and `C` (Request changes) prompt paths. The shared composer exposes the normal session `Shift+Tab` write-mode control and shows the effective mode before send. Harness enforces that mode and tells the agent what access it has. That replaces the need for a synthetic “just respond to the question” instruction as a write restriction, but does not change the meaning of the user's prompt.

The agent composer window uses a red border for read-only mode and a green border when writes are enabled. Its header shows the effective write mode in text, the selected model, and the thinking level when the model supports one. The shared prompt editor updates the border and header in place when those settings change, so the user can confirm what applies before sending.

`AgentThread` owns the send and steer behavior, not `ThreadView` or the `A` keybinding. `Ctrl+S` sends the first prompt without closing or unfocusing the composer. Pressing `Ctrl+S` with new input while that thread's turn is still running steers that turn, rather than starting another one. Once the turn finishes, `Ctrl+S` sends a follow-up in the same thread. `Esc` closes the composer without interrupting the agent or removing the thread.

Build on [ForgeStatus's existing follow-up routing](../nvim/lua/forge/views/status/diff_questions.lua), which carries parent IDs and prior messages, rather than introducing a second agent conversation backend.

### WalkthroughThread

On a walkthrough head, `A` opens the composer directly beneath the generated comment and includes that comment and its diff context. The composer stays open after `Ctrl+S` and uses the same steer, follow-up, and `Esc` behavior as `AgentThread`. The question and answer appear in the `WalkthroughThread` itself without posting to GitHub or creating a separate conversation.

### Timeline navigation

In both `AgentThread` and `WalkthroughThread`, `Enter` on a submitted prompt jumps to that prompt in its Harness exchange. `Enter` on an agent response jumps to the corresponding response. Each message targets its own timeline entry in the session where it ran, so follow-ups do not send the user back to the first exchange or to whichever session happens to be active.

Resolve jumps by entry identity, not by the rendered row or message text. An unsent draft or a walkthrough head with no recorded timeline entry has no jump target. This action applies to rendered thread content, not to `Enter` inside the composer.

### Draft-only comments

`ReviewThread` is for human-authored review comments, not prompts to an agent. A successful draft save finishes the editing action, so the composer closes automatically and leaves the comment visible in the thread. Saving does not publish the review or start an agent turn.

Drafting feedback is a separate action from setting write mode. In Plan Review, `C` saves feedback for the plan review submission. It does not start an agent turn or change session permissions. Likewise, drafting a human PR review comment does not start a turn or publish the review. Keep `C` for draft-only actions unless `A` becomes the single entry point for all composers. In that case, make **Save draft** and **Send to agent** explicit choices rather than overloading `Shift+Tab`.
