# Plan review

Plan review ties feedback and decisions to a specific version of a design. The working review can change while the submitted revision remains available for comparison. [Planning and implementation](planning.md) describes how an accepted revision becomes the implementation contract.

## Document

Harness selects a working plan, frozen revision or completed report. `forge-plan-review` admits the document before requesting the selected source from Harness, then analyzes and renders its Markdown, file comparisons and navigation targets. Neovim owns the visible buffer, cursor and unsent feedback. [Harness selection](../../rust/crates/forge-harness/src/harness/sessions/view.rs) · [Review store](../../rust/crates/forge-plan-review/src/review_document/store.rs)

The review store runs refresh analysis outside its document lock. Harness checks that the selected plan is still current during analysis and before publication. The store checks the document's admission and displayed version under its lock before publishing the result. Neovim applies document patches only when their base matches the local revision. A fenced block whose parser fails keeps plain styling, and the reply carries the reason for the editor to show as a notice.

Neovim sends Mermaid blocks to the diagram service. It supplies terminal grid dimensions for inline images and requests natural dimensions for browser previews. The service reserves each render in request order so a cancellation can reach it before the blocking worker starts. The worker returns PNG data through the editor connection. Closing the view cancels its outstanding render and discards late results. [Editor diagrams](../../lua/forge/views/plan_review/diagrams.lua) · [Diagram service](../../rust/crates/forge-diagram/src/lib.rs)

## File comparisons

PlanReview prepares one comparison per loaded file in a revision. For a matched callable with no captured body, it splits an authored `Change` into old and new pseudocode. Each side keeps its own signature and shares context with the other side. Shared lines and elisions anchor the comparison so identical statements in separate excerpts cannot pair. The [diff engine](diff-presentation.md) computes line and token changes across the resulting files.

The review groups nearby edits and retains enclosing declarations and complete behavior blocks. Expanding a gap or changing the width reuses the same comparison. A new revision keeps the list of open files and builds fresh comparisons.

Diff actions use raw changes. Comments, syntax and navigation use the original authored positions, so even a removal can point into the proposed behavior. The saved navigation index supplies stable line numbers for loaded files. Saving comments replaces the ranges to keep visible on the next layout. Partial viewed selections translate to authored positions on disk and back to current raw edits when reopened.

## Navigation

Neovim resolves a delayed jump against the open review view even if its cursor or contents have changed. It records the departure point when the jump runs. Closing or replacing the view ends navigation for that view.

Walkthroughs connect design notes to declarations. The review resolves proposed symbols from the saved design, including files that do not yet exist. A request for a definition in real project source can use an existing [language server](lsp.md). The editor verifies the captured source digest before and after the lookup so a later edit cannot redirect the reviewer.

For a reference list, `forge-plan-review` resolves the selected symbol in the review index and renders only the files with matching occurrences on the selected side. It maps saved token positions to the unfolded declaration layout and highlights each requested row once. Selecting an occurrence reveals the destination even when the interactive view has folded it. [Reference rows](../../rust/crates/forge-plan-review/src/reference_context.rs)

## Review edits

A reviewer can rename a declaration, remove a planned test or change check selection. The host checks the captured review version before applying the edit. A rename follows references the review can identify and rejects a name already in scope. Changing the planned tests also updates the check preview.

Review edits advance the working document's version. If an intervening draft change or newer submission makes the edit stale, the host refuses it. Each edit saves its comments with the edited plan, moved to the rows that now show the same declarations. A comment on a renamed declaration stays on it even when the open review cannot refresh. A new submission can carry forward feedback that has yet to reach the planner. Comments that no longer resolve remain available as text.

## Annotations and questions

Neovim positions comment cards using the current review layout. Harness stores each thread with its source or document anchor. Before replacing a thread, it checks the source version and the previous annotation so concurrent replies cannot silently overwrite each other. It also refuses new text or attachments for a comment that a prompt already carried, because that comment retires with its revision and the planner would never see the change. Deleting it or adding a follow-up still works. The editor keeps a refused edit in its composer. Clarification questions remain separate from requests to revise the plan. [Review document](../../lua/forge/views/plan_review/document.lua)

## Decisions

Only one decision can be pending at a time. When Neovim submits a decision from an open review, it identifies the displayed document. The review store saves any supplied annotation edits against the saved source digest before capturing the plan and comments on display. Harness binds the decision to that capture and checks the review identity and source freshness again during acceptance. Workspace changes block approval and trigger a refresh prompt. A change request includes the affected paths in the planner's feedback. Outstanding revision comments send the design back for changes. Harness can keep a plan in review while it records clarification answers.

When acceptance requires additional choices, the session retains the decision until the answers are saved. Closing a picker cannot implicitly answer a question or authorize execution.

## Execution reports

The review of an unfinished implementation compares the accepted design with the workspace when it opens and when a review edit refreshes it. Turns do not update that comparison, so reopening the review is what brings it up to date. A finished implementation shows the comparison saved with its completion. [Execution summary](../../rust/crates/forge-harness/src/session/plan_review/implementation_review.rs)

The transcript groups implementation notes, recorded checks and plan deviations into separate folds. Each affected file has a fold directly under **Plan deviations**. Saved history loads the report when a reader expands it and uses the same section layout as the live transcript.

PlanReview uses the declaration pairs saved at completion, so later edits cannot change the comparison. Opening a report again reads its saved rendering. The report includes deletions and, when a checkpoint is available, changes outside the plan. Earlier reports retain their recorded explanations.

The report has its own identity, annotations and viewed markers. Readers can navigate and discuss it without changing the accepted design or the verification choices behind the result.
