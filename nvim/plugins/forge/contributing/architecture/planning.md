# Planning and implementation

A plan separates the design under discussion from the work approved for implementation. Harness keeps an editable draft, a frozen snapshot of each submission and the accepted revision. Editing the draft cannot change what a reviewer saw or what an implementation must satisfy.

## Plan documents

Harness captures original files and manages the draft outside the workspace. For supported source files, the proposal describes declarations and intended behavior. Configuration proposals retain the complete file. New files have no captured predecessor, and a deletion retains the original source as evidence.

Harness reads `declaration_line_width` from the workspace’s `.forge/config.toml`
when it opens a draft. The draft keeps that width so later captures use the
same formatting even if the workspace configuration changes.

`forge-plan` imports the authored files into a draft. It combines the proposals with the design overview, flows, planned tests, check selections and walkthrough. A change to the draft fingerprint advances the document version. Harness coordinates drafting, review and execution. If required project checks have yet to be configured, the request waits for that setup before planning starts. [Plan document](../../rust/crates/forge-plan/src/document.rs)

Within Harness, the plan file store manages the draft and submitted revision files. Harness reads plan metadata from SQLite and resolves working paths under the history root. Metadata is available before it opens a draft or review file. The session selects the plan for review or execution and validates the selected revision again when it commits a task transition. [Plan history](../../rust/crates/forge-harness/src/history/plan.rs) · [Plan paths](../../rust/crates/forge-harness/src/plan/paths.rs)

## Saving a revision

Submissions, amendments, review edits and rejected amendments prepare every new file in memory. Submission validates the current draft and renders its review on a deadline-bound worker. A review edit checks the selected document version and digest before preparing replacements. The task commit holds the plan's file lock across the transaction. It checks that the files still contain the expected contents, prepares the history rows, writes the files and commits the database before publishing the updated task. A failed file write or commit restores the earlier contents. If Forge exits between the file writes and the commit, opening the plan can report a mismatch that requires the user to resolve it. [Plan file writes](../../rust/crates/forge-harness/src/plan/file_store/file_write.rs) · [Task writes](../../rust/crates/forge-harness/src/history/task.rs)

A capture writes the proposal and its baseline copy before the record that makes the capture count. A retry after an interruption accepts an existing proposal with identical text and refuses any other. [Captures](../../rust/crates/forge-harness/src/plan/file_store/authoring.rs)

## Reference validation

`forge-plan` validates the draft for submission and checks its references against the captured source and proposed declarations. Proposed files replace their originals in the design's view of the project. Deleted content can still resolve references against the baseline. Before saving the revision, Harness checks the draft identity, workspace sources and effective check configuration again. [Submission](../../rust/crates/forge-harness/src/plan/file_store.rs)

A reference that the available evidence proves invalid or ambiguous prevents submission. A reference outside that evidence may remain unverified. This distinction lets Forge review a partial design without generating source stubs or requiring a running language server. A rejected submission leaves the draft editable and the preceding revision intact.

## Acceptance

[Plan review](plan-review.md) records feedback and any changes to the working review. Harness checks the selected review digest, captured sources, proposed destinations and effective check configuration before acceptance. A change during review can therefore require a new submission.

When the reviewer edits the plan, `forge-plan` compares the work with the previous submission. Equivalent check selections can produce different text in the generated checks document. Harness can reuse the frozen revision for the same work and records the effective verification choices for execution. Changed work requires a new frozen revision. [Review decisions](../../rust/crates/forge-harness/src/plan/record.rs)

If the planning exchange is still running, the decision waits for its normal close. Implementation begins in a new exchange with its own workspace baseline. Stopping the submitting exchange prevents automatic advancement. Submissions and amendments replace the reviewed document through one operation, which also moves unsent comments to the new revision. It withholds automatic approval until every saved comment and review edit has reached the planner. [Revision feedback](../../rust/crates/forge-harness/src/session/plan_entry.rs)

The session resolves the selected plan when it admits the command and keeps that selection while it collects work displaced by approval. Execution preparation loads the selected plan and uses that record to capture the review. The commit revalidates the source against the current rows. When acceptance changes for an existing frozen revision, History also checks the identity and document version in the submitted file. [Task commands](../../rust/crates/forge-harness/src/session/task_command.rs) · [Plan history](../../rust/crates/forge-harness/src/history/plan.rs)

Plan questions use shared answer records. Session prepares any linked attachments. The history write checks the selected question revision and saves the answer, any resulting task change and the response for exact retries in one transaction. [Answer records](../../rust/crates/forge-harness/src/plan_answer.rs) · [Answer writer](../../rust/crates/forge-harness/src/history/question.rs)

## Implementation and conformance

An amendment proposes a replacement contract. `forge-plan` requires a reason and the exact accepted revision as the amendment's base. The current revision remains binding until approval. Adopting an amendment invalidates comparison findings from the preceding revision. [Execution transitions](../../rust/crates/forge-plan/src/plan_execution.rs)

For completion, Harness reads the planned paths and uses the execution checkpoint to find changes outside the plan. Without that checkpoint, the report identifies the limit on coverage. `forge-plan` compares supported declarations and configuration with the accepted design and derives the report differences from the same file pairs. An unavailable required comparison or an undecided amendment blocks completion. [File comparison](../../rust/crates/forge-plan/src/verification.rs)

One comparison supplies the file summaries and the declaration pairs for the [execution report](plan-review.md#execution-reports). Differences are review information. They require no second submission and leave the accepted design intact. A provider's completion request stages the report for the same turn's settlement. Exchange close rechecks the revision and observed files, then commits the report and task state together. [Task close](../../rust/crates/forge-harness/src/session/tasks/close.rs)

A plan submission is applied before its tool replies. If the session stops before reading a queued submission, the submission is rejected. A turn that finishes normally with an unapplied submission reports an error.

## Turn progress

A running exchange keeps turn progress in memory. Each finished turn adds evidence to the task in the live session snapshot. The task records whether the turn made progress, any request to finish the goal, and the reason for a refusal. A later request replaces an earlier refusal, so a goal can finish on the next turn. With Git, exchange close decides whether the workspace changed by comparing its checkpoints. Without Git, each implementation turn compares digests of the planned files with the ones the session kept in memory from the previous turn. [Live session state](../../rust/crates/forge-harness/src/history/live_session.rs) · [Turn progress](../../rust/crates/forge-harness/src/task.rs)

Exchange close uses that evidence once to continue, block or finish the task. The last recorded turn is saved by whichever task write comes first, including the pause that Stop makes before its exchange closes. Resume relies on it to avoid sending the first instruction again. Without Git, the goal's workspace checkpoint is saved in the same transaction as the task that refers to it.

[Project checks](project-checks.md) and manual verification provide separate evidence about behavior.
