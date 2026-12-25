# Planning and implementation

A plan separates the design under discussion from the work approved for implementation. Harness keeps an editable draft, a frozen snapshot of each submission and the accepted revision. Editing the draft cannot change what a reviewer saw or what an implementation must satisfy.

## Plan documents

Harness captures original files and manages the draft outside the workspace. For supported source files, the proposal describes declarations and intended behavior. Configuration proposals retain the complete file. New files have no captured predecessor, and a deletion retains the original source as evidence.

Harness reads `declaration_line_width` from the workspace’s `.forge/config.toml`
when it opens a draft. The draft keeps that width so later captures use the
same formatting even if the workspace configuration changes.

`forge-plan` combines the proposed files with the design overview, flows, planned tests, check selections and walkthrough into a reviewable document. Harness owns the transition between drafting, review and execution. If required project checks have yet to be configured, the request waits for that setup before planning starts.

Within Harness, the plan module owns saved plan and review records and their file storage. Session and History use the same records. Session coordinates review and execution, while History checks the selected revision when saving a task transition. [Plan records and files](../../rust/crates/forge-harness/src/plan/mod.rs) · [Task writes](../../rust/crates/forge-harness/src/history/task.rs)

## Reference validation

Submission parses the draft and checks its references against the captured source and proposed declarations. Proposed files replace their originals in the design's view of the project. Deleted content can still resolve references against the baseline.

A reference that the available evidence proves invalid or ambiguous prevents submission. A reference outside that evidence may remain unverified. This distinction lets Forge review a partial design without generating source stubs or requiring a running language server. A rejected submission leaves the draft editable and the preceding revision intact.

## Acceptance

[Plan review](plan-review.md) records feedback and any changes to the working review. Acceptance identifies the reviewed version and effective verification choices. Harness checks that captured sources and proposed destinations still agree with the workspace. A change during review can therefore require a new submission.

If the planning exchange is still running, the decision waits for its normal close. Implementation begins in a new exchange with its own workspace baseline. Stopping the submitting exchange prevents automatic advancement.

The session keeps the original task command while it collects work displaced by approval. For an attached, forked or replanned design, it validates the captured source before preparing the task, then checks the same source guard at commit. The approval remains tied to the reviewed revision throughout collection. [Task commands](../../rust/crates/forge-harness/src/session/task_command.rs)

Plan questions use shared answer records. Session prepares any linked attachments or skill content. The history write checks the selected question revision and saves the answer, any resulting task change and the response for exact retries in one transaction. [Answer records](../../rust/crates/forge-harness/src/plan_answer.rs) · [Answer writer](../../rust/crates/forge-harness/src/history/question.rs)

## Implementation and conformance

An amendment proposes a replacement contract. The current revision remains binding until approval. Adopting an amendment invalidates comparison findings from the preceding revision.

For completion, Harness compares supported declarations and configuration with the accepted design. The execution checkpoint also exposes changes outside the plan. Without that checkpoint, the report identifies the limit on coverage. An unavailable required comparison or an undecided amendment blocks completion.

One comparison supplies the file summaries and the declaration pairs for the [execution report](plan-review.md#execution-reports). Differences are review information. They require no second submission and leave the accepted design intact. A provider's completion request stages the report for the same turn's settlement. Exchange close rechecks the revision and observed files, then commits the report, terminal receipt and task state together. [Task close](../../rust/crates/forge-harness/src/session/tasks/close.rs)

[Project checks](project-checks.md) and manual verification provide separate evidence about behavior.
