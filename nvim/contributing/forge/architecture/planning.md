# Planning and implementation

A plan that a provider can change after review, or that names declarations nobody can find, gives the reviewer nothing to hold the implementation to. Harness therefore owns the plan document, validates its references against captured source, freezes each submitted revision, and compares implemented declarations and configuration with the accepted revision when the agent requests completion.

This chapter follows a plan from authoring through acceptance and completion. [Plan review](plan-review.md) covers the review interface. [Project checks](project-checks.md) covers the checks the implementer can run. Tree-sitter extraction is in [Languages](languages.md).

## Prompts

`src/prompts/planning.md` directs the planner to the global `forge-planning` skill and limits edits to the supplied planning directory. Harness delivers the prompt in the typed `forge::PlanTask`, alongside the directory from `PlanAuthoringScope`, a sentence stating that each user message during the task is input to the plan, and the user's original `<request>`, as the tracked `<task kind="plan" plan_id="...">` section while a planning directory is editable, so a conversation receives it once and again only after compaction or another history change. `PlanPrompt` builds every planning input as a typed `TurnInput`: the first planning turn is the user's request unchanged (`PlanPrompt::draft`), recorded answers are `<recorded_answers>` (`PlanPrompt::feedback`), withdrawn questions are `<questions_withdrawn>`, review decisions are `<plan_review>` with the typed `<plan_edits>` (`PlanPrompt::revision` and `PlanPrompt::accepted`), and a user message during review is a plan discussion whose rules are its fixed `<instructions>`; while review edits or saved comments are pending, the discussion also carries them as `<plan_review decision="pending">` ([Plan review](plan-review.md#review-edits) describes their delivery and retirement). Implement sends the accepted design, amendment directory, revision, reviewer choices, and findings in `<task kind="implement">`. Turn-local instructions indicate acceptance, continuation, or resume. Rulesync distributes the authoring workflow, declaration syntax, and artifact formats from `rulesync-global/.rulesync/skills/forge-planning/SKILL.md`. `src/prompts/system.md` introduces the Harness environment in the open-time instructions. [Turn context](providers.md#turn-context) describes section delivery.

## Plan documents

On indexed history, the session's task slot identifies the active workflow and any pending entry input. The task mutation gate checks the previous revision before artifact preparation and again inside the SQLite transaction. Harness commits the task slot, plan metadata, lifecycle events, and terminal receipt together, then publishes the new revision to the live owner. Recovery keeps the task and its entry identity while renewing the revision that authorizes work.

The plan row records the draft, submitted, and accepted revisions. A submitted revision points to the existing immutable plan files, and the review reads that revision only after its frozen-revision event commits. The accepted revision continues to authorize implementation during review of an amendment.

Deletion checks submitted revisions against every surviving fork's cutoff. When a fork still holds the source session, cleanup preserves the revisions those forks can read and the submitted and accepted revisions named by retained plan rows. It can reclaim the other submitted files with a committed frozen-revision event. An artifact journal keeps its revisions available for recovery. An interrupted sweep retries from the deletion marker and any remaining files.

An indexed submission commits its lifecycle event and transcript source with the frozen revision. That event identifies the submitting turn and retains the submitted diff and any resolved review comments in a content stream. The indexed transcript preserves the submission's position and stable action references in the exchange. Expansion reads the saved details.

An implementation amendment commits its artifact diff and review row under the submitting turn in the transaction that updates execution and freezes the amended revision. The artifact retains the reason and declaration delta from submission.

When a change request starts a revision, indexed history commits the new exchange and a review anchor in one transaction. The anchor refers to the original decision and places it in the new exchange. A second admission for the same decision fails and rolls back its opening.

Indexed history stores deviations, audits, and terminal resolutions as typed
session events under the session that owns the plan. A record keeps its plan
and execution identity across updates. Repeating the current record adds no
event. Session reads present the latest record for each identity in its
original admission order.

Periodic execution scans report progress while a turn is live. Harness suspends
these scans while completion is pending or the turn is settling. At Info level,
`execution.phase_committed` records completion and `execution.scan.discarded`
identifies an obsolete scan by exchange, turn, and task revision.
`task.paused` distinguishes foreground failure from
explicit Cancel and Pause commands without logging prompt or tool contents.

The planning agent edits one directory under `state/vN/plan-workspaces/<session>/<plan>/`, containing only `docs/` and `files/`. `docs/` holds the four Markdown artifacts; `files/` mirrors repository-relative paths with declaration-only source and complete configuration files. Normal file tools own edits, moves, and deletion; there is no operations manifest or origin marker.

Harness keeps the capture ledger, baseline copies, snapshots, receipts, and rendered review files outside that directory under `state/vN/plans/<session>/<plan>/`. The ledger distinguishes captured files from additions: deleting a captured file proposes deletion, while deleting a new file withdraws the addition. Repeated capture preserves both edits and planned deletions, and restoring a readable baseline withdraws a modification.

| Tool | Behavior |
| --- | --- |
| `plan_status` | Reports the authoring root, dirty state, and proposal inventory without listing host bookkeeping directories. |
| `plan_capture_file` | Captures an existing repository-relative source at the corresponding `files/` path, never a caller-selected destination, and returns proposal and read-only baseline paths. |
| `plan_submit` | Captures the directory, validates the captured contents, and freezes an immutable revision without rewriting the draft. Planning supplies the plan ID without an expected edit version. |

The tool and the broker share one minute of processing time for plan resolution. CPU-bound analysis runs on a read-only worker. Recursive lookups check the deadline as they traverse declarations, and the owner checks expiry before committing the result. Expiry leaves the draft editable and tells the agent to stop and report a Harness bug.

At Trace level, filter the session log to `plan.submit.stage`. Each stage records `started` before work runs, then `completed`, `failed`, or `interrupted`, with wall time (`duration_ms`) and processing budget left (`remaining_ms`). Group records by `operation_id` within a plan. The live tool and broker use the same tool call ID. File-level records identify the relative proposal path in `stage_item`. Submission validates named checks without running test discovery. Stage times nest, so do not sum them. If a timeout drops the caller while a blocking worker finishes, its last started stage identifies the work in flight and its finish can arrive later.

Rust wildcard lookup tracks the unresolved leading name in its package, scope, and namespace. When another wildcard leads back to that lookup with as many or more path segments still to resolve, the resolver stops that branch. Other branches can still provide a definition. Missing evidence in an incomplete package produces an unverified reference.

During filesystem planning, submission compares the full source digest for every capture. If a source changed, Forge refreshes its ledger entry and read-only copy, shows the old-to-new declaration or configuration diff, and returns before publishing a revision. A body-only change gets an explicit message that the declarations stayed the same. A removed source loses its baseline, so a retained proposal becomes an addition. The planner reconciles the editable proposals and resubmits. Occupied uncaptured destinations still reject submission. The ledger commits the refreshed entries together, and session startup restores interrupted read-only copy writes from that ledger. Harness fingerprints raw draft contents and baseline evidence; submitted JSON, Markdown, and navigation are derived snapshots, not another editable authority. Later ordinary edits dirty the draft. Acceptance uses the frozen submission and any saved review edits. Acceptance compares the reviewed document with the current submission through `PlanDocument::plans_same_work`, which ignores the version, the authoring fingerprint, the regenerated `docs/checks.md`, the check preview, and line endings, and compares the check selection itself, so a check toggle that was undone, or a provider that writes CRLF, creates no new revision.

`PlanFileStore` journals reviewer file changes together with its existing artifact transaction and rejects intervening edits during recovery. Captures have their own recovery record so a copied file cannot silently become an addition after interruption. Forks copy draft files and capture evidence independently, and version leases protect both directory trees from history cleanup.

An explicitly new forked or replanned task captures current repository evidence while preserving its seeded proposals and deletions. This is separate from continuing an existing draft: repeated capture never silently refreshes that draft's source baseline.

Cancellation ends the live task and retains its authored files alongside any submitted revisions. The plan list includes unsubmitted plans only when the authoring tree contains design content, changed proposals, or planned deletions. Reopening a cancelled plan uses the existing fork path to seed a new planning task and capture fresh workspace evidence. Resuming a paused task retains its original identity and phase.

Turn settlement fingerprints the editable tree and records the last observed input identity outside it. A changed directory counts as progress once. Later edits enter review on the next successful submission. Repeated turns over the same files leave the progress count unchanged.

### Artifacts

A new filesystem draft starts with an empty `docs/overview.md`. Submission requires non-whitespace overview text, and PlanReview displays the submitted Markdown in its authored order. Forge reads an optional `# Title` as the plan title and presents dash-list items under `## Manual checks` to the implementer. The `forge-planning` skill supplies a suggested template, and seeded drafts retain their authored overview. The agent can read and edit artifacts in `docs/` with ordinary file tools. Planning diagnostics identify the physical relative paths.

| Path | Contents |
| --- | --- |
| `docs/overview.md` | Free-form Markdown with an optional `# Title` and an optional `## Manual checks` checklist. |
| `docs/flows.md` | One `## Title` per independent flow, a short description stating when it starts and what it accomplishes, and one `mermaid` block that opens with `sequenceDiagram`, `flowchart`, or `stateDiagram-v2`. |
| `docs/tests.md` | One `## path` per file with `- change \`name\` [target: t]: scenario` items. |
| `docs/checks.md` | One `check_run` request as a JSON object per line, in execution order. Each request names a check, operation, and selector. Fix operations are not verification. |
| `docs/walkthrough.json` | An ordered JSON array of entries with changed-file `path`, required declaration `symbol`, optional plain-text `title`, and Markdown `comment`. Starts as `[]`. |

Submission resolves walkthrough anchors against the proposed declarations and saves the qualified symbol names. Renamed files use the destination path. Deleted files use the captured path and baseline declarations. JSON errors identify the line and column, and an unknown or ambiguous symbol reports the valid candidates in that file. Each resolved declaration can have one walkthrough comment. Blank or absent walkthrough files represent an empty tour.

Submission imports exact authored text into `DeclarationDesign::artifact_text` and `proposed_source`, then parses it into a snapshot's `DesignDocument` and declarations. `design_artifact::parse_authored` parses all four artifacts and collects their diagnostics with proposed-file structure failures. Dependent reference and authored-rule validation waits for successful parsing; malformed drafts remain editable.

Import fingerprints the authored inventory with normalized line endings and the capture ledger before moving their contents into a new draft. The preceding draft retains its own declarations and parsed structure for comparison. An amendment moves its imported design into the validation worker, which returns the validated design for the immutable review snapshot.

Reviewer edits regenerate only the affected authored inputs through guarded persistence, preserving reviewer-owned disabled-check choices and annotations. Import reads the overview heading as the draft title. Prompts point to the existing directory rather than embedding a copy that goes stale on the next edit.

`plan_status` validates the plan ID and shows the editable directory and file inventory.

Failed control calls return compiler-style text rather than JSON, because only the model reads them. `control_tool_failure_text` prints one `location: error[code]: message` line per problem, each shared correction once, and the retry instruction. The successful results of `plan_submit` and `plan_complete` are text too, and a successful submission lists unverified-reference warnings in the same format.

Harness captures nonignored Rust, TypeScript, TSX, Lua, JSON, JSONC, TOML, YAML, and XML files. Language adapters extract declarations with complete signatures, fields, visibility, generics, imports, and documentation, and omit executable bodies. Configuration keeps complete values. Capture stores declaration text only; it extracts no references from executable bodies. Harness stores proposed text as the agent wrote it and lays declarations out only when presenting them, through `calls::present` in reviews and diffs, so agents supply content and nesting without a required base indentation. `declaration_line_width` is a presentation preference, never a validation limit.

## Function behavior and references

`FunctionBehavior` is a tagged type whose authored block states the agent's classification: `Algorithm` means new behavior, `Change` means modified behavior, and no block claims unchanged behavior. Harness validates provided blocks without proving their historical classification, so rename provenance is not a prerequisite and an omitted Algorithm is no longer detected as a classification error.

Algorithm blocks use the repository's `algorithm` Tree-sitter grammar, and submission checks statement syntax, delimiters, indentation, control bodies, `otherwise` branches, and that `break` and `continue` sit inside loops, reporting the callable, line, and column. Every supplied Algorithm is checked, including one attached to a captured callable. Parse errors suppress the structure pass because an unparsed body has no reliable statement layout. The grammar accepts `<-` as an alias of `←`, `mod` as an alias of `%`, and `for item in items` without `each`.

Change blocks use the same statement grammar with two-byte prefixes for removals (`- `), additions (`+ `), and context (two spaces). At the prefix column, `...` marks omitted statements before or between hunks. Inside a control body, a prefixed, indented `...` stands in for the body. `validate_algorithm_diff` splits on top-level elisions and passes the before and after projections of each hunk to `validate_algorithm`. It maps diagnostics back to the authored lines and byte columns and reports a shared violation once.

The grammar accepts assignments, calls, structured expressions, and control flow, with explanations confined to `#` comments. `calls::resolve_algorithm_reference` resolves identifiers from both block types on demand. A signature binding resolves to its parameter. Qualified names, capitalized types and constructors, and members of a single-typed binding go through the declaration resolver. Unqualified lowercase operations can represent abstract steps and carry no navigation target.

Plans store behavior text and derive references from it. Capture leaves `baseline_calls` empty, and a revision delta uses it to carry the previous revision's blocks forward. `calls::parse` rejects authored `Calls`, `Constructs`, and `Accesses` sections. `PlanReferenceIndex` indexes identifiers in both behavior block types so reviewer renames update resolved uses in place. Change references retain their byte positions through prefix masking, which preserves the authored diff prefixes during a rename. Implementation reports compare declarations.

Revision comparison borrows declarations and behavior blocks from the preceding and current submissions. The comparison overlays newly captured baselines before it pairs moved paths and orders changes by dependency. It combines behavior text with declarations only for the file patches it renders.

Submission reports authored-rule violations together. `DeclarationDesign::authored_diagnostics` builds one `PlanReferenceIndex` for comment wording and documentation rules. Agent-classified new behavior requires a callable documentation comment; absent or Change blocks do not establish that a callable was introduced. Other introduced declarations require documentation above attributes or decorators, except parameters, bindings, modules, and test or trait-contract entries. `DeclarationDesign::validated_revision` gathers those diagnostics with behavior diagnostics, then merges them with the resolver report into one `DeclarationValidationError`. Each `DeclarationDiagnosticKind` supplies the violation code and correction hint that `plan_submit` returns. `control_tool_failure_json` states a hint shared by every violation of a code once in `code_hint`, so a large rejection stays proportional to its distinct corrections. Structural design errors still fail first, because the resolver requires a valid design. Validation never resolves what an Algorithm names, type-checks expressions, or proves correctness.

`CallPresentation::body` records the signature and body boundaries. PlanReview maps those boundaries to displayed rows and anchors the behavior fold to the final signature row. The fold starts open and hides the entire pseudocode body when closed.

A `PlanNavigationAnchor` can carry byte columns, and `design_review` gives each columned anchor its own column-ranged target. For a behavior row, go to definition parses the identifier at the selected column in the saved text.

## Control tools

`ControlToolRegistry` defines every Harness tool schema once. Codex projects it into app-server dynamic tools, and Copilot into SDK `Tool` handlers. `ControlToolRuntime` owns the provider-visible state machine for one turn, and both adapters route every control call through it before forwarding. The agent ends its turn after a successful submission. A working directory remains available for the next authorized draft turn.

Adapters add a control call to durable replay only after its provider request succeeds, so a rejected call stays visible as a failed activity without poisoning a later corrected plan. Lifecycle notifications update the rendered activity but never authorize a mutation, because they can arrive before validation. Names printed in prose or command output never count as control calls. Copilot's concurrent SDK handlers share one asynchronously locked runtime and verify turn ownership after acquiring it.

`question_ask` appends session-owned questions and returns generated IDs immediately by default. With `wait: true`, the tool remains pending and returns the resolved answers. A planning turn always waits this way (`tools::question_ask_waits`), so a question holds the planning loop until it is answered instead of letting successor exchanges run into the no-progress limit. Questions retain their originating exchange and optional task ID. If Codex edits a plan but ends without submitting or asking, the backend runs one bounded corrective turn inside the same interaction.

When the broker commits a prepared plan question, it stages only the live
exchange's waiting flag. The task transaction borrows the exchange and writes
it with the updated task and lifecycle record under the working-document
guard. A rejected commit restores the previous waiting flag. Plan feedback
stages its input at the exchange tail so the answer can anchor to it, then
removes that input and its index entries if the task commit fails. Execution
settlement stages only the proposed artifact rows and implementation report on
the live exchange. The task transaction borrows the staged exchange. A rejected
commit removes the new rows and restores the prior report at its original
position and entry identity.

Indexed history records the implementation report at that exchange tail in the
same transaction as the execution update and terminal receipt. The report
entry retains the same immutable body as the execution record. Transcript
pages read its summary, and expansion loads the body at the visible source
entry. A fork uses the most recent report placement through its cutoff.

On execution amendment, the committed lifecycle record carries the source
boundary after the new artifact. The live projection verifies the preceding
source boundary and appends the artifact and review event to their retained
exchange. The event uses the same execution ID and lifecycle sequence as
history reconstruction.

## Reference validation

`plan_submit` validates references before publishing a revision, so the provider can repair a rejected design in the same turn, and the broker repeats validation on the identified host-owned snapshot. `ParsedDeclarations::validation` stores diagnostics and the snapshot fingerprint. Reimporting a changed directory discards derived structure; rejection preserves the draft and previous submitted revision. Proven invalid or ambiguous references reject submission, and unverifiable references only warn.

The shared Tree-sitter `DeclarationIndex` resolves Rust and TypeScript names within the saved plan, with proposed declarations replacing their baseline files and deleted lines using a separate baseline graph. External APIs, dependency versions, and uncaptured modules stay unchecked, and capture, saving, and submission never make LSP or dependency requests.

## Flows

`DesignDocument::flows` stores `plan:flows.md` as the Markdown the agent wrote. `design_artifact::parse_flows` checks the heading, description, and Mermaid fence on submission and reports structural violations at their source lines. PlanReview sends visible flows to a Forge subprocess for Merman to render as PNGs. The editor reserves space for each image at its fence and clips the image to the window as the plan scrolls. The stored Markdown remains available for source review and revision diffs.

Encoding structured flow records borrows nested branches and expansions. Decoding validates the callable and payload fields for each relationship before retaining the edge.

## Acceptance

Automatic acceptance uses the session's current tool approval mode. Interactive acceptance without a specified mode creates a durable `PlanAcceptance` and opens the question picker. Once the execution choices are resolved, Harness records approval of the exact revision. If a planning invocation is still running or finalizing, Harness seals it against new mutations and the timeline reports that execution is waiting for it. The owner adopts each task revision a live plan callback commits into the invocation's task authority in the commit step itself, so an acceptance of a revision that invocation just submitted always seals against current authority. When the invocation still cannot be sealed, for example because a task change it did not make left its authority stale, the acceptance records nothing, waits outside the command lane for the invocation to settle, and is then prepared again exactly as if it had arrived afterwards; it never finishes as a failure that automatic acceptance would only find again. After normal completion and collection, Harness revalidates the source and review guards, emits `Plan accepted` inside the execution exchange, and starts the Implement task with the accepted revision. Approval does not interrupt planning, and an explicit stop before installation supersedes advancement. An acceptance comment becomes reviewer context in execution prompts. Revision decisions and completion carry an `ExchangeAnchor`, so `TimelineProjector` places them inside their owning exchange.

When a review edit leaves the selected work unchanged, execution retains the submitted revision and its digest. The working review keeps its own document version and digest.

The command journal encodes the captured plan selection by reference. Recovery
validates the stored selection before reusing its revision and review evidence.

When an observation edits the active task, the task controller compares its
draft with the original revision and workflow contract. A prepared replacement
moves its snapshot into the transition. After validation, the controller
retains the displaced task long enough to record its terminal effects.
The storage transaction rechecks the prior task before committing the new state
and its effects together.

When acceptance includes inline comments, Harness sends changes-requested feedback to the planning agent without changing the task's automatic-acceptance flag. Each change request queues a new exchange. Admission finds the decision for the plan's current user revision and anchors it when it commits the new exchange, before the first turn. It does not move a decision that already has an exchange.

A change request with no comment and no review edit is refused at admission (`TaskCommandFailure::EmptyRevisionRequest`). A revision whose continuation budget runs out without a submission applies `PlanEvent::RevisionAbandoned`, which returns the plan to review at its last submitted revision and records a `RevisionStopped` lifecycle row. The working document and its review annotations stay unchanged. New Plan tasks start with automatic acceptance off. Only `/plan accept on/off` changes it. Every complete submission checks that flag before starting or resuming execution. `/plan accept off` restores manual review without interrupting revision work. [Plan review](plan-review.md#decisions) describes policy ownership and execution-setting retention.

## Implementation and conformance

Plan and Implement share the same filesystem authoring layout. During Plan, the capture ledger records workspace sources and submission checks that the captures still match. During Implement, an amendment has a separate directory and capture ledger tied to its accepted revision. New captures use the implementation baseline. Submission validates the authored changes against that revision and requires a nonblank reason, which travels with the submitted diff. The sealed review remains available if the agent edits the draft again. Amendments have the same reviewer authority as initial plans. A rejection or request for changes leaves the last accepted revision binding.

Manual and automatic amendment acceptance share a task transition. In one commit the task adopts the accepted revision, clears its previous conformance progress and findings, and revokes the submitting turn's authority over the task. Manual approval resumes implementation even if it was paused. Automatic acceptance uses the resume intent recorded with the submission.

The exchange driver delivers the accepted revision's pending task entry in a new exchange after the submitting turn settles. The approval stays attached to the submitting exchange, which keeps its closing checkpoint. Resuming an already accepted task follows the same new-exchange path even when its saved entry still names the review exchange.

The provider receives a standing `<task kind="implement">` with the accepted design, revision, editable amendment directory, reviewer-selected checks and suite scopes, planned cases, manual actions, and outstanding findings. Review decisions carry their edits separately from turn instructions. Continuations keep the same task. At exchange close, Forge counts progress from all provider turns in that exchange and spends one unit of the shared allowance. Pausing stops automatic continuation. A pending review or required answer holds further work until the decision arrives.

The implementer runs validation through saved check definitions and reports the outcomes. The accepted revision's effective check selections, planned cases, and manual actions define required verification. Older revisions, checkpoint summaries, and suggested commands do not add requirements. Plan submission validates configured check names and explicit test targets without querying adapters. When the accepted work and its verification are ready, the implementer requests semantic conformance even if no source changes were needed. Completion records conformance, and the agent reports behavioral verification separately.

`plan_complete` captures implementation state outside the broker mutation lock and compares the accepted declarations and configuration together. The comparison also inspects supported files changed outside the plan for unplanned contract changes. An ordinary mismatch returns expected and observed differences in the current call, retains findings, and keeps the turn editable. An unavailable comparison reports its cause. If a submitted amendment awaits review, the tool returns `review_pending` before comparison. An unsubmitted draft has no bearing on the accepted contract.

On a match, the broker records a terminal receipt bound to the task, authenticated tool invocation, accepted revision, and source snapshot. A foreground exchange can contain several native invocations. The finalizer requires both the requesting invocation and the foreground's last turn to have completed normally. It captures the workspace again under shared repository access and rechecks the task and accepted revision before committing completion, the implementation differences report, and retirement together. Changes to source, task authority, or the accepted revision invalidate the receipt. Duplicate delivery reuses its committed disposition. Restart recovery abandons requests whose native invocation did not settle.

The built host selects `state/vN/` using `storage::state::VERSION`. Running hosts retain their version lease. Save drafts needed in a new session before starting a host on a new version. Persistent settings and permissions live outside this state directory.
