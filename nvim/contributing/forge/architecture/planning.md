# Planning and implementation

`forge-plan` defines the canonical plan document, validates its references against captured declarations, and calculates task order, deviations, and conformance. Harness owns the authoring directory, prepares the effective check configuration and preview, and freezes each submitted revision. Its `PlanWorkspace` implements `DesignSources` to read regular files inside the workspace and check that a patch destination is free before the design accepts it. When the agent requests completion, Harness reads the implementation checkpoint and compares it with the accepted revision.

The exchange retains planning facts such as question responses, annotations, and verification reports. Each event records the exchange ID and the number of source nodes that precede it. Harness inserts the derived rows at that boundary, so displaying an earlier event never changes a later event's position.

This chapter follows a plan from authoring through acceptance and completion. [Plan review](plan-review.md) covers the review interface. [Project checks](project-checks.md) covers the checks the implementer can run. Tree-sitter extraction is in [Languages](languages.md).

## Prompts

`src/prompts/planning.md` directs the planner to the global `forge-planning` skill and limits edits to the supplied planning directory. Harness delivers the prompt in the typed `forge::PlanTask`, alongside the directory from `PlanAuthoringScope`, a sentence stating that each user message during the task is input to the plan, and the user's original `<request>`, as the tracked `<task kind="plan" plan_id="...">` section while a planning directory is editable, so a conversation receives it once and again only after compaction or another history change. `PlanPrompt` builds every planning input as a typed `TurnInput`: the first planning turn is the user's request unchanged (`PlanPrompt::draft`), recorded answers are `<recorded_answers>` (`PlanPrompt::feedback`), withdrawn questions are `<questions_withdrawn>`, review decisions are `<plan_review>` with the typed `<plan_edits>` (`PlanPrompt::revision` and `PlanPrompt::accepted`), and a user message during review is a plan discussion whose rules are its fixed `<instructions>`; while review edits or saved comments are pending, the discussion also carries them as `<plan_review decision="pending">` ([Plan review](plan-review.md#review-edits) describes their delivery and retirement). Implement sends the accepted design, amendment directory, revision, reviewer choices, and findings in `<task kind="implement">`. Turn-local instructions indicate acceptance, continuation, or resume. Rulesync distributes the authoring workflow, declaration syntax, and artifact formats from `rulesync-global/.rulesync/skills/forge-planning/SKILL.md`. `src/prompts/system.md` introduces the Harness environment in the open-time instructions. [Turn context](providers.md#turn-context) describes section delivery.

## Plan documents

For each `PlanEvent`, `forge_plan::PlanState::transition` uses the current state, model revision, and review digest to decide the next state and whether to clear pending questions. Harness applies that decision to the plan record and stamps it with the broker's time. If the event is invalid, the state, questions, and timestamp stay unchanged.

The session task slot identifies the active workflow and its pending entry input. The task mutation gate checks the previous revision during artifact preparation and before committing the update. Harness commits the task slot, plan changes, notices, and any terminal receipt together. The live owner publishes the acknowledged revision.

Harness coordinates the file journal and the database transaction. Within that transaction, `forge-harness-storage::plan` checks revision pointers against the previous plan, records frozen document versions, and saves execution evidence. An execution update appends only the notices after the previous lifecycle sequence. Saved reviews read the discussion and submitted patch from the artifact referenced by the plan notice.

The plan row holds current review state, draft and acceptance pointers, and the document version of each frozen revision. Review opens the immutable file after its version has committed on the plan. The accepted revision continues to authorize implementation during amendment review. Retention preserves the submitted and accepted revisions of retained plans, revisions addressed by retained notices, and files held by artifact journals. Deletion retries from the marker and any remaining files.

A submission commits a notice under its submitting turn and links the review artifact to that notice. The artifact holds the declaration diff and resolved review comments for expansion. An implementation amendment uses the same ownership. Its transaction commits the amended frozen revision, execution update, and review notice together.

When a change request opens a revision exchange, the transaction also attaches the existing review notice to that exchange. The row keeps the original decision and its display timestamp. Admission updates only an unanchored decision, so a repeated attempt rolls back the duplicate exchange opening.

Each accepted execution has one row under its plan. The row holds state, checkpoint references, and workflow evidence. Deviations, audits, and terminal resolutions update their original evidence keys. Explicit history reads walk runs owned by the session and return the latest record at each key.

A terminal command stores its original request and disposition under the session and command ID. A retry with a new plan acceptance command ID finds the original committed result through an index over a digest of the plan ID, frozen revision, review digest, and normalized request. A rolled-back task transaction leaves its receipt pending. Recovery rejects pending terminal intent when the lost invocation can no longer authorize it.

Periodic execution scans report progress while a turn is live. Harness suspends
these scans while completion is pending or the turn is settling. At Info level,
`execution.phase_committed` records completion and `execution.scan.discarded`
identifies an obsolete scan by exchange, turn, and task revision.
`task.paused` distinguishes foreground failure from
explicit Cancel and Pause commands without logging prompt or tool contents.

The planning agent edits one directory under `state/vN/plan-workspaces/<session>/<plan>/`, containing only `docs/` and `files/`. `docs/` holds the four Markdown artifacts; `files/` mirrors repository-relative paths with declaration-only source and complete configuration files. Normal file tools own edits, moves, and deletion; there is no operations manifest or origin marker.

Harness keeps capture records, baseline copies, snapshots, receipts, and rendered review files outside that directory under `state/vN/plans/<session>/<plan>/`. A record at `captures/<path>.json` binds the full source digest to a verified declaration object and, when different, an editable object. Configuration objects hold complete text. The record distinguishes captured files from additions: deleting a captured file proposes deletion, while deleting a new file withdraws the addition. Repeated capture preserves both edits and planned deletions, and restoring a readable baseline withdraws a modification.

Each capture reads only the requested path's record. Harness journals its object references before creating the proposal, readable copy, and record. A refresh saves the affected prior records in an undo file until all replacements succeed. Recovery rebuilds readable copies from verified objects and leaves edited or deleted proposals alone. Whole-draft operations enumerate records to reconstruct the baseline.

Capture uses the declaration width from the active draft or accepted amendment revision. After file authorization, Harness extracts and formats declarations before acquiring the task and plan mutation locks. Under those locks it recovers any interrupted capture, checks current capture evidence and the proposal destination, and verifies the source digest for workspace captures. Amendment captures use immutable execution checkpoint bytes when available.

| Tool | Behavior |
| --- | --- |
| `plan_status` | Reports the authoring root, dirty state, and proposal inventory without listing host bookkeeping directories. |
| `plan_capture_file` | Captures an existing repository-relative source at the corresponding `files/` path, never a caller-selected destination, and returns proposal and read-only baseline paths. |
| `plan_submit` | Captures the directory, validates the captured contents, and freezes an immutable revision without rewriting the draft. Planning supplies the plan ID without an expected edit version. |

The tool and the broker share one minute of processing time for plan resolution. CPU-bound analysis runs on a read-only worker. Recursive lookups check the deadline as they traverse declarations, and the owner checks expiry before committing the result. Expiry leaves the draft editable and tells the agent to stop and report a Harness bug.

Harness supplies its session trace store to the plan analysis cache and declaration jumps. Submission processing sends typed timing records to a `SubmissionObserver`. The session trace store implements this interface and owns serialization.

At Trace level, filter the session log to `plan.submit.stage`. Each stage records `started` before work runs, then `completed`, `failed`, or `interrupted`, with wall time (`duration_ms`) and processing budget left (`remaining_ms`). Group records by `operation_id` within a plan. The live tool and broker use the same tool call ID. File-level records identify the relative proposal path in `stage_item`. Submission validates named checks without running test discovery. Stage times nest, so do not sum them. If a timeout drops the caller while a blocking worker finishes, its last started stage identifies the work in flight and its finish can arrive later.

Rust wildcard lookup tracks the unresolved leading name in its package, scope, and namespace. When another wildcard leads back to that lookup with as many or more path segments still to resolve, the resolver stops that branch. Other branches can still provide a definition. Missing evidence in an incomplete package produces an unverified reference.

During filesystem planning, submission compares the full source digest for every capture. If a source changed, Forge refreshes its capture record and read-only copy, shows the old-to-new declaration or configuration diff, and returns before publishing a revision. A body-only change gets an explicit message that the declarations stayed the same. A removed source loses its baseline, so a retained proposal becomes an addition. The planner reconciles the editable proposals and resubmits. Occupied uncaptured destinations still reject submission. Session startup rolls back incomplete refreshes using the journal. Harness fingerprints raw draft contents and baseline evidence; submitted JSON, Markdown, and navigation are derived snapshots, not another editable authority. Later ordinary edits dirty the draft. Acceptance uses the frozen submission and any saved review edits. Acceptance compares the reviewed document with the current submission through `PlanDocument::plans_same_work`, which ignores the version, the authoring fingerprint, the regenerated `docs/checks.md`, the check preview, and line endings, and compares the check selection itself, so a check toggle that was undone, or a provider that writes CRLF, creates no new revision.

`PlanFileStore` journals reviewer file changes together with its existing artifact transaction and rejects intervening edits during recovery. Captures have their own recovery record so a copied file cannot silently become an addition after interruption. Forks copy draft files and capture evidence independently, and version leases protect both directory trees from history cleanup.

An explicitly new forked or replanned task captures current repository evidence while preserving its seeded proposals and deletions. This is separate from continuing an existing draft: repeated capture never silently refreshes that draft's source baseline.

Cancellation ends the live task and retains its authored files alongside any submitted revisions. The plan list includes unsubmitted plans only when the authoring tree contains design content, changed proposals, or planned deletions. Reopening a cancelled plan uses the existing fork path to seed a new planning task and capture fresh workspace evidence. Resuming a paused task retains its original identity and phase.

Turn settlement fingerprints the editable tree and records the last observed input identity outside it. A changed directory counts as progress once. Later edits enter review on the next successful submission. Repeated turns over the same files leave the progress count unchanged.

### File analysis cache

Each broker's `PlanFileStore` owns the draft and object caches and a disposable declaration cache from `forge-plan`. Plan tools, submission workers, and implementation comparison workers share them for the broker lifetime. The declaration cache implements the syntax source provider and carries the resolution deadline onto parsing workers. A worker without a cache computes the same result directly. Nothing in the cache is persisted.

The parsed input retains the extracted overview and the parsed declaration text retains width-specific formatting. Capture records the proposal bytes with the file stamp after writing. Status and the first submission read can reuse draft bytes when the absolute path and checkpoint `FileStamp` match. A miss reads the file and checks its identity before and after the read. Snapshot publication and acceptance still read current inputs independently.

The broker binds observed text to immutable source versions. Workers resolve the grammar before acquiring a root from the shared runtime. The root owns successful file-local results including callable owners, reference positions and raw contracts. Each broker keeps its own proposal interpretation, exposure decisions, resolver graphs and presentations. Changes to behavior blocks can reuse the index for unchanged signatures. Configuration validation still follows the format selected by the path.

Draft observation enumerates the editable tree on each request so additions, moves, and deletions remain visible. Status, progress, and initial import share the same observation code. A snapshot binds the directory contents to the trusted baseline. Status classifies proposals without constructing a new plan document. Progress compares the fingerprint to the previous observation, while status compares it to the saved revision. Draft detection can stop at the first meaningful document. Publication and acceptance bypass cached file contents and reconstruct the fingerprint independently.

The declaration resolver keeps a pristine graph for each of the proposed and baseline views. The workspace, selected declarations, path membership, and set of changed files must all match. A change rebuilds that view, including transitive imports and cycles. File indexes remain reusable. Each query gets its own traversal state. Implementation export analysis additionally records the exact sources and absent candidates observed while finding module roots and manifests. Reuse requires every dependency to match. Warning grouping keeps first-seen order using a lookup by file and exact message.

At Trace level, filter for `plan.cache.lookup`. Group by `kind` and `stage_item` to compare `cached` hits and misses and their `duration_ms`. Nested lookups overlap. The events omit source text.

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

Import fingerprints the authored inventory with normalized line endings and the reconstructed baseline before moving their contents into a new draft. The preceding draft retains its own declarations and parsed structure for comparison. An amendment moves its imported design into the validation worker, which returns the validated design for the immutable review snapshot.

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

Automatic acceptance uses the session's tool approval mode at close. Interactive acceptance without a specified mode opens the question picker. Once the choices are resolved, Harness acknowledges approval of the exact revision and retains those choices. If a planning exchange is open, its normal close rechecks the reviewed source before installing Implement. Approval does not interrupt planning, and Stop prevents advancement. An acceptance comment becomes reviewer context in execution prompts. Revision decisions and completion carry an `ExchangeAnchor` so the timeline places them inside their owning exchange.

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

Plan and Implement share the same filesystem authoring layout. During Plan, Harness captures workspace sources and submission checks that the captures still match. During Implement, an amendment has a separate directory and capture records tied to its accepted revision. New captures use the implementation baseline. Submission validates the authored changes against that revision and requires a nonblank reason, which travels with the submitted diff. The sealed review remains available if the agent edits the draft again. Amendments have the same reviewer authority as initial plans. A rejection or request for changes leaves the last accepted revision binding.

Manual and automatic amendment acceptance share a task transition. The submission saves the amendment without replacing the current implementation contract. Automatic approval applies at normal exchange close and uses the resume choice from the submission. A failed or stopped submitting exchange leaves the amendment in review. Adoption clears conformance progress and findings from the previous revision. Explicit approval resumes implementation even if it was paused.

The exchange driver delivers the accepted revision's pending task entry in a new exchange after the submitting turn settles. The approval stays attached to the submitting exchange, which keeps its closing checkpoint. Resuming an already accepted task follows the same new-exchange path even when its saved entry still names the review exchange.

The provider receives a standing `<task kind="implement">` with the accepted design, revision, editable amendment directory, reviewer-selected checks and suite scopes, planned cases, manual actions, and outstanding findings. Review decisions carry their edits separately from turn instructions. Continuations keep the same task. At exchange close, Forge counts progress from all provider turns in that exchange and spends one unit of the shared allowance. Pausing stops automatic continuation. A pending review or required answer holds further work until the decision arrives.

The running root Implement invocation can write to the workspace, its revision's amendment directory and its execution's report directory under [the invocation's directory policy](permissions.md#access-and-approval). Its tool list includes plan completion and amendment tools, plus progress and blocking controls. Only a Goal task can call `goal_complete`.

The implementer runs validation through saved check definitions and reports the outcomes. The accepted revision's effective check selections, planned cases, and manual actions define required verification. Older revisions, checkpoint summaries, and suggested commands do not add requirements. Plan submission validates configured check names and explicit test targets without querying adapters. The implementer writes a nonblank UTF-8 `implementation.md` in the execution directory named in the task. This editable Markdown describes the result, decisions, manual verification and limitations. The directory belongs to the execution across amendments. Harness adds recorded check results and derives deviations from source.

The implementer calls `plan_complete({})`. Each attempt reads the current report and compares supported declarations and configuration against the accepted revision. Files outside the plan use the execution checkpoint as their baseline. A missing checkpoint limits coverage and marks the report incomplete. An unavailable required comparison blocks completion. A pending amendment returns `review_pending` before comparison. An unsubmitted draft has no bearing on the accepted contract.

One worker builds an `ExecutionComparison` from the union of accepted files, planned deletions, and checkpoint candidates. A request-local reader supplies the same observed bytes or absence to contract checks and export resolution. Conformance consumes the findings. Report projection consumes the same declaration pairs, internal additions, and differences, then binds the current report and explanations to the accepted revision. The original revision remains part of the execution history.

The broker can reuse the last successful comparison while awaiting explanations. It verifies execution identity, accepted revision and digest, checkpoint identity, candidate membership, and the stamps or absence of every observed source and export dependency. An unstable observation disables reuse. A retry validates explanations again. Settlement independently verifies current source digests, including export dependencies, under the existing task and workspace checks before saving the report.

For differences, Harness returns `explanations_required` with file IDs and findings and leaves the turn editable. The implementer fixes unintended changes or retries with `plan_complete({"explanations":[{"ids":["…"],"reason":"…"}]})`. Each ID binds the accepted revision, path and both comparison sides. Every current ID needs exactly one nonblank reason. Stale IDs trigger a fresh response. This leaves the accepted revision intact. Use an amendment when the plan itself needs another review.

Once the comparison matches or explanations cover all deviations, the broker records a terminal receipt bound to the task, requesting invocation, accepted revision, and checked file versions. A foreground exchange can contain several native invocations. At exchange close, the owner requires both the requesting invocation and the exchange's last turn to have completed normally. Under shared repository access it rechecks the file versions, verified source digests, task, and accepted revision. One transaction closes the exchange, saves the [execution report](plan-review.md#execution-reports) with its captured Markdown, checks, comparison sides and explanations, and retires the task. Duplicate delivery reuses the committed result. Restart recovery abandons requests whose native invocation did not settle.

The built host selects `state/vN/` using `storage::state::VERSION`. Running hosts retain their version lease. Save drafts needed in a new session before starting a host on a new version. Persistent settings and permissions live outside this state directory.
