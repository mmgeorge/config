# Plan review

A review that drifts from the submitted revision, or loses comments when a request fails, cannot serve as the approval gate for implementation. PlanReview therefore shows one captured revision, checks that revision again on every edit and decision, and keeps unsaved feedback through failures.

[Planning](planning.md) covers how a plan is written and what happens after acceptance. Editable-region and draft-comment mechanics are in [Buffers and rendering](buffers-and-rendering.md).

## Document

`forge-plan-review` pairs a document from `forge-plan` with its rendered Markdown, navigation index, and saved digest. Harness loads the working copy, frozen revision, or execution report and supplies access to the saved comments and viewed markers. The review store checks admission and revision identity before starting file analysis, releases its lock while the syntax engine runs, then checks both again before installing the result. A newer cursor action can supersede a walkthrough jump while the editor still receives the file patch.

The review crate matches annotations to canonical targets. Harness verifies the source digest and the previous annotation bytes before replacing the saved thread. It resolves attachments and delivers the review decision through the session owner.

Working plans, frozen revisions, and execution reports carry their owning plan store's analysis cache into rendering and navigation. A presentation matches the parser path, declaration text, and ordered callable owners and behavior blocks. Editing only an Algorithm or Change block refreshes the displayed rows and source mappings even when declaration analysis remains reusable. Visibility selection, annotations, and viewed state stay with the review. The broker retains up to 4,096 presentations within an estimated 8 MiB budget. Larger results render normally without retention. Rendering outside a cache scope uses the same builder.

The shared parser retains token maps for exact declaration and formatted text. The broker combines them with ordered behavior blocks for the selected revision. Highlighting uses display-only bytes and selects the Algorithm grammar separately. Temporary syntax repairs stay on private trees with restored source coordinates.

Submission validates the plan and saves its Markdown and navigation index. PlanReview loads these artifacts for the selected revision, verifies their identity, and projects the review into one compact block snapshot. The submitted overview appears in the author's order, followed by the generated Flows, declaration changes, Tests, and Checks sections where applicable. Manual checks appear where the author placed them in the overview.

The host renders narrative regions with the shared Markdown renderer and maps their visible spans to the authored row identities used by review anchors. When a review opens or refreshes, the host analyzes supported code fences and retains the results in memory by language and literal code. Reflow applies those captures at the new display positions before splitting the text into review blocks. Fences whose language is unsupported or whose analysis fails keep their Markdown code style. Declaration rows retain their diff coordinates.

Flows retain their authored Mermaid fences because the diagram view reads those rows to find and place diagrams. The editor asks the terminal for its cell dimensions and uses those dimensions with the available text columns to size the inline render. WezTerm reports cell sizes in points and includes its display scale. Forge fits the vector drawing to the available pixel width and pads the raster to whole cells. The editor reserves exactly those cells and conceals the Mermaid source. The source toggle restores the source rows, and the browser action opens a separate PNG at the drawing's natural dimensions.

The editor uploads each inline PNG with the Kitty graphics protocol and reuses its image ID while scrolling. A placement crops the visible slice along cell boundaries. Before Neovim scrolls the terminal rows, the view removes the old placements so WezTerm can erase them at their original coordinates. The view places the new slices at the end of the same redraw. If a font or split size change means the cached image no longer fits the cell grid, the view requests a new render. The diagram view keeps a single cursor stop at the image anchor and advances past the concealed fence rows in either direction.

The editor projects the Checks table from typed invocations at the attached view's width. It replaces the saved check blocks without changing their identities or the canonical text and line index used to verify a revision.

Modified files contribute changed chunks and enclosing declaration boundaries through the shared diff presentation. Later revisions send disjoint block patches compared by stable block identity. When tests are shown, Rust test declarations follow the visibility of the declaration and its enclosing module.

PlanReview hides behavior headings and opens `Algorithm` and `Change` bodies in full. A callable's fold hides every pseudocode row and leaves its signature visible. The review highlights pseudocode in both block types, using identifier coloring for abstract operations and repository calls. It parses `Change` prefixes into standard diff gutter signs and row highlights, then displays the statement with its pseudocode indentation. Shared rows use context styling, and elisions use comment highlighting. A row deleted from a previous plan revision uses the removal gutter and tint. Saved prose `Change` blocks remain readable with best-effort styling.

When declaration visibility compacts a container, Plan Review applies the replacement text before building its buffer row. Inline emphasis and removed text keep their byte positions only within the unchanged prefix of the original row.

Plan Review reads changed-file headings, counts, and canonical line offsets from the submitted plan. The navigation index records which combinations of declaration, test, and import visibility expose a changed row in each file. Explicit reference jumps can reveal hidden context. For older indexes the host derives visibility from the saved declaration diff when opening the review. The host renders complete change and test bodies on demand and reuses them across folds and section moves in the open document. Reopening requests the remembered expanded files with the initial projection.

Submission stores per-file declaration deltas in the revision's parsed design under `file_summary`, keyed by review path. Classification compares declaration tokens and saved behavior blocks, ignoring imports and comments. Folded and expanded file headings share the delta. Zero, unavailable, and missing deltas produce a bare file heading. When a submitted revision has a summary from the earlier counting rules, opening the review recalculates its delta from the saved sides and keeps it in the open file inventory.

The host marks file folds closed in the initial projection. The Lua review document keeps file fold choices in editor memory by Harness session, plan, and file fold ID. A reopened review applies those choices before rendering its first frame, including when a new revision moves a file heading.

When a clean review reopens, the controller keeps the loaded buffer's text and filetype while the winbar shows the loading state. The comment renderer compares the new projection with those rows and writes only changed ranges. An unchanged reopen therefore avoids triggering text-change and filetype callbacks.

PlanReview and batched pull-request review use `forge_diff::presentation::file_review` to resolve change targets and partition files. Progress belongs to the captured comparison: a file has a whole-file default and exceptions keyed by changed line on the old or new side. A normal command on a changed row uses its raw hunk. A hunk heading expands to the raw changes it represents. A partially viewed file appears in both sections, but each changed row retains its canonical identity and appears on only one side.

Status and both review views share the Visual row collector. It skips folded interiors and selects a file heading only if no body row of that file is selected. The review host resolves the selected blocks against the published revision and changes only their changed lines. PlanReview saves progress atomically beside the plan as `review-viewed-v2-<saved-digest>.json`. Working and historical views of that revision read the same progress. A new revision starts unviewed. The version in the filename isolates hunk progress from older whole-file markers. Neither format overwrites the other, and changing the marker format does not require a fresh session store.

PlanReview displays the ordered comments from `docs/walkthrough.json` in read-only Markdown cards inside Changes. Each card's top border shows its step count and plain-text title. Entries without a title use `Walkthrough`. Each card sits immediately after the complete declaration and before any function pseudocode. The first comment for each file determines its place within its viewed or unviewed group. Files without comments follow in dependency order. In Public view, a walkthrough keeps its file heading, anchored private declaration, and associated behavior visible. Reviewer renames update symbol anchors and refresh the authored walkthrough text.

PlanReview identifies file blocks that cross the Viewed Changes heading during publication. The shared buffer view restores positions on those blocks by editor row and byte column, just as Status does when staging removes a block from its section. Each window captures its own position and scroll state at the commit boundary.

The first attached view owns the review width until it closes. A view change stages the affected view and borrows the resulting width while preparing the projection. Reflow reads editable region revisions and input sequences from the current document blocks so the projection retains the editor's existing edit anchors. The host applies the view change after the document accepts the patch.

Every parser and projection splits plan text into rows on LF, and a decoration computed from text that kept a CR would extend one byte past its row. Authored artifact text therefore enters a plan with LF line endings: `design_artifact::lf_line_endings` converts CRLF and bare CR when `authoring_import` reads the planning directory, whose fingerprint still binds the raw bytes. Plans stored before that conversion still open, because the review renders the Flows section's Markdown from the same rows it displays.

Declaration comparisons first match unique Tree-sitter callable owners, then run the histogram matcher on the gaps between them. This follows Git's [patience](https://github.com/git/git/blob/c51408889c3b372814bc20b9431c3b74d0d268eb/xdiff/xpatience.c) approach, with callable identities as anchors. Removed-row navigation opens the previous proposal, or the source baseline on the first submission, and never the current worktree.

The plan's `working_path` still identifies the host-owned rendered review, not the agent's authoring directory. The native controller requests schema inspection through its captured document owner; `review_document::action` serializes that reviewed document into a read-only buffer rather than loading the current draft. Later edits under `plan-workspaces` therefore change neither the displayed declarations nor the inspected schema.

A review opened or reopened in a new tab draws no number, sign, fold, or status column of its own window (`open_review_tab` in `native_controller.lua`). `tabnew` copies the window it runs in, usually a Harness transcript or composer whose columns belong to that view, and showing the review buffer again restores the columns of the last window that showed it, so a review reopened with `op` once drew the transcript's two-cell sign column and sat two columns to the right of where it first opened.

A body patch keeps the current annotation editor attached. The editor
projects changed blocks, reuses the retained rows and resolves discussion
placements against the new anchors before restoring the current selection.

## Execution reports

The Execution report row opens PlanReview with the captured Markdown and recorded checks. **Plan deviations** compares the accepted declarations and configuration with the implementation. It omits conforming files and uses the execution checkpoint for paths outside the plan. Each affected file carries the implementer's reason as a walkthrough thread, including for deletions. A shared reason appears on each file it covers.

The host reconstructs the document from the committed object. The usual diff renderer, walkthrough navigation, folds, viewed state, discussions and feedback apply. Report annotations and viewed markers belong to the report's own digest. Editing the source, deciding the plan and changing check selections are unavailable.

## Navigation

The review retains gap extents with its loaded files, keyed by declaration
interval and visibility filter. The projection checks both sides of a paired
interval and uses the captured side for an isolated reference excerpt.
Revealed rows participate in source highlighting and folding. They take no
line in the saved plan, so expanding a gap preserves later annotation anchors.

The PlanReview winbar shows visibility filters and read-only or unavailable states. The document counts draft and saved review comments as it renders annotations, so folding a thread does not change the count. The winbar puts a positive count just left of `? help`. The help popup reads the registered commands and configured bindings. Walkthrough progress stays on the cards. The review buffer routes the shared Harness effort commands to the session that owns the plan without showing the model in the winbar. Question editors bind the shared prompt controls to Ask. Feedback and decision editors bind them to the planner.

Press `z` or `]w` for the next walkthrough step and `y` or `[w` for the previous step. Starting forward goes to the first comment, and starting backward goes to the last. Steps follow JSON order, so a jump can return to an earlier file. Navigation stops at either end. A jump loads a deferred body, opens the destination folds, and places the cursor on the frame. Files opened by earlier jumps stay open. When the cursor is already inside a frame, navigation starts from that frame's step.

`.` and `open` resolve the selected token through saved Tree-sitter coordinates. A target inside the plan is revealed in PlanReview, opening folds and restoring omitted context. A target outside the plan opens its real source buffer.

Go to definition and reviewer rename resolve identifiers in both `Algorithm` and `Change` rows. An authored removal in the current proposal still belongs to that proposal. The rename edits its identifier at the saved byte column, preserving the diff marker.

Source-backed definitions use an already-running project language server on demand. Rust supplies the real path, digest, position, and filetype, Lua loads the file into a hidden buffer and requests `textDocument/definition` without autostarting a server, and Rust validates the document, revision, view, and digest before mapping the result. Requests have a five-second deadline, discard superseded results, and are never cached. No generated source, stub project, or dependency download is involved.

Inline-code identifiers in prose resolve against the complete proposed declaration index. Unique matches get their declaration-kind color, and ambiguous names open a chooser. An unmatched name may query `workspace/symbol` on at most four existing clients, with at most 256 results each and a five-second deadline. That query excludes captured files, so deleted declarations cannot reappear.

Row styling borrows the saved navigation anchors. Projection assigns each visible target its rendered line and byte span when it adds the target to the review document, including the source location and label used by inline symbols.

## Review edits

When a matched callable gains a behavior block, Plan Review compares its complete plain
signature on both sides. An identical signature gets one modified row with both source
line numbers. The projection builds that row with its final gutters and emphasis. The host retains the baseline row and its canonical offset. The editor omits
that row's text so the cursor skips it, and still renders comments anchored there.
File and hunk counts describe the raw diff.

Reviewers can rename declarations and delete tests in place. A rename highlights every span it rewrites while the reviewer types the new name, and entering the name opens a confirmation with that preview still on screen, so nothing changes until the reviewer confirms. When no other proposed declaration shares the name, `references::narrative_mentions` rewrites every whole-identifier occurrence: inside any inline-code span, such as a signature or a qualified path, on every row of a fenced code block such as Usage, and anywhere in a test description, while a longer identifier that starts with the name stays. A name several declarations share is rewritten only in an inline-code span whose whole content resolves to the renamed declaration alone. `PlanReferenceIndex::resolve_planned_module_imports` binds a planned file's relative import or re-export, such as a TypeScript barrel's `export { name } from "./module"`, to the planned declaration it names, because the workspace resolver cannot read a file the plan only adds; the rename then rewrites that export too. A name that already exists in the scope is refused with only that reason, before the confirmation opens: `references::names_in_scope` collects the declarations, local import aliases, and Lua function owners of the renamed symbol's scope from the proposed file, which holds the declarations the workspace file already has as well as those the plan adds, and the preview carries them as `existing_names`, so `entity_rename.proposed` refuses an entered name in that list without asking, and `PlanReferenceIndex::renamed` refuses the same names when a rename arrives anyway. The confirmation returns to the review in the mode the rename began in, rather than the Insert mode the name input is still ending when its submit key opens the confirmation. A saved comment keeps its rows across an edit: `review_annotation::relocate_row` matches each row by its navigation target, label, and rendered text nearest the old offset, and falls back to the same offset, because prose rows share their section's target and the section heading would otherwise capture the comment. `session.active.plan.test.delete` removes only the selected inventory entries, and `session.active.plan.check.update` changes the plan's check selection through the same versioned path. Planned tests feed the check preview, so a test deletion is a check-selection edit that removes only tests: `PlanFileStore::update_checks` recomputes the preview and persists the full render of the edited document, which the next review capture compares against. Each edit validates the captured view and source version and returns an updated projection, so the review never reloads. Confirmed deletions show immediately and restore on failure; an edit that commits but cannot refresh the open projection reloads the review from the committed plan.

For directory-authored plans, reviewer edits update authored files through the same recoverable artifact transaction. The editable directory and rendered review remain separate: ordinary agent edits never rewrite an existing submitted review, and a dirty directory requires resubmission before acceptance. Intervening draft edits reject a reviewer write rather than being overwritten.

A model can submit a newer revision while a review is open. The review is a snapshot of one revision, so its edits never rebase: a save or edit that reaches the host after the source changed is refused with the reason. Only a newer model revision is a new submission; review edits keep the model revision, and their own replies update the review. When the session's plan record names a newer model revision awaiting review, a review shown in a window reloads to it in that window, without a new tab or a focus change. A hidden or closed review stays hidden, one notice says `Plan revision N is ready · op`, and `op` reopens it the same way. A task that accepts plans automatically gets no such notice, because the host accepts the revision without the reviewer. Unsaved draft comments move to the new revision's line with the same text, nearest their old position; drafts the host already saved take the host's re-anchored lines, and any draft whose text no longer appears is reported with its text. Review edits queued for the replaced revision are discarded with a notice.

The editor keeps at most one `<leader>v` visibility toggle in flight. Presses made while it waits are counted, and an odd count sends one more toggle after the reply, so rapid presses end in the state their parity selects. Every projection action applies its returned patch whenever the patch's base is still the replica's revision, even when a newer input made the capture stale, because the host has already applied the action; staleness suppresses only the cursor effect and callback.

The plan keeps an ordered `manual_changes` list of review edits no planner prompt has yet received in a revision that replaced them, which acceptance, revision feedback, and resumed execution show to the agent. Review edits reach that list only through the task command owner: the service turns `session.active.plan.entity.rename`, `session.active.plan.test.delete`, and `session.active.plan.check.update` into `TaskCommand::EditPlan`, `BrokerObserver::prepare_owner_plan_edit` appends the edit with `record_manual_changes`, and the broker refuses those methods, so no edit lands where the delivery record and retirement below cannot see it. A review shows exactly what acceptance executes, so every prompt to the planner while edits or saved comments are pending carries them. A change request carries them as `<plan_review decision="changes_requested">`, and a plan discussion carries them as `<plan_review decision="pending">` beside the user's message, with instructions to keep the edits and address the comments in any revision. The broker records what each prompt delivered in the plan directory's `review-delivery.json`, keyed by the model revision the prompt saw. When the next submission commits, `commit_plan_submission` retires the delivered edits and comments, keeps the undelivered ones in `manual_changes`, carries each undelivered comment to the new revision's annotation store when its rows still resolve there, and keeps the bodies of those it cannot place in `unplaced_review_comments`. The editor names the items that stay pending in one notice on the new revision, and the next prompt delivers the unplaced comments as text. Nothing is dropped silently, and no delivered edit is replayed at execution. Check selections and test scopes in it are the net difference from the submitted revision: an entry that restores the submitted choice removes the earlier one. The accepted-plan input carries the effective check selections and test scopes so the implementer can run the requested checks. Each edit advances the review digest, while submitted snapshots stay unchanged. Accepting or requesting changes freezes the reviewed document when the reviewer made an effective change. Amendment reasons appear alongside the submitted diff.

## Annotations and questions

The annotation projection inserts comment and answer rows into the review buffer.
On a background answer update, Forge tracks the reader's cursor through the text
edit. If Neovim already kept it at the tracked position, Forge leaves it alone.
Otherwise Forge restores it before adding the new virtual lines. Setting the
cursor after painting the cards forced a second layout pass that could crash
Neovim while it measured the virtual lines.
The host renders plan narrative with its authored neighbors before inserting annotation
rows. Comments and answers use their own Markdown projections. Each decoration
is relative to the projected body, so inserted borders and neighboring content keep
their own styling. An editable comment keeps its authored rows for draft capture.

Plan Review stores the card bodies as buffer text. Extmarks draw the headings and footer
as virtual lines and the side borders as virtual text. The footer follows the last
physical row of the rendered body.
The follow-up popup uses that same display anchor. Native cursor movement and Visual
selection therefore operate directly on the bodies. The popup reads the selection before
leaving Visual mode. For diff rows, PlanReview and Status use the same region, excerpt,
and caption formatter. PlanReview supplies the saved comparison's coordinates and signs
from the displayed rows, not the raw plan offsets. The annotation stores the excerpt with
its comparison version, so moving a file or reopening the review does not require reading
the worktree. Selections outside a diff thread or diff row use the timeline's quote formatter. `draft_comments.input_target`
captures the selected source range or the message under the cursor. For a follow-up it
uses that message as the parent and the thread's final footer as the popup anchor.
For an empty body row, the review positions the idle cursor after the virtual border
and restores the logical end of line before input so motions, yanks, and quotes use
the same bytes as an ordinary empty row.
Opening a review starts its saved discussion cards collapsed. The source
comparison uses the plan ID and saved digest, which holds canonical source
lines stable across display changes. For a generated walkthrough, the
anchor also identifies the step within that saved revision. The card retains
its generated head when the discussion opens.

`A` opens the shared discussion composer on the selected plan source or walkthrough.
New discussion sessions start read-only.
The first send uses the owning plan session as the fork source and includes
the captured plan selection. The editor names the session from the saved plan
source range or the selected file and diff coordinates. The host supplies the
file path even before the diff loads. The generated walkthrough text is
included when the discussion starts on that card. Subsequent prompts use the fork's
native conversation. The Harness history owns those prompts and responses,
while the reviewed plan revision owns the thread and its ordered exchange
references in a separate JSON file. The editor fetches the linked exchange
bodies on expansion. Archiving the thread leaves the fork and its history
unchanged. Pending fold choices
belong to the review digest. A second toggle can keep the file closed when
the response arrives. Plan and execution report changes share the review
partition order and selection handling with pull requests.

`C` adds feedback to the reviewed revision. When the cursor is in an AI
discussion, the feedback captures the rendered discussion through the
selected message. A generated walkthrough head can supply its context even
with no AI conversation. Forge retains that context separately from the
reviewer's authored text and attachments in `annotations-<digest>.json`.
On confirmation, the composer waits for the annotation write before publishing
the feedback card and closing. A failed write leaves the draft available to retry.
The planner receives it through the existing revision submission flow.
Feedback formatting finishes before the broker changes plan state, so an
invalid anchor cannot drop comments from a revision.

## Decisions

`oY` checks the working review's plan ID and digest through `session.active.plan.freshness`.
The host compares the captured source digests and proposed destinations with the workspace
or the execution checkpoint. When it finds stale paths, the editor lists them in the shared
`y/n` dialog. `y` submits a change request with the review feedback and asks the planner to
refresh and resubmit. `n` leaves the review open. Acceptance checks the same sources again,
and a `plan_stale` response carries the paths if they drifted while the reviewer was deciding.
`oN` sends the review feedback directly. The host includes any stale paths in that revision
prompt so the same turn can reconcile the workspace changes and address the feedback.

Only one decision can be pending at a time. Submitting a decision checks that the plan and buffer still match the captured revision and keeps the review open until the host answers. An accepted decision hides the review and focuses the Harness composer. A refused one leaves the review and its unsaved feedback in place and reports the host's full reason in an error notice wrapped to the notifier's width, which the notification history keeps. The decision popup drains keys already in the typeahead when it opens and discards keys that arrive within the focus-taking settle interval, including keys a key-hint plugin feeds back rather than types, so a repeated `oY` does not become comment text or submit it. Harness never opens PlanReview automatically.

Accepting nonempty inline comments uses the same revision feedback as requesting changes. Each comment retains its saved source anchors and any associated question-and-answer thread. Question-only threads do not become revision instructions. `PlanAcceptance` retains the captured comments until execution choices are confirmed. Harness then revises the plan instead of entering implementation.

`TaskSnapshot.auto_accept_plan` controls acceptance independently of the plan lifecycle. `/plan accept on/off` changes it without replacing the task or invalidating an active provider turn. New Plan tasks start with it off. Toggling it does not approve a revision already in review. Complete submissions consult the current flag and bind approval to the submitted revision and its invocation. The exchange owner applies that decision at normal close, using the session's current tool approval mode. Execution inherits the planning task's policy. Clearing or replacing the task discards it.

`TaskSnapshot.plan_execution` retains execution settings and review context separately from acceptance policy. Entering execution copies the tool approval mode, executor, and compaction choice into that record. A later revision can reuse the settings without asking again. Automatic approval does not create an execute command. Exchange close checks that the approved revision still matches the working plan and workspace and that the originating invocation finished normally. The input coordinator only resumes explicit review decisions already recorded on the task.

Review decisions leave the originating exchange closed. Requesting changes starts a new exchange with the feedback. Accepting an execution amendment resumes the same task in a new exchange, even when implementation was paused. Rejecting an execution amendment keeps the prior contract and starts a new exchange if implementation resumes.

Once execution authorization is complete, the review command acknowledges the exact decision. If a planning exchange is still open, it owns installation and rechecks the review digest and workspace sources at normal close. The timeline distinguishes the recorded decision from installation. A failed or stopped exchange cannot start execution. Repeating the same selection observes the original decision without scheduling another exchange.

After submission, a prompt for the selected waiting Plan task becomes a plan discussion. A successful edit there applies `ChangesRequested` and requires a new submission or question before completion.

## Question picker

A question-only turn saves `PlanElicitation` under an `AwaitingInput` plan and opens the shared picker across the bottom of the Harness surface. Question pages show each choice and its description. `C` adds instructions to an answer, while `A` asks about the highlighted option without answering. After the final answer, a review page lists every answer before the provider resumes.

The host can publish acceptance questions before it replies to the review decision. The editor holds them while the review tab is active and presents them when the decision returns focus to Harness.

Ordinary questions use the session question controller. Each confirmed answer commits independently and enters the input journal. Clarification remains pending and receives an attributed `question_reply`. The `question_revise` tool changes only a pending question and fences stale choices. The model may withdraw a question with a reason, and only the user can answer it. In the plan acceptance picker, confirming the last choice closes the picker and requests continuation once the host has saved the answers. If a save fails, the question can be retried before continuation.
