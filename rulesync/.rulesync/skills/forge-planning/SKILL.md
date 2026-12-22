---
name: forge-planning
description: >-
  Investigate, design, review, and submit implementation plans. Use only when
  Forge Harness supplies a planning directory for a Plan task or an amendment
  during Implement. Covers revisions, declaration proposals, behavior blocks,
  design artifacts, test coverage, and submission diagnostics.
targets:
  - '*'
---

# Planning

Author the plan inside the supplied planning directory using normal read tools and your file-editing tool (such as `apply_patch`) with absolute paths. Never write planning files with shell commands such as `Set-Content`, `Out-File`, or output redirection.

## Amendments during Implement

When the accepted contract needs to change, edit the separate amendment directory in the standing task block. Capture existing files there with `plan_capture_file` and include a nonblank reason in `plan_submit`. End the turn after successful submission. Harness keeps the accepted revision binding until the reviewer accepts the amendment.

## Workflow

Preserve drafts and reviewer edits across revisions and amendments. Follow the `multi-agent` skill’s standing rules. Keep small tasks local. When scope or design changes, revisit affected assumptions, reassess delegation, and review the revised plan as a whole.

1. **Understand the request.** Read the full conversation and review feedback. Separate agreed outcomes and constraints from suggestions and open questions. Retain earlier requirements unless superseded. After a baseline refresh, compare changes against existing proposals.

2. **Investigate.** Trace symptoms to their owners and affected consumers. Compare related implementations, contracts, and tests.
   - For broad discovery, give parallel `explorer` agents distinct factual questions.
   - For deeper analysis, pass verified findings to `research` agents to evaluate alternatives and tradeoffs. Reconcile their findings locally.

3. **Design the simplest complete change.** Consider adapting inputs to shared mechanisms. Compare alternatives against the same requirements. Preserve compatibility and intentional differences. Plan removal or migration of obsolete code, callers, tests, and docs. Use `question_ask` for consequential decisions the evidence leaves open.

4. **Author the plan.** Capture existing files with `plan_capture_file` before editing their proposals. Include cleanup in `files/`, then write all five `docs/` artifacts. Read the [overview examples](references/overview-examples.md) and [walkthrough guidance](references/walkthrough.md) before drafting those files.

5. **Review.** For substantial plans, give independent read-only reviewers the agreed scope, proposals, and design files. Run these reviews in parallel and resolve substantive findings before submission.
   - `review-completion` checks requirements and affected consumers.
   - `review-logical` challenges assumptions and unnecessary complexity.
   - `review-dead-code` identifies missing cleanup.
   - `review-tests` checks coverage of the agreed behavior.

6. **Reconcile and submit.** Recheck the conversation. Match each agreed outcome to a proposal and supporting evidence or planned verification. Resolve gaps and contradictions across artifacts. Verify the draft with `plan_status`, then call `plan_submit` with the active `plan_id` and any required reason.

Correct ordinary diagnostics in place and resubmit. If Harness requires recovery, report the failure and stop. On success, report that the plan awaits review and end the turn. Resubmit any further edits. Wait for execution instructions before changing repository files.

## Directory layout

```text
<planning directory>/
  docs/overview.md   design narrative (starts empty)
  docs/flows.md      runtime flows (starts empty)
  docs/tests.md      test coverage (starts empty)
  docs/checks.md     ordered check invocations (starts empty)
  docs/walkthrough.json   ordered inline review comments (starts as [])
  files/<path>       one proposal per added, modified, or deleted repository file
```

`docs/` holds only these five files and no subdirectories. `files/` mirrors repository-relative paths (`src/main.rs` maps to `files/src/main.rs`). Any extra entry fails submission. Harness stores captured originals and review snapshots outside the planning directory.

## File proposals

Source proposals contain declarations, complete signatures, and documentation, never executable bodies. Configuration proposals contain complete file contents. Keep the design proportional to the request, verify cohesive ownership, and expose only what callers need.

- **Existing file:** Call `plan_capture_file` with its repository-relative path (no destination argument) before proposing changes. Harness extracts declarations into `files/<path>` and returns the absolute proposal path and a read-only original. Read the proposal and edit it in place: add `Change` under callables with changed behavior, add new declarations, and delete removed declarations. Capture refuses to overwrite an uncaptured proposal at that path, so never hand-write a proposal for an existing file.
- **New file:** Create `files/<path>` directly with its declarations, documentation, and behavior blocks.
- **Deleted file:** Capture the file first, then delete its proposal. Deleting a proposal you created withdraws the addition.
- **Renamed file:** Capture the file first, then move its proposal to the new path.

Repeated capture preserves edits and planned deletions. Restoring a proposal to its captured original withdraws the modification.

### Behavior blocks

Add one `Change` under the exact callable whose body changes. Use a full `Algorithm` for new behavior or a rewrite of most of a callable's control flow. Give each callable at most one behavior block and leave unchanged callables without one. Harness validates supplied blocks independently of file renames. Name used symbols such as `Draft::revision` inside the block itself, and omit `Calls`, `Constructs`, and `Accesses` sections.

Place the standalone `Change` or `Algorithm` heading directly below the signature, indent its body, and leave a blank line after the block.

Use the `academic-pseudocode` skill for compact, language-independent notation (`←`/`<-`, explicit `Type(field = value)` construction, `#` comments only, no prose statements) and elided `Change` diff prefixes (`- `, `+ `, two-space context, `...` elision). Keep each side of a `Change` hunk structurally complete, give self-anchoring swaps zero context lines, include a context line or unprefixed `#` anchor for insertions or changed headers, and for repeated parameter threading show one representative swap with a `#` anchor naming the remaining scope.

Harness validates statement syntax and control structure.

```text
/// Persist a draft and publish it to readers.
pub fn save(&mut self, draft: Draft) -> Result<()>;
Change
  ...
  # before storing the draft
  + if self.is_stale(draft)
  +   return stale_revision(draft.revision)
    self.database.store(draft)

/// Revision recorded when a draft is stored.
pub struct StoredRevision {
  /// Monotonic revision number of the stored draft.
  pub number: u64,
}

/// Report whether the stored draft supersedes the candidate.
fn is_stale(&self, draft: &Draft) -> bool;
Algorithm
  stored ← self.database.revision(draft.id)
  if stored is none
    return false
  return stored.number > draft.revision
```

### Documentation comments

Document every declaration the plan introduces—including struct fields and enum variants—directly above the declaration and above its attributes. Use the language's doc-comment syntax (`///` in Rust, `/** */` in TypeScript) and never start a doc comment with `"Returns"`.

## Design files

### `docs/overview.md`

Match the section depth, subsectioning, and plain declarative tone in [references/overview-examples.md](references/overview-examples.md). Write the overview as a standalone specification without referring to the user, prompt, or conversation, and keep it consistent with `files/`.

Submission requires only non-whitespace text, and PlanReview renders the submitted Markdown in authored order. Use `# <Short plan title>`, `## Objective`, `## Background`, and `## Design` as the default structure, adapting headings only when the change warrants it:

- **`## Objective`:** State what the change accomplishes and what remains unchanged. Leave verification and test strategy to `docs/tests.md`.
- **`## Background`:** Describe current behavior and the concrete problems or coupling it causes. When several distinct failures exist, list them as bold-lead bullets (see Examples 1, 2, and 4).
- **`## Usage`:** Include whenever user- or caller-facing behavior changes. Describe UI or workflow interactions and their observable results in prose (see Example 1). For APIs, commands, config entries, or shortcuts, include a short fenced snippet with expected results (see Examples 2–4). Omit this section for purely internal changes (see Example 5).
- **`## Decisions`:** Include whenever the plan chooses between real alternatives. Frame each bullet as `- **<Choice> instead of <alternative>.** <Why the alternative fails or costs more.>`, and place external protocol or documentation links here where they justify a constraint rather than appending citations to every paragraph.
- **`## Design`:** Open with a one-sentence architectural lead-in explaining how the central objects cooperate. Break multi-part designs into `###` subheadings by component, ownership boundary, or capability boundary, keeping each paragraph focused on one concern. Write declaratively in active voice rather than as an imperative checklist, describe important failure cases and compatibility boundaries, and leave file-by-file module layouts, per-callable mechanics, and incidental wire keys to `files/`.
- **`## Manual checks`:** Include only for observations automated checks cannot establish. Every dash-list item under this heading becomes a manual action for the implementer, so omit the section rather than writing `"None"`. Indent list continuation lines by two spaces.

```markdown
# <Short plan title>

## Objective
<What the change must accomplish and what stays unchanged.>

## Background
<Current behavior and the specific problems it causes.>

## Usage
<How a user or caller invokes the change and what they observe: plain prose for UI workflows, or a short fenced snippet for APIs, commands, or config.>

## Decisions
- **<Choice> instead of <alternative>.** <Why the alternative fails or costs more.>

## Design
<One-sentence architectural lead-in, followed by `###` subheadings by component or boundary for multi-part changes.>

## Manual checks
- <Action to perform and expected observation.>
```

### `docs/flows.md`

Write one `## Title` per independent runtime flow, a short description stating when the flow starts and what it accomplishes, and one closed ```` ```mermaid ```` block. Keep independent lifecycles separate. Use `sequenceDiagram` for cross-owner flows, `flowchart` for branching within one owner, and `stateDiagram-v2` for lifecycle transitions. Write headings, descriptions, and diagram labels in plain English with concrete verbs rather than `"X triggers Y"` stubs or compressed internal jargon.

````markdown
## Export price history as Parquet

When an analyst chooses Parquet in the export menu, the server streams paginated bars into compressed row groups directly on the HTTP response. If the bar cursor fails mid-stream, the server aborts the response without writing the footer so the browser reports an incomplete download.

```mermaid
sequenceDiagram
    participant Browser
    participant Handler as Export handler
    participant Cursor as Bar cursor
    Browser->>Handler: GET /export?format=parquet
    Handler->>Cursor: Open paginated bar stream
    loop Each batch
        Cursor-->>Handler: OHLCV bar batch
        Handler-->>Browser: Compressed Parquet row group
    end
    alt Stream completes
        Handler-->>Browser: Parquet footer and close
    else Cursor fails
        Handler--xBrowser: Abort stream without footer
    end
```

## Deliver queued webhooks

A background worker claims due rows from the outbox table and posts signed HTTP requests to each subscriber. Successful responses mark the row delivered, transient failures schedule backoff retries, and rejected payloads move straight to dead-letter status.

```mermaid
flowchart TD
    Claim["Claim due outbox batch"] --> Post["POST signed payload with delivery ID"]
    Post -->|2xx| Delivered["Mark delivered"]
    Post -->|4xx except 429| Dead["Mark dead immediately"]
    Post -->|5xx, 429, or timeout| Check{"Attempts < 8?"}
    Check -->|Yes| Backoff["Increment attempts and schedule backoff"]
    Check -->|No| Dead
```
````

### `docs/tests.md`

Write one `## path/to/file` heading per file with test entries in the format below, using `new`, `modified`, `removed`, or `reused`. Name each test by the title its source declares, optionally preceded by its enclosing group titles. Describe the scenario and expected result at the owning boundary, choosing isolated or integration tests to match the behavior verified. Omit `[target: ...]` unless the same test name matches cases across multiple test checks. A target is a test check's ID or label from `check_definition_list`, never a runner or tool name.

```text
- new `exact_test_name`: scenario and expected result.
- new `exact_test_name` [target: unit]: scenario and expected result.
```

### `docs/checks.md`

Write one `check_run` request as a JSON object per line, in execution order. Use `check_definition_list` to inspect supported operations and selectors. For example, `{"check":"rust-build","operation":"run","select":{"type":"all"}}`. Do not list fixes or rely on inferred prerequisites. The scenarios in `docs/tests.md` do not schedule checks.

### `docs/walkthrough.json`

Read [references/walkthrough.md](references/walkthrough.md) before writing `docs/walkthrough.json`. It holds an ordered JSON array of `{ path, symbol, title, comment }` entries that sort `PlanReview` files by earliest comment index and surface anchored private declarations in `public_only` mode.

## Prose

Apply these guidelines across `docs/overview.md`, `docs/flows.md` (including Mermaid labels), and `docs/tests.md`. Write for an engineer who is new to this codebase. Build intuition for how the system works: ground every claim in proposed implementation, explain what the system does and why its boundaries exist, and connect paragraphs by cause and consequence.

- **Write in a calm, developer-to-developer voice.** Explain constraints matter-of-factly as operational realities.
- **Keep paragraphs focused and prose-first.** Split heavy clauses into short sentences, and explain related components in subsequent paragraphs—using bullets or tables for parallel items, ordered steps, or comparisons.
- **Prefer active voice.** Name the acting component (*"The draft store invalidates the cache on save"*) rather than hiding ownership in passive voice (*"The cache is invalidated on save"*).
- **Use plain domain language.** Name real objects and actions in headings, prose, and diagram labels instead of leaking internal struct names, codebase shorthand, or stacked noun modifiers (write *"open conversation"* rather than *"live binding"*, and *"shut down the worker"* rather than *"collect the worker"*). Use exact code identifiers only when naming a concrete symbol.
- **Prefer present indicative for the design, and conditional mood for counterfactuals.** Describe implemented and target architecture with definite subjects in the present indicative (`The scheduler runs...`). Use conditional mood (`would`, `could`) for rejected alternatives or unmitigated failure scenarios.

**Choppy (disconnected facts):**

> `BuildRunner` compiles into `StagingDir`. Then it calls `Path::rename`. `DevHost` loads the binary from `ActiveDir`.

**Readable (causal flow in plain terms):**

> The build runner compiles each update into a staging directory and moves only finished binaries into the active directory. That keeps the running host from loading an incomplete or failed build.

**Jargon-heavy (internal shorthand and stacked modifiers):**

> Opening the model picker without a live binding triggers disposable workspace discovery and collects the private profile afterward.

**Plain English (concrete actors and actions):**

> When a user opens the model picker before starting a conversation, the host starts a temporary worker to fetch the available models, then shuts it down and removes its temporary profile.


## References

- [references/overview-examples.md](references/overview-examples.md): Five complete `docs/overview.md` examples across UI, backend, auth, plugin extraction, and internal optimization plans.
- [references/walkthrough.md](references/walkthrough.md): Schema and ordering rules for `docs/walkthrough.json`.
