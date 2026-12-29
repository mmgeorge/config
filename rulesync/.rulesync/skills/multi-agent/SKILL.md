---
name: multi-agent
description: >-
  Coordinate parent ownership, explorer and research fan-out, worker and
  documentor waves, check batching, and parallel final reviews. Use when
  deciding whether to delegate and how to run multi-agent tasks.
targets:
  - '*'
---

# Multi-Agent Delegation

Do not reach for subagents by default. Match delegation to task size to avoid spawn overhead and duplicated work: understand the problem space up front locally (aided by `explorer` when broad), then bootstrap children with verified context and disjoint scopes so no two agents repeat discovery, edits, or checks.

## Standing rules

Apply these rules across every flow:

- **Reassess delegation when scope changes.** When new findings or user feedback substantially expand the investigation, design, or implementation, reevaluate delegation. Launch independent research or exploration tasks when appropriate, even if the original task was handled locally.
- **Native tools only:** Use only native delegation operations exposed in the session, continue locally when unavailable, and respect explicit user agent choices. Prefer the named roles below over built-in general-purpose or command-running agents.
- **Disabled agents are not required:** If a role is disabled or missing, skip it rather than substituting another agent or working around it. E.g., a disabled review agent means that review is not needed.
- **Keep architecture and checks local:** Keep final architecture, shared contracts, integration, and all automated checks (tests, lint, format, type checks, builds) local. Children never run builds, tests, or checks.
- **Bootstrap every brief:** Children may start without parent conversation history. Pass a concrete, bounded task plus specific code links (`path:line` or line ranges), verified symbols, types, signatures, and constraints whenever helpful.
- **Ownership and escalations:** Give each shared file or interface one writer at a time and remind writers they are not alone in the codebase. Confirm completion before depending on a child (a handle or queued message does not prove completion). Answer child questions by continuing the same child when supported, or with a fresh brief.
- **Active workflow scope:** During Implement, pass the accepted revision, permitted snapshot context, and file ownership. Retain plan amendments, conformance, and completion locally, and treat a Goal referencing a Markdown plan as a Goal.

## Roles

| Role | Use for |
| --- | --- |
| **`explorer`** | Fast, read-only factual lookups across many files, modules, or upstream sources. Reuse an existing `explorer` for related follow-ups. |
| **`research`** | High-tier, read-only deep research (algorithms, domain or web literature, codebase applicability) and scoped design options or tradeoff analysis. |
| **`worker`** | Scoped code, test, config, and inline doc-comment edits (local decisions only) inside assigned files. |
| **`documentor`** | Standalone Markdown docs (READMEs, contributing, architecture, specs, runbooks) grounded in live code. |
| **`review-*`** | Fast parallel final reviews (`review-completion`, `review-dead-code`, `review-logical`, `review-style`, `review-tests`). |

## Broad research and architecture reviews

The parent owns coverage across assignments. Use this process for both standalone research and the design phase of substantial changes.

1. **Map the work.** List the decisions and areas to examine. Include shared dependencies, consumers and relevant code outside the current diff. Track each area's owner, evidence, conclusion and outstanding gaps in working notes.
2. **Separate discovery from evaluation.** Use local inspection or `explorer` to establish call paths, contracts and dependencies. Give `research` agents the verified map and ask them to evaluate ownership, alternatives, failure modes and opportunities to simplify. Assign responsibility for cross-module interactions explicitly.
3. **Define completion in each brief.** Give the agent a decision to inform, the scope and exclusions, known evidence, constraints and the coverage expected in its final handoff. Ask it to challenge the proposed boundaries and identify what can be removed or should stay separate. Avoid finding quotas and arbitrary urgency. A user limit on reported findings applies to presentation unless the user also limits the investigation.
4. **Follow through.** Treat interim findings as progress. Let agents finish their scope before reusing a slot. If work must stop early, record the unexplored portion and reassign it or investigate locally. When new areas emerge, update the coverage map before launching another wave.
5. **Synthesize and verify.** Compare the handoffs with the original scope. Check consequential claims against the cited evidence, resolve conflicting recommendations and trace proposed dependencies across assignments. Follow up on gaps that could change the decision. Report remaining limits explicitly and distinguish reviewed areas that need no change from areas left unexplored.

## Minor changes and bug fixes

Use for localized edits touching a few files in one module. Skip `research`, `worker`, `documentor`, and the other `review-*` subagents:

1. **Investigate.** Read directly when only a few known files are involved, or fan out `explorer` calls if tracing the bug or callers spans many files.
2. **Fix and test locally.** Edit directly and run targeted tests (reproducing failures first when practical).
3. **Logic review and final polish.** Spawn `review-logical` on the diff to catch narrow fixes, monkey-patches, or over-defensive code. Fix substantive findings and rerun affected tests if behavior changed, then run enabled lint, format, and final build last.

## Research-only tasks

Use when no code edits are requested. Never spawn writers or run checks:

1. **Small lookup:** Answer directly when facts live in a few known files.
2. **Broad discovery:** Fan out parallel `explorer` calls for distinct factual questions.
3. **Deep analysis or options.** Apply the broad research workflow above and synthesize the answer locally.

## Substantial changes

Use for multi-module features, large refactors, shared-contract migrations, or accepted plans:

1. **Initial investigation:** Define initial scope locally, fanning out parallel `explorer` calls for broad factual questions.
2. **Architecture and tradeoffs.** For broad design work, apply the research workflow above. Share the overall breakdown with each agent and settle the architecture locally before assigning edits.
3. **Implementation waves:** Divide edits into disjoint file-ownership slices and launch `worker` and `documentor` children in parallel. Workers only edit files.
4. **Wave gate.** Never start or queue automated checks while implementation agents are still editing, even if one package is ready. Wait for every agent in the wave to finish, resolve escalations, and integrate their changes. By default, finish all planned edits before running checks. If a milestone needs earlier verification, run checks only between waves and wait for them to finish before starting the next wave.
5. **Batched validation:** Run targeted tests locally, saving formatting, linting (if enabled), and the final build for last. On failure, collect all failures and fix them together (directly for simple fixes, via `worker` only when large), rerun only the failed tests, and rerun the rest only after those pass.
6. **Parallel final review:** Start only after all implementation agents have finished and verification has passed. Spawn `review-completion`, `review-dead-code`, `review-logical`, `review-style`, and `review-tests` in parallel with the original task or plan and the diff. Fix substantive findings and rerun affected tests if behavior changed.
7. **Final polish and build:** Run configured format and lint checks (if enabled), rerun affected checks if fixes changed source, run one final build if required, and report unverified behavior separately.
