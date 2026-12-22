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

## Minor changes and bug fixes

Use for localized edits touching a few files in one module. Skip `research`, `worker`, `documentor`, and the other `review-*` subagents:

1. **Investigate.** Read directly when only a few known files are involved, or fan out `explorer` calls if tracing the bug or callers spans many files.
2. **Fix and test locally.** Edit directly and run targeted tests (reproducing failures first when practical).
3. **Logic review and final polish.** Spawn `review-logical` on the diff to catch narrow fixes, monkey-patches, or over-defensive code. Fix substantive findings and rerun affected tests if behavior changed, then run enabled lint, format, and final build last.

## Research-only tasks

Use when no code edits are requested. Never spawn writers or run checks:

1. **Small lookup:** Answer directly when facts live in a few known files.
2. **Broad discovery:** Fan out parallel `explorer` calls for distinct factual questions.
3. **Deep analysis or options:** Pass verified `explorer` findings into `research` calls, then synthesize the answer locally.

## Substantial changes

Use for multi-module features, large refactors, shared-contract migrations, or accepted plans:

1. **Initial investigation:** Define initial scope locally, fanning out parallel `explorer` calls for broad factual questions.
2. **High-level breakdown (very large tasks):** Define the high-level parts first, then fan out parallel `research` calls with the full parts list, bootstrapped context, and each child's assigned part. Synthesize the final architecture locally.
3. **Implementation waves:** Divide edits into disjoint file-ownership slices and launch `worker` and `documentor` children in parallel. Workers only edit files.
4. **Wave gate:** Wait for the wave to finish, resolve any escalations, and decide whether to run another wave or start checks. Write all initial code before running checks unless a multi-phase plan genuinely warrants mid-way verification.
5. **Batched validation:** Run targeted tests locally, saving formatting, linting (if enabled), and the final build for last. On failure, collect all failures and fix them together (directly for simple fixes, via `worker` only when large), rerun only the failed tests, and rerun the rest only after those pass.
6. **Parallel final review:** Start only after all implementation agents have finished and verification has passed. Spawn `review-completion`, `review-dead-code`, `review-logical`, `review-style`, and `review-tests` in parallel with the original task or plan and the diff. Fix substantive findings and rerun affected tests if behavior changed.
7. **Final polish and build:** Run configured format and lint checks (if enabled), rerun affected checks if fixes changed source, run one final build if required, and report unverified behavior separately.
