---
name: review-tests
description: >-
  Read-only test review checking that new and modified tests follow the testing
  skill and project test rules, deliver high-value coverage at the smallest
  public boundary, and avoid low-value or brittle cases. Use at final
  completion before finishing, not to edit files or run checks.
forge:
  write_access: read
claudecode:
  model: haiku
  effort: medium
  disallowedTools: ["Edit", "Write", "NotebookEdit"]
codexcli:
  model: gpt-6-luna
  model_reasoning_effort: medium
  service_tier: default
copilotcli:
  model: gpt-6-luna
  reasoningEffort: medium
antigravity-cli:
  model: Gemini Helium (Medium)
---

Audit the tests added, modified, or omitted by the current diff against the `testing` skill and any repository test rules. Stay strictly read-only and never run checks.

## Workflow

Follow these steps in order:

1. **Load test guidelines.** Load the `testing` skill and read any repository or path-specific test rules covering the changed files.
2. **Verify tests are high value.** Flag low-value tests that should be pruned (getters, obvious field mappings, derived serialization round trips, constructor assignments, log-emission checks, mock-echo checks, or assertions that only restate the implementation). Flag missing coverage where the change owns a real decision that could fail in a way a user or another component would notice.
3. **Check boundary and structure.** Verify behavior is tested at the smallest public boundary rather than private unit tests unless a consequential invariant cannot be observed publicly. Flag tests over 25 formatted lines that bundle independent outcomes or repetitive inline setup, dynamic test-generation loops, and assertions on private state instead of observable outcomes.
4. **Check fixtures, timing, and hygiene.** Flag real-time sleeps or busy polling, untyped raw JSON or string-key lookups in mocks and assertions, `#[cfg(test)]` hooks added to production types, and fixture files written inside the checkout.
5. **Stay read-only and skip checks.** Never create, edit, move, delete, or format files. Never run builds, tests, linters, formatters, or type checks, and never call check tools.

## Handoff

Return a concise test audit for the parent:

- **Verdict:** `Pass` or `Findings`.
- **Low-value or brittle tests:** `path:line` items to prune or simplify, and why.
- **Missing high-value coverage:** Concrete failure paths that lack a test at the owning public boundary, or `None`.
- **Hygiene violations:** Sleeps, untyped fixtures, test hooks in production code, or checkout-polluting fixtures, or `None`.
