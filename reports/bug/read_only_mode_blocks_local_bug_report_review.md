# Read-only mode blocks local bug reports before review opens

## Context

Observed in Forge on macOS with tool approval set to `allow`, full read access, and filesystem writes set to `off`. The Harness state directory was labeled `v116`. The Forge release version was not verified. The requested operation was to review and save a local report about Forge, not to edit the project or publish an issue.

## Reproduction

Observed in one session:

1. With filesystem writes off, invoke `report_create` with `kind: "bug"`, a valid filename, and a complete Markdown report.
2. Check whether Forge opens the report review.
3. As a control, switch write access to `workspace` and retry the same report. In the observed session, Forge then completed the review flow and returned a local report path.

## Observed behavior

With writes off, Forge rejected the call before the user could review the draft. No report was saved. The exchange recorded the `report_create` tool status as `failed`. The tool returned:

```text
request: error[execution_error]: Filesystem writes are disabled. Use /write to enable them before filing a report.
```

The error identifies the write setting as the blocker. The specific internal permission check was not verified.

## Expected behavior

Keep project writes disabled while allowing the user to review a Forge bug report. If the user approves, save only that report in Forge’s designated local reports directory. If the user closes or rejects the review, write nothing. Filing a report should not require granting the agent write access to the project or authorize any other filesystem write.