---
name: report
description: >-
  Draft or revise local Markdown bug reports and feature requests for Forge itself.
  Do not use for issues in projects opened in Forge or for implementing changes.
targets:
  - '*'
---

# Forge bug reports and feature requests

1. Resolve the dotfiles root from `harness_config` → `locations.config_directory`. Outside Harness, use `XDG_CONFIG_HOME` if it is available and points to the dotfiles checkout. If neither identifies the checkout, ask for its location rather than assuming a home-relative path or using the active workspace.
2. Choose the feature request or bug report format in the [report template](assets/report-template.md). Under the resolved root, save feature requests in `reports/feat/` and bug reports in `reports/bug/`. Create the parent directory if needed. Derive a short, descriptive `snake_case.md` filename from the request, such as `rust_lint_request.md`. When revising a named report, update it rather than creating a duplicate.
3. Keep the report self-contained. Describe a hypothetical, generic project if an example would help. Omit private project names, source, and paths. Include only public Forge interface details relevant to the report.
4. For a feature request, lead with the user workflow and the gap in today's behavior. Show the proposed user-facing API, CLI, configuration, or UI with one concrete example. Label proposed syntax as such. State the observable result, scope boundaries, and defaults that matter. Leave implementation decisions out.
5. For a bug report, separate observed behavior from expected behavior. Include verified reproduction steps when available and label any observation not independently reproduced. For a Forge session failure, use the `forge-sessions` skill to locate diagnostic events for the affected exchange. Include the smallest useful excerpt, not a full log. Preserve error codes, event names, and event order. Replace private paths, names, hosts, and identifiers with consistent placeholders such as `<workspace>` and `<session-1>`. Remove credentials, tokens, prompt text, and private payloads. Omit an excerpt if it cannot be safely redacted. Do not invent evidence.
6. Before saving, check that a reader can understand the workflow and distinguish what exists today from what is requested. Save the Markdown locally and return its path. Do not publish it unless explicitly asked.
