---
name: forge-checks
description: >-
  Configure Forge Harness project checks, command templates, built-in adapters,
  and explicit selection through check_definition_edit. Use only inside Forge Harness
  when adding, editing, or repairing .forge.json checks or managed .forge/checks/ helpers.
  Do not use for merely running checks or changing task-specific selection.
targets:
  - '*'
---

# Forge Checks

Configure checks through `check_definition_edit` when check editing is enabled. Preserve unrelated definitions and settings. Batch definition and helper changes into one submission. Ask requires review, Allow skips it and Deny blocks publication. Write permissions still apply. Configuration publication does not execute checks or validate helper-language syntax.

1. Read `check_definition_list` for the revision and capabilities. Inspect existing definitions by passing `check` to `check_definition_details`.
2. Choose `command` with literal argv templates, or `builtin: "rust-nextest"`. Set the working directory explicitly for nested projects. A command receives ordinary argv, not Forge JSON on stdin.
3. Give each supported operation an unordered `select` list. Every operation requires `all`. Test and format commands also require `file`. Only test commands can select an exact `case`. Never advertise a file mapping that runs the entire package or changes its neighbors.
4. Publish the entire `config` list at `expected_revision`. If Forge returns `checks_format_outdated`, tell the user to recreate the legacy map as a list. A legacy map is not an empty list.
5. To verify, issue one `check_run` per invocation, for example `{"check":"rust-format","operation":"check","select":{"type":"file","path":"src/lib.rs"}}`. Do not add checks based on changed files. Checking several scopes requires separate requests.

An admitted run returns `run_id`. Forge delivers completion after collection. Use `check_detail` for full logs, `check_status` for current state, and `check_cancel` to request cancellation. Report a command's exit code without inferring case results from its log. Only a supplied `test_report` establishes observed case outcomes.
