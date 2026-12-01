---
name: forge-checks
description: >-
  Configure Forge Harness project checks, category adapters, automatic triggers,
  and custom command inputs through check_definition_edit. Use only inside Forge Harness
  when adding, editing, or repairing .forge.json checks or managed .forge/checks/ helpers.
  Do not use for merely running checks or changing task-specific selection.
targets:
  - '*'
---

# Forge Checks

Configure checks through `check_definition_edit` when check editing is enabled. Preserve unrelated definitions and settings. Every submission requires review outside YOLO. Configuration publication does not execute checks or validate helper-language syntax.

## Inspect and publish

1. Read `check_definition_list` for the current revision, compiled `adapters` catalog, live automatic-check policy, and `check_editing` permission. Read `check_definition_details` with `check_id` for every existing definition being preserved or edited; the list omits complete commands and adapter options. If configuration is invalid, inspect the saved definitions before replacing them.
2. Inspect repository manifests, scripts, and tool versions. Choose an explicit category: `typecheck`, `test`, `format`, `lint`, `build`, or `custom`. There is no default category; `check` is obsolete.
3. Use a direct command when its exit status is sufficient. When a check needs structured results or selection, prefer a built-in adapter whose catalog `categories` and `use_when` fit. Reuse an existing compatible script adapter if no built-in fits. Write a new script only as a last resort, when the check requires behavior none of those options can provide. Read the chosen adapter's options schema and protocol documentation; do not invent adapter names, options, supported operations, or minimum tool versions.
4. Submit `expected_revision`, the complete intended `config` map, and any managed `helpers`. A helper includes its inspected `expected_digest`, or null for a new file. If a revision or digest changed, read the current contents and reconcile before resubmitting. Helpers must live under `.forge/checks/`.
5. Inspect the returned revision and changed names, then reread affected definitions. Validate helper syntax separately and exercise the configured argv through Harness. A successful configuration edit is not execution evidence.

## Categories and adapters

Use `action.adapter` for structured contract results and `action.command` for `custom` checks. Never supply both. Adapter checks reject `inputs`, callback `input`, and `prepare`; format and lint mutation belongs to their supported apply operation. Keep `trigger`, `directory`, `label`, and `after` as explicit configuration.

Get the concrete adapter configuration from the running build's catalog. Do not copy a remembered built-in configuration: installed adapters and their options can differ between builds. A repository script must implement the declared category's protocol, including selection validation, streaming results, and completion. A script adapter starts at the repository root and receives the check directory in its request. For Nushell, include `--stdin` and `--no-config-file` in the configured argv so the JSON request reaches `$in`.

Honor every selection the adapter accepts. For a path-based check, support a single file, multiple files, changed files, and explicit full context. For tests, support the advertised item and affected-path selections. Resolve selections according to the category: a compiler may check the owning package, but a formatter asked to change one file must not write its child modules or neighbors. Report any broader read-only coverage with a reason; reject an unsupported, invalid, or unresolved scope before writing. Never fall back to the full workspace from a scoped apply.

Exercise the saved adapter through Harness with a single target, several targets, changed-file or affected-path selection, explicit full context, and an invalid target. Assert what actually ran, not just its exit status. For apply, put an unselected file that needs fixing beside the selected file and assert it remains byte-for-byte unchanged.

Perform documented local setup yourself before running checks. Generate missing fixtures and prepare other inputs directly, subject to normal permissions, before the first operation that needs them, including discovery. Do not add a saved check, prerequisite, or launcher wrapper just to perform local setup. Keep validation in the saved checks.

When an existing command does all the work and its exit status is sufficient, use `custom` with the command's literal argv and working directory. Do not write a helper merely to invoke the command or relay stdout, stderr, and exit status. Use an adapter when the check needs structured results or selection that the direct command cannot provide.

A custom action can declare typed `inputs`: each input has `type` and `description`, optional `required` and type-correct `default`, and a supported contextual `source`. A complete argv element `{name}` substitutes a scalar or splices an array of scalars; embedded `prefix-{name}` remains literal. Custom commands receive closed stdin. The removed `input: true` callback mode is rejected; callback receipts and generic file reports are no longer read.

<details>
<summary>Staged migration of existing command checks</summary>

Some builds still accept commands in contract categories while those adapters are being delivered. Preserve accepted existing command definitions until their category adapter is available; this is a rollout exception, not the final contract. In this repository, the initial migration consolidates the Lua checks into one test adapter, puts non-test commands in `custom`, and retains the Rust test command until its built-in adapter is delivered. Keep legacy plan-selection consumers until plan integration replaces them. Report unsupported settings explicitly instead of discarding authored inputs or resetting the configuration.

</details>

## Execution and verification

Read the running tool schemas before selecting work. Test adapters accept test item IDs and affected paths; discovery supplies opaque IDs that must be passed back unchanged. Use static discovery for inspection that must not build or execute test binaries. Exact discovery can build and requires execution authority. A discovery result is not a test pass.

An explicit all request is mutually exclusive with a selection. Do not turn a missing baseline, unknown ID, or empty targeted result into a whole-suite run. Where supported, path-category checks take paths and format/lint checks expose apply; inspect advertised capabilities before requesting an operation. After a source-changing operation, rerun verification for the resulting workspace.

`check_run` returns a run ID. Harness delivers a `<check_result>` message after collection, with outcomes and diagnostics for the captured source snapshot. Continue independent work or end the turn when only checks remain; do not poll routinely. Keep `check_status` for explicit inspection, recovery, and cancellation confirmation. Use `check_detail` for additional invocation metadata, logs, and structured result pages. Follow returned cursors with the same ID and stream. `check_cancel` requests cancellation; require a collected completion message or terminal status before claiming collection. Preserve actual execution and I/O errors.

Configure compiler/type validation before tests, formatting verification, lint, and build. Preserve the project's compiler, profile, features, target selection, and artifact directory across stages. A later source fix requires verification again. In this dotfiles repository, use Nushell for shared scripts and validate their syntax before running them.

`trigger.auto` defaults to false. Trigger paths are repository-relative globs; exclusions remove matches. Triggers select checks, not package names or runner arguments. `after` declares required successful dependencies. Do not assume category ordering substitutes for a dependency.
