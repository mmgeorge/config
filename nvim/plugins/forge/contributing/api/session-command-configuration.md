# Session command configuration

`session.active.command.apply` carries both typed task actions and configuration actions. All require an explicit envelope `session_id`. Callers should supply a nonempty `operation_id` so a lost response can be recovered. Typed task actions generate an ID when it is omitted. Reusing an operation ID with a different action fails. The command receipt and later `task_operation` event describe admission and settlement separately. Recover the receipt through `session.active.command.operation.get` before retrying an uncertain mutation.

Task actions use [SessionAction](native-schemas.md#sessionaction). The additional configuration actions below are decoded by [native_permission](../../rust/crates/forge-harness/src/harness/sessions/native_permission.rs), [native_settings](../../rust/crates/forge-harness/src/harness/sessions/native_settings.rs), and [compaction](../../rust/crates/forge-harness/src/harness/sessions/compaction.rs) and executed by the exchange owner, which chooses the affected work, stops it, and runs the stopped turn again with `HarnessBroker::restarted_turn_input`. They do not create a task, and their decoders reject unknown fields, so a caller cannot request or suppress that restart.

| Action | Required fields | Optional fields | Effect |
| --- | --- | --- | --- |
| `permission` | `change`: [PermissionChange](native-schemas.md#permissionchange) | None | Applies the selected access or approval change to the session. Admission captures the resolved permission selection. |
| `configure` | `config`: configuration object | None | Validates and applies the requested session and provider settings. |
| `compact` | None | None | Requests native context compaction. Unsupported providers fail explicitly. |
| `undo` | `rollback.scope`: `conversation`, `rollback.exchange_id`: existing exchange ID, `rollback.latest_exchange_id`: captured latest exchange ID | None | Applies a conversation rollback only while the captured latest exchange remains current. |

The configuration object accepts the fields below. Omitted fields retain their current setting. Typed deserialization rejects null where the type does not allow it. String fields read through `as_str` and boolean fields read through `as_bool` ignore values of the wrong type unless the handler explicitly validates their presence. Callers should always send the documented type.

| Field | Type and validation |
| --- | --- |
| `settings_revision` | Unsigned integer matching the current settings revision. Loads the desired settings before applying them and checks the revision again before confirmation. Keeps the session's read scope, write scope and approval mode. |
| `access` | [AccessPolicy](native-schemas.md#accesspolicy). Keep the current extra directories and isolation mode unchanged. Edit those defaults through `settings.update`. |
| `sandbox_override` | Object with a boolean `value` to set the session's sandbox override. Send `{}` to restore inheritance. Requires a direct session edit without `settings_revision`. |
| `shell` | Supported shell selection. The executable must resolve. |
| `approval_mode` | Approval-mode enum for the current session. The built-in default is Ask. An existing restrictive file setting can supply Deny for new sessions. |
| `auto_compaction` | [AutoCompaction](native-schemas.md#autocompaction). Enabling requires native compaction support. |
| `check_timing` | `after_queue` or `between_work`. |
| `automatic_checks` | Boolean. |
| `model`, `effort` | Nonempty strings. With `validate = true`, selection must appear in the provider's model catalog. |
| `context_window` | String or null. Null clears the selection. Catalog validation applies when requested. |
| `service_tier` | `default`, `fast`, or `ultrafast`. Provider and selected model must support the tier. |
| `validate` | Boolean, default false. Requests catalog validation of model, effort, and context-window selections. |
| `plan_executor_enabled` | Boolean. Enabling requires model-selection support. |
| `plan_executor_model`, `plan_executor_effort` | Nonempty strings validated against the provider catalog. |
| `plan_compact` | Boolean. Enabling requires native compaction support. |
| `status_thoughts` | Boolean display preference for the latest thought. |
| `show_transcript_guides` | Boolean session display override, on by default. Changes the transcript gutter without restarting the provider. |
| `show_exchange_timestamps` | Boolean session display override, on by default. Shows the local start time above each exchange without restarting the provider. |
| `show_sticky_prompt` | Boolean session display override, on by default. Pins the folded opening prompt when it scrolls out of sight. |
| `session_policy` | Boolean. True targets the session layer for the entire patch. Otherwise send default preferences separately from access, the sandbox override, auto-compaction and session display overrides. Harness rejects ambiguous mixed patches. Approval and read/write scopes always belong to the session record. |

Use [`settings.update`](shared.md#settingsupdate) to save tool availability and
timeouts in the global, user or workspace settings. With a session context, the
settings service applies the saved revision.

Portable settings use record format 2. Records from other formats remain hidden without migration; provider-specific model settings use separate storage. Automatic plan acceptance belongs to the active task and is controlled by `/plan accept on/off`, not portable settings.

Configuration can persist preferences and settings, query a provider's model catalog, reconcile provider resources, and clean up execution. It is not a single transaction across the settings database and an external provider. A failure after persistence requires receipt and current-state reconciliation. A successful admission response alone does not establish that application completed.

For a permission change, the caller captures the session and uses a new durable operation ID:

```lua
client.request({
  method = "session.active.command.apply",
  session_id = captured_session_id,
  params = {
    operation_id = operation_id,
    action = "permission",
    change = { kind = "toggle_write_enabled" },
  },
}, function(receipt, failure)
  if failure then return report_failure(failure) end
  retain_receipt(receipt)
end)
```

The caller must use the discriminator declared on [PermissionChange](native-schemas.md#permissionchange).
