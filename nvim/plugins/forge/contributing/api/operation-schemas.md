# Operation parameter schemas

The discriminator selects exactly one accepted operation. The tables expand the native Serde declarations recorded in the usage audit. Every listed operation has a current producer. Removed writer operations do not appear here.

`String`, opaque identity newtypes, and `PathBuf` are JSON strings. Integer types are JSON integers. `Vec<T>` is an array, `Option<T>` accepts omission or null, and other named types retain their native object or enum schema. A field without `Option` or `serde(default)` is required. `serde(default)` applies the declared Rust default, not the default of the entire containing object.

Document and view identities belong to the owning open document and registered view. Revisions fence stale content, and input sequences order one view's actions. Session identity remains in the request envelope rather than these parameter objects. See [request ownership](lua-client.md#existing-session-requests).

The tables describe input structure. Each method's namespace entry describes its effect, result, and error boundary. Method-specific validation still rejects invalid paths, stale revisions, unknown identities, and unsupported action targets.

## repository.write / WriteRequest / trace

Select `operation = "trace"`. The native declaration is in [WriteRequest](../../rust/crates/forge-host/src/rpc/git.rs).

| Field | Native type / JSON value | Presence |
| --- | --- | --- |
| `operation` | `"trace"` | Required discriminator |
| `after` | `Option<u64>` | Optional, null or omitted |

Producer: [nvim/plugins/forge/lua/forge/git/write.lua:25](../../lua/forge/git/write.lua).

## repository.write / WriteRequest / prepare

Select `operation = "prepare"`. The native declaration is in [WriteRequest](../../rust/crates/forge-host/src/rpc/git.rs).

| Field | Native type / JSON value | Presence |
| --- | --- | --- |
| `operation` | `"prepare"` | Required discriminator |
| `workspace` | `PathBuf` | Required |
| `action` | `WriteAction` | Required |

Producer: [nvim/plugins/forge/lua/forge/git/write.lua:150](../../lua/forge/git/write.lua).

## repository.write / WriteRequest / submit

Select `operation = "submit"`. The native declaration is in [WriteRequest](../../rust/crates/forge-host/src/rpc/git.rs).

| Field | Native type / JSON value | Presence |
| --- | --- | --- |
| `operation` | `"submit"` | Required discriminator |
| `intent` | `String` | Required |

Producer: [nvim/plugins/forge/lua/forge/git/write.lua:165](../../lua/forge/git/write.lua).

## repository.write / WriteRequest / acknowledge

Select `operation = "acknowledge"`. The native declaration is in [WriteRequest](../../rust/crates/forge-host/src/rpc/git.rs).

| Field | Native type / JSON value | Presence |
| --- | --- | --- |
| `operation` | `"acknowledge"` | Required discriminator |
| `operation_id` | `u64` | Required |

Producer: [nvim/plugins/forge/lua/forge/git/write.lua:142](../../lua/forge/git/write.lua).

## repository.write / WriteRequest / cancel

Select `operation = "cancel"`. The native declaration is in [WriteRequest](../../rust/crates/forge-host/src/rpc/git.rs).

| Field | Native type / JSON value | Presence |
| --- | --- | --- |
| `operation` | `"cancel"` | Required discriminator |
| `intent` | `Option<String>` | Optional, null or omitted |
| `operation_id` | `Option<u64>` | Optional, null or omitted |

Producer: [nvim/plugins/forge/lua/forge/git/write.lua:101](../../lua/forge/git/write.lua).

## repository.status.document / StatusRequest / local

Select `operation = "local"`. The native declaration is in [StatusRequest](../../rust/crates/forge-host/src/router.rs).

| Field | Native type / JSON value | Presence |
| --- | --- | --- |
| `operation` | `"local"` | Required discriminator |
| `document` | `DocumentId` | Required |
| `filename` | `PathBuf` | Required |

Producer: [nvim/plugins/forge/lua/forge/views/status/init.lua:819](../../lua/forge/views/status/init.lua).

## repository.status.document / StatusRequest / comparison

Select `operation = "comparison"`. The native declaration is in [StatusRequest](../../rust/crates/forge-host/src/router.rs).

| Field | Native type / JSON value | Presence |
| --- | --- | --- |
| `operation` | `"comparison"` | Required discriminator |
| `document` | `DocumentId` | Required |
| `workspace` | `PathBuf` | Required |
| `reference` | `String` | Required |
| `worktree` | `bool` | Required |
| `path` | `Option<String>` | Optional, null or omitted |

Producer: [nvim/plugins/forge/lua/forge/views/status/init.lua:308](../../lua/forge/views/status/init.lua).

## repository.status.document / StatusRequest / body_snapshot

Select `operation = "body_snapshot"`. The native declaration is in [StatusRequest](../../rust/crates/forge-host/src/router.rs).

| Field | Native type / JSON value | Presence |
| --- | --- | --- |
| `operation` | `"body_snapshot"` | Required discriminator |
| `document` | `DocumentId` | Required |
| `file` | `u64` | Required |
| `generation` | `u64` | Required |

Producer: [nvim/plugins/forge/lua/forge/views/status/init.lua:670](../../lua/forge/views/status/init.lua).

## repository.status.document / StatusRequest / capture_discussion

Supply `source` with the absolute Harness `data_root`, Status `document`,
base commit `base`, numeric `file` and `generation`, and `side` (`old` or `new`).
The [host](../../rust/crates/forge-host/src/router/status_anchor.rs) verifies the
loaded comparison and returns the private Git `blob` ID and actual `side`.
An empty side falls back to its counterpart.

## repository.status.document / StatusRequest / map_discussion

Supply the same `source` for the current comparison, the saved `blob` and
`ranges` as pairs of one-based inclusive line numbers. The host returns
`side`, `unchanged` and translated `ranges` in input order with null for
unmappable ranges. When the selected side matches the saved bytes exactly,
`unchanged` is true and valid ranges keep their original coordinates.
Both operations reject stale file generations and base commits.

## repository.status.document / StatusRequest / open

Select `operation = "open"`. The native declaration is in [StatusRequest](../../rust/crates/forge-host/src/router.rs).

| Field | Native type / JSON value | Presence |
| --- | --- | --- |
| `operation` | `"open"` | Required discriminator |
| `document` | `DocumentId` | Required |
| `workspace` | `PathBuf` | Required |

Producer: [nvim/plugins/forge/lua/forge/views/status/init.lua:813](../../lua/forge/views/status/init.lua).

## repository.status.document / StatusRequest / snapshot

Select `operation = "snapshot"`. The native declaration is in [StatusRequest](../../rust/crates/forge-host/src/router.rs).

| Field | Native type / JSON value | Presence |
| --- | --- | --- |
| `operation` | `"snapshot"` | Required discriminator |
| `document` | `DocumentId` | Required |

Producer: [nvim/plugins/forge/lua/forge/views/status/init.lua:141](../../lua/forge/views/status/init.lua).

## repository.status.document / StatusRequest / refresh

Select `operation = "refresh"`. The native declaration is in [StatusRequest](../../rust/crates/forge-host/src/router.rs).

| Field | Native type / JSON value | Presence |
| --- | --- | --- |
| `operation` | `"refresh"` | Required discriminator |
| `document` | `DocumentId` | Required |

Producer: [nvim/plugins/forge/lua/forge/views/status/init.lua:442](../../lua/forge/views/status/init.lua).

## repository.status.document / StatusRequest / demand

Select `operation = "demand"`. The native declaration is in [StatusRequest](../../rust/crates/forge-host/src/router.rs).

| Field | Native type / JSON value | Presence |
| --- | --- | --- |
| `operation` | `"demand"` | Required discriminator |
| `input` | `forge_git_status::StatusInput` | Required |

Producer: [nvim/plugins/forge/lua/forge/views/status/init.lua:321](../../lua/forge/views/status/init.lua).

## repository.status.document / StatusRequest / reveal_line

Select `operation = "reveal_line"` to look up an exact changed worktree row.

| Field | Type | Requirement |
|---|---|---|
| `operation` | `"reveal_line"` | Required discriminator |
| `input` | [StatusInput](repository-schemas.md#statusinput) | Required |
| `filename` | `PathBuf` | Absolute worktree filename |
| `line` | `usize` | Zero-based worktree line |

## repository.status.document / StatusRequest / expand_gap

Reveal up to ten unchanged lines and return a body delivery. The control
must still belong to the addressed file generation and body revision.

| Field | Type | Requirement |
|---|---|---|
| `operation` | `"expand_gap"` | Required discriminator |
| `input` | [StatusInput](repository-schemas.md#statusinput) | Body location with action `expand_gap` and no target |
| `gap.id` | string | Published interval ID |
| `gap.direction` | `"up"` or `"down"` | Must be available on that control |
| `gap.remaining` | positive integer | Expected count before expansion |

## repository.status.document / StatusRequest / open_target

Select `operation = "open_target"`. The native declaration is in [StatusRequest](../../rust/crates/forge-host/src/router.rs).

| Field | Native type / JSON value | Presence |
| --- | --- | --- |
| `operation` | `"open_target"` | Required discriminator |
| `input` | `forge_git_status::StatusInput` | Required |

Producer: [nvim/plugins/forge/lua/forge/views/status/init.lua:545](../../lua/forge/views/status/init.lua).

## repository.status.document / StatusRequest / input

Select `operation = "input"`. The native declaration is in [StatusRequest](../../rust/crates/forge-host/src/router.rs).

| Field | Native type / JSON value | Presence |
| --- | --- | --- |
| `operation` | `"input"` | Required discriminator |
| `input` | `forge_git_status::StatusInput` | Required |
| `selection` | `Option<forge_git_status::StatusSelection>` | Optional, null or omitted |

Producer: [nvim/plugins/forge/lua/forge/views/status/init.lua:560](../../lua/forge/views/status/init.lua).

## repository.status.document / StatusRequest / close_view

Select `operation = "close_view"`. The native declaration is in [StatusRequest](../../rust/crates/forge-host/src/router.rs).

| Field | Native type / JSON value | Presence |
| --- | --- | --- |
| `operation` | `"close_view"` | Required discriminator |
| `document` | `DocumentId` | Required |
| `view` | `forge_buffer::identity::ViewId` | Required |

Producer: [nvim/plugins/forge/lua/forge/views/status/init.lua:174](../../lua/forge/views/status/init.lua).

## repository.status.document / StatusRequest / close

Select `operation = "close"`. The native declaration is in [StatusRequest](../../rust/crates/forge-host/src/router.rs).

| Field | Native type / JSON value | Presence |
| --- | --- | --- |
| `operation` | `"close"` | Required discriminator |
| `document` | `DocumentId` | Required |

Producer: [nvim/plugins/forge/lua/forge/views/status/init.lua:105](../../lua/forge/views/status/init.lua).

## repository.source.document / SourceRequest / open

Select `operation = "open"`. The native declaration is in [SourceRequest](../../rust/crates/forge-host/src/router.rs).

| Field | Native type / JSON value | Presence |
| --- | --- | --- |
| `operation` | `"open"` | Required discriminator |
| `document` | `DocumentId` | Required |
| `workspace` | `PathBuf` | Required |
| `revision` | `String` | Required |
| `path` | `String` | Required |

Producer: [nvim/plugins/forge/lua/forge/source_document.lua:188](../../lua/forge/source_document.lua).

## repository.source.document / SourceRequest / demand

Select `operation = "demand"`. The native declaration is in [SourceRequest](../../rust/crates/forge-host/src/router.rs).

| Field | Native type / JSON value | Presence |
| --- | --- | --- |
| `operation` | `"demand"` | Required discriminator |
| `input` | `forge_buffer::input::DocumentInput` | Required |

Producer: [nvim/plugins/forge/lua/forge/source_document.lua:137](../../lua/forge/source_document.lua).

## repository.source.document / SourceRequest / snapshot

Select `operation = "snapshot"`. The native declaration is in [SourceRequest](../../rust/crates/forge-host/src/router.rs).

| Field | Native type / JSON value | Presence |
| --- | --- | --- |
| `operation` | `"snapshot"` | Required discriminator |
| `document` | `DocumentId` | Required |

Producer: [nvim/plugins/forge/lua/forge/source_document.lua:161](../../lua/forge/source_document.lua).

## repository.source.document / SourceRequest / close_view

Select `operation = "close_view"`. The native declaration is in [SourceRequest](../../rust/crates/forge-host/src/router.rs).

| Field | Native type / JSON value | Presence |
| --- | --- | --- |
| `operation` | `"close_view"` | Required discriminator |
| `document` | `DocumentId` | Required |
| `view` | `forge_buffer::identity::ViewId` | Required |

Producer: [nvim/plugins/forge/lua/forge/source_document.lua:50](../../lua/forge/source_document.lua).

## repository.source.document / SourceRequest / close

Select `operation = "close"`. The native declaration is in [SourceRequest](../../rust/crates/forge-host/src/router.rs).

| Field | Native type / JSON value | Presence |
| --- | --- | --- |
| `operation` | `"close"` | Required discriminator |
| `document` | `DocumentId` | Required |

Producer: [nvim/plugins/forge/lua/forge/source_document.lua:23](../../lua/forge/source_document.lua).

## repository.status.context / StatusContextRequest / worktree_branches

The optional `worktree` object contains the shared `.forge/config.toml`
creation settings: `branch_prefix` and `default_branch` strings, `copy_paths`
and `setup` string arrays, and a `symlink_paths` map from checkout names to
shared directory names. Omitted fields leave editor defaults in effect.

Send `workspace` as for `worktree_list`. The response also includes `tips`
keyed by full branch reference with `committed_at` and `subject` for each tip.
The host omits `tips` when there are no branches.

## repository.status.context / StatusContextRequest / worktree_list

[Status](../../lua/forge/views/status/worktree.lua) captures the checkout before opening the picker.

| Field | Native type / JSON value | Presence |
| --- | --- | --- |
| `operation` | `"worktree_list"` | Required discriminator |
| `workspace` | `PathBuf` | Required |

## repository.status.context / StatusContextRequest / worktree_create

The [Git backend](../../rust/crates/forge-git/src/worktree.rs) derives the destination from the captured root and branch.

| Field | Native type / JSON value | Presence |
| --- | --- | --- |
| `operation` | `"worktree_create"` | Required discriminator |
| `workspace` | `PathBuf` | Required |
| `root` | `PathBuf` | Required |
| `source` | `PathBuf` | Required |
| `base` | Object with `reference` and `commit` strings | Required |
| `mode` | `new`, `local` or `remote` | Defaults to `new` |
| `branch` | `String` | Required |

## repository.status.context / StatusContextRequest / branch_delete

Send `root`, `source` and `base` as for `worktree_create`. Only local refs
qualify. Checked-out branches return `confirm` with push status and require
`worktree_remove` before retrying. The reply is `removed` or `confirm` as for
`worktree_remove`. Resubmit the same selection with `confirmation` only
after the user approves deleting the unpublished tip.

## repository.status.context / StatusContextRequest / worktree_remove

The [worktree picker](../../lua/forge/views/status/worktree_picker.lua)
sends the selected checkout and repeats the request with the returned
confirmation only after the user accepts the list of changes.

| Field | Native type / JSON value | Presence |
| --- | --- | --- |
| `operation` | `"worktree_remove"` | Required discriminator |
| `root` | `PathBuf` | Required |
| `source` | `PathBuf` | Required, invoking checkout or shared root |
| `checkout` | Object with `path`, `commit` and optional `branch` strings | Required |
| `confirmation` | `Option<String>` | Absent for the first request |

## repository.status.context / StatusContextRequest / worktree_copy

Send the creation result and the literal paths from trusted editor configuration.
The [copy operation](../../rust/crates/forge-git/src/worktree/copy.rs)
selects the source from the same repository's live registrations.

| Field | Native type / JSON value | Presence |
| --- | --- | --- |
| `operation` | `"worktree_copy"` | Required discriminator |
| `root` | `PathBuf` | Required |
| `checkout` | Object with `path`, `commit` and optional `branch` strings | Required |
| `copy_paths` | Array of checkout-relative path strings | Required |

## repository.status.context / StatusContextRequest / worktree_verify

Send the selected checkout from the list or creation response.

| Field | Native type / JSON value | Presence |
| --- | --- | --- |
| `operation` | `"worktree_verify"` | Required discriminator |
| `workspace` | `PathBuf` | Required |
| `root` | `PathBuf` | Required |
| `source` | `PathBuf` | Required |
| `checkout` | Object with `path`, `commit` and optional `branch` strings | Required |

## repository.status.context / StatusContextRequest / action

Select `operation = "action"`. The native declaration is in [StatusContextRequest](../../rust/crates/forge-host/src/router.rs).

| Field | Native type / JSON value | Presence |
| --- | --- | --- |
| `operation` | `"action"` | Required discriminator |
| `input` | `forge_git_status::StatusInput` | Required |

Producer: [nvim/plugins/forge/lua/forge/views/status/status_context.lua:381](../../lua/forge/views/status/status_context.lua).

## repository.status.context / StatusContextRequest / issues

Select `operation = "issues"`. The native declaration is in [StatusContextRequest](../../rust/crates/forge-host/src/router.rs).

| Field | Native type / JSON value | Presence |
| --- | --- | --- |
| `operation` | `"issues"` | Required discriminator |
| `input` | `forge_git_status::StatusInput` | Required |
| `text` | `String` | Required |

Producer: [nvim/plugins/forge/lua/forge/views/status/status_context.lua:399](../../lua/forge/views/status/status_context.lua).

## repository.status.context / StatusContextRequest / commit_message

Select `operation = "commit_message"`. The native declaration is in [StatusContextRequest](../../rust/crates/forge-host/src/router.rs).

| Field | Native type / JSON value | Presence |
| --- | --- | --- |
| `operation` | `"commit_message"` | Required discriminator |
| `document` | `DocumentId` | Required |
| `workspace` | `PathBuf` | Required |
| `oid` | `String` | Required |

Producer: [nvim/plugins/forge/lua/forge/source_document.lua:186](../../lua/forge/source_document.lua).

## repository.status.context / StatusContextRequest / about_message

Select `operation = "about_message"`. The native declaration is in [StatusContextRequest](../../rust/crates/forge-host/src/router.rs).

| Field | Native type / JSON value | Presence |
| --- | --- | --- |
| `operation` | `"about_message"` | Required discriminator |
| `document` | `DocumentId` | Required |
| `text` | `String` | Required |

Producer: [nvim/plugins/forge/lua/forge/source_document.lua:187](../../lua/forge/source_document.lua).

## session.active.document / SessionSourceRequest / open_diff

Select `operation = "open_diff"`. The native declaration is in [SessionSourceRequest](../../rust/crates/forge-host/src/router.rs).

| Field | Native type / JSON value | Presence |
| --- | --- | --- |
| `operation` | `"open_diff"` | Required discriminator |
| `document` | `DocumentId` | Required |
| `input` | `forge_buffer::input::DocumentInput` | Required |

Producer: [nvim/plugins/forge/lua/forge/source_document.lua:185](../../lua/forge/source_document.lua).

## github.issue.document / IssueRequest / upload_image

Issue and PR editors send `operation = "upload_image"`, `repository`, an absolute
`path` and the lowercase SHA-256 `digest` captured at drop time. The host checks
the file and repository, uploads the original bytes and returns `{ url }`.
Only GitHub.com PNG, JPEG, GIF and WebP attachments are supported. A failed
upload stops publication and leaves the local draft available for correction.

## github.issue.document / IssueRequest / projects

Send `operation = "projects"`, `repository` and the issue or PR `number`.
The result has a `content_id` and a `projects` array. Each project has an `id`,
`title`, optional membership `item_id` and `fields`. Each field has an `id`,
`name`, `kind`, optional `value` and optional `options` with IDs and names.
Kinds are `text`, `date`, `number`, `single_select`, `multi_select` and `iteration`.
Values are strings, with choice IDs for selections and an array of IDs for multi-select.

## github.issue.document / IssueRequest / project_change

Send `operation = "project_change"`, `repository` and a `change` containing
`action`, `content_id` and `project_id`. Actions other than `add` require
`item_id`. Both `set` and `clear` require `field_id`. Only `set` supplies a
`value` and requires the field `kind`. The result identifies the added,
updated or removed item by `item_id`. Apply one change at a time.

## github.issue.document / IssueRequest / choices

Issue and PR editors request repository suggestions through [IssueRequest](../../rust/crates/forge-host/src/router/issues.rs). The result is a JSON array of strings. Labels, open milestones and base branches use their raw names or titles.

`assignees` returns assignable user logins. `reviewers` returns collaborator logins followed by visible repository teams as `owner/slug`. Neither field includes a leading `@`. If GitHub denies team discovery, collaborator suggestions remain available. The request has no PR identity, so callers must exclude the PR author.

| Field | Native type / JSON value | Presence |
| --- | --- | --- |
| `operation` | `"choices"` | Required discriminator |
| `repository` | `GithubRepositoryId` | Required |
| `field` | `ChoiceField` accepts `"assignees"`, `"reviewers"`, `"labels"`, `"milestone"`, or `"base"` | Required |

## github.issue.document / IssueRequest / open

Select `operation = "open"`. The native declaration is in [IssueRequest](../../rust/crates/forge-host/src/router/issues.rs).

| Field | Native type / JSON value | Presence |
| --- | --- | --- |
| `operation` | `"open"` | Required discriminator |
| `document` | `DocumentId` | Required |
| `database` | `PathBuf` | Required |
| `repository` | `GithubRepositoryId` | Required |
| `number` | `u64` | Required |

Producer: [nvim/plugins/forge/lua/github/issue_document.lua:510](../../lua/github/issue_document.lua).

## github.issue.document / IssueRequest / preview

The [issue picker](../../lua/github/issue_document.lua) requests an independent snapshot at the preview window's width through [IssueRequest](../../rust/crates/forge-host/src/router/issues.rs).

| Field | Native type / JSON value | Presence |
| --- | --- | --- |
| `operation` | `"preview"` | Required discriminator |
| `document` | `DocumentId` | Required |
| `database` | `PathBuf` | Required |
| `repository` | `GithubRepositoryId` | Required |
| `number` | `u64` | Required |
| `updated_at` | `Option<String>` | Optional |
| `width` | `WidthProfile` | Required |

## github.issue.document / IssueRequest / snapshot

Select `operation = "snapshot"`. The native declaration is in [IssueRequest](../../rust/crates/forge-host/src/router/issues.rs).

| Field | Native type / JSON value | Presence |
| --- | --- | --- |
| `operation` | `"snapshot"` | Required discriminator |
| `document` | `DocumentId` | Required |

Producer: [nvim/plugins/forge/lua/github/issue_document.lua:260](../../lua/github/issue_document.lua).

## github.issue.document / IssueRequest / save

Select `operation = "save"`. The native declaration is in [IssueRequest](../../rust/crates/forge-host/src/router/issues.rs).

| Field | Native type / JSON value | Presence |
| --- | --- | --- |
| `operation` | `"save"` | Required discriminator |
| `document` | `DocumentId` | Required |
| `capture` | `Vec<RegionEdit>` | Optional, declared default |

Producer: [nvim/plugins/forge/lua/github/issue_document.lua:247](../../lua/github/issue_document.lua).

## github.issue.document / IssueRequest / reply

The [issue editor](../../lua/github/issue_document.lua) sends [Reply](../../rust/crates/forge-host/src/router/issues.rs) once per staged comment on explicit save, after field changes succeed. Send one comment at a time and stop on the first unconfirmed response.

| Field | Native type / JSON value | Presence |
| --- | --- | --- |
| `operation` | `"reply"` | Required discriminator |
| `comment_id` | Positive REST comment ID | Only for edits to a viewer-owned comment |
| `document` | `DocumentId` | Required |
| `body` | Nonblank string | Required |
| `operation_id` | Unique GitHub recovery operation ID | Required |

The result contains `outcome` (`confirmed`, `rejected`, or `uncertain`), optional `diagnostic` text and an optional `recovery` record. Refresh to read the conversation. Resolve uncertain dispatch through `resolve` with the captured operation ID. Never replay a comment on a missing response or an uncertain outcome.

## github.issue.document / IssueRequest / refresh

Select `operation = "refresh"`. The native declaration is in [IssueRequest](../../rust/crates/forge-host/src/router/issues.rs).

| Field | Native type / JSON value | Presence |
| --- | --- | --- |
| `operation` | `"refresh"` | Required discriminator |
| `document` | `DocumentId` | Required |

Producer: [nvim/plugins/forge/lua/github/issue_document.lua:284](../../lua/github/issue_document.lua).

## github.issue.document / IssueRequest / view

Select `operation = "view"`. The native declaration is in [IssueRequest](../../rust/crates/forge-host/src/router/issues.rs).

| Field | Native type / JSON value | Presence |
| --- | --- | --- |
| `operation` | `"view"` | Required discriminator |
| `document` | `DocumentId` | Required |
| `view` | `ViewId` | Required |
| `width` | `WidthProfile` | Required |

Producer: [nvim/plugins/forge/lua/github/issue_document.lua:131](../../lua/github/issue_document.lua).

## github.issue.document / IssueRequest / close_view

Select `operation = "close_view"`. The native declaration is in [IssueRequest](../../rust/crates/forge-host/src/router/issues.rs).

| Field | Native type / JSON value | Presence |
| --- | --- | --- |
| `operation` | `"close_view"` | Required discriminator |
| `document` | `DocumentId` | Required |
| `view` | `ViewId` | Required |

Producer: [nvim/plugins/forge/lua/github/issue_document.lua:169](../../lua/github/issue_document.lua).

## github.issue.document / IssueRequest / act

Select `operation = "act"`. The native declaration is in [IssueRequest](../../rust/crates/forge-host/src/router/issues.rs).

| Field | Native type / JSON value | Presence |
| --- | --- | --- |
| `operation` | `"act"` | Required discriminator |
| `input` | `DocumentInput` | Required |

Producer: [nvim/plugins/forge/lua/github/issue_document.lua:407](../../lua/github/issue_document.lua).

## github.issue.document / IssueRequest / resolve

Select `operation = "resolve"`. The native declaration is in [IssueRequest](../../rust/crates/forge-host/src/router/issues.rs).

| Field | Native type / JSON value | Presence |
| --- | --- | --- |
| `operation` | `"resolve"` | Required discriminator |
| `document` | `DocumentId` | Required |
| `operation_id` | `String` | Required |
| `resolution` | `forge_github::review_mutation::RecoveryResolution` | Required |

Producer: [nvim/plugins/forge/lua/github/issue_document.lua:312](../../lua/github/issue_document.lua).

## github.issue.document / IssueRequest / close

Select `operation = "close"`. The native declaration is in [IssueRequest](../../rust/crates/forge-host/src/router/issues.rs).

| Field | Native type / JSON value | Presence |
| --- | --- | --- |
| `operation` | `"close"` | Required discriminator |
| `document` | `DocumentId` | Required |

Producer: [nvim/plugins/forge/lua/github/issue_document.lua:190](../../lua/github/issue_document.lua).

## repository.walkthrough.document / WalkthroughRequest / open

Select `operation = "open"`. The native declaration is in [WalkthroughRequest](../../rust/crates/forge-host/src/router/walkthrough.rs).

| Field | Native type / JSON value | Presence |
| --- | --- | --- |
| `operation` | `"open"` | Required discriminator |
| `document` | `DocumentId` | Required |
| `workspace` | `PathBuf` | Required |
| `inventory` | `Option<bool>` | Optional, null or omitted |

Producer: [nvim/plugins/forge/lua/forge/walkthrough.lua:247](../../lua/forge/walkthrough.lua).

## repository.walkthrough.document / WalkthroughRequest / snapshot

Select `operation = "snapshot"`. The native declaration is in [WalkthroughRequest](../../rust/crates/forge-host/src/router/walkthrough.rs).

| Field | Native type / JSON value | Presence |
| --- | --- | --- |
| `operation` | `"snapshot"` | Required discriminator |
| `document` | `DocumentId` | Required |

Producer: [nvim/plugins/forge/lua/forge/walkthrough.lua:224](../../lua/forge/walkthrough.lua).

## repository.walkthrough.document / WalkthroughRequest / view

Select `operation = "view"`. The native declaration is in [WalkthroughRequest](../../rust/crates/forge-host/src/router/walkthrough.rs).

| Field | Native type / JSON value | Presence |
| --- | --- | --- |
| `operation` | `"view"` | Required discriminator |
| `document` | `DocumentId` | Required |
| `view` | `ViewId` | Required |
| `width` | `WidthProfile` | Required |

Producer: [nvim/plugins/forge/lua/forge/walkthrough.lua:49](../../lua/forge/walkthrough.lua).

## repository.walkthrough.document / WalkthroughRequest / close_view

Select `operation = "close_view"`. The native declaration is in [WalkthroughRequest](../../rust/crates/forge-host/src/router/walkthrough.rs).

| Field | Native type / JSON value | Presence |
| --- | --- | --- |
| `operation` | `"close_view"` | Required discriminator |
| `document` | `DocumentId` | Required |
| `view` | `ViewId` | Required |

Producer: [nvim/plugins/forge/lua/forge/walkthrough.lua:38](../../lua/forge/walkthrough.lua).

## repository.walkthrough.document / WalkthroughRequest / change

Select `operation = "change"`. The native declaration is in [WalkthroughRequest](../../rust/crates/forge-host/src/router/walkthrough.rs).

| Field | Native type / JSON value | Presence |
| --- | --- | --- |
| `operation` | `"change"` | Required discriminator |
| `input` | `DocumentInput` | Required |
| `document` | `DocumentId` | Required |
| `annotation_document` | `DocumentId` | Required |
| `review` | `Option<bool>` | Optional, null or omitted |

Producer: [nvim/plugins/forge/lua/forge/source_document.lua:184](../../lua/forge/source_document.lua).

## repository.walkthrough.document / WalkthroughRequest / annotation_source

Select `operation = "annotation_source"`. The native declaration is in [WalkthroughRequest](../../rust/crates/forge-host/src/router/walkthrough.rs).

| Field | Native type / JSON value | Presence |
| --- | --- | --- |
| `operation` | `"annotation_source"` | Required discriminator |
| `document` | `DocumentId` | Required |
| `input` | `DocumentInput` | Required |

Producer: [nvim/plugins/forge/lua/forge/walkthrough.lua:166](../../lua/forge/walkthrough.lua).

## repository.walkthrough.document / WalkthroughRequest / annotation_snapshot

Select `operation = "annotation_snapshot"`. The native declaration is in [WalkthroughRequest](../../rust/crates/forge-host/src/router/walkthrough.rs).

| Field | Native type / JSON value | Presence |
| --- | --- | --- |
| `operation` | `"annotation_snapshot"` | Required discriminator |
| `document` | `DocumentId` | Required |
| `annotation` | `DocumentId` | Required |

Producer: [nvim/plugins/forge/lua/forge/walkthrough.lua:197](../../lua/forge/walkthrough.lua).

## repository.walkthrough.document / WalkthroughRequest / annotation_view

Select `operation = "annotation_view"`. The native declaration is in [WalkthroughRequest](../../rust/crates/forge-host/src/router/walkthrough.rs).

| Field | Native type / JSON value | Presence |
| --- | --- | --- |
| `operation` | `"annotation_view"` | Required discriminator |
| `document` | `DocumentId` | Required |
| `annotation` | `DocumentId` | Required |
| `view` | `ViewId` | Required |
| `width` | `WidthProfile` | Required |

Producer: [nvim/plugins/forge/lua/forge/walkthrough.lua:144](../../lua/forge/walkthrough.lua).

## repository.walkthrough.document / WalkthroughRequest / annotation_close_view

Select `operation = "annotation_close_view"`. The native declaration is in [WalkthroughRequest](../../rust/crates/forge-host/src/router/walkthrough.rs).

| Field | Native type / JSON value | Presence |
| --- | --- | --- |
| `operation` | `"annotation_close_view"` | Required discriminator |
| `document` | `DocumentId` | Required |
| `annotation` | `DocumentId` | Required |
| `view` | `ViewId` | Required |

Producer: [nvim/plugins/forge/lua/forge/walkthrough.lua:130](../../lua/forge/walkthrough.lua).

## repository.walkthrough.document / WalkthroughRequest / annotation_close

Select `operation = "annotation_close"`. The native declaration is in [WalkthroughRequest](../../rust/crates/forge-host/src/router/walkthrough.rs).

| Field | Native type / JSON value | Presence |
| --- | --- | --- |
| `operation` | `"annotation_close"` | Required discriminator |
| `document` | `DocumentId` | Required |
| `annotation` | `DocumentId` | Required |

Producer: [nvim/plugins/forge/lua/forge/walkthrough.lua:112](../../lua/forge/walkthrough.lua).

## repository.walkthrough.document / WalkthroughRequest / close

Select `operation = "close"`. The native declaration is in [WalkthroughRequest](../../rust/crates/forge-host/src/router/walkthrough.rs).

| Field | Native type / JSON value | Presence |
| --- | --- | --- |
| `operation` | `"close"` | Required discriminator |
| `document` | `DocumentId` | Required |

Producer: [nvim/plugins/forge/lua/forge/walkthrough.lua:11](../../lua/forge/walkthrough.lua).

## session.active.document / PresentationRequest / diff_input

Select `operation = "diff_input"` for timeline diff controls. The host validates
the captured document input and publishes its prepared patches with committed
options. Actions are `toggle_visibility` and `toggle_presentation`.

| Field | Native type / JSON value | Presence |
| --- | --- | --- |
| `operation` | `"diff_input"` | Required discriminator |
| `input` | `DocumentInput` | Required |

Decoder: [PresentationRequest](../../rust/crates/forge-harness/src/session/presentation/session.rs).

## session.active.document / PresentationRequest / status_action

Select `operation = "status_action"`. The native declaration is in [PresentationRequest](../../rust/crates/forge-harness/src/session/presentation/session.rs).

| Field | Native type / JSON value | Presence |
| --- | --- | --- |
| `operation` | `"status_action"` | Required discriminator |
| `document` | `DocumentId` | Required |
| `status` | `DocumentId` | Required |
| `revision` | `DocumentRevision` | Required |
| `view` | `ViewId` | Required |
| `sequence` | `InputSequence` | Required |
| `target` | `TargetId` | Required |

Producer: [nvim/plugins/forge/lua/forge/views/harness/presentation.lua:838](../../lua/forge/views/harness/presentation.lua).

## session.active.document / PresentationRequest / node

Select `operation = "node"`. The native declaration is in [PresentationRequest](../../rust/crates/forge-harness/src/session/presentation/session.rs).

| Field | Native type / JSON value | Presence |
| --- | --- | --- |
| `operation` | `"node"` | Required discriminator |
| `request` | `super::nodes::NodeRequest` | Flattened fields from this type |

Producer: [nvim/plugins/forge/lua/forge/views/harness/presentation.lua:625](../../lua/forge/views/harness/presentation.lua).

## session.active.document / PresentationRequest / background_terminals

Select `operation = "background_terminals"`. The native declaration is in [PresentationRequest](../../rust/crates/forge-harness/src/session/presentation/session.rs).

| Field | Native type / JSON value | Presence |
| --- | --- | --- |
| `operation` | `"background_terminals"` | Required discriminator |

Producer: [nvim/plugins/forge/lua/forge/views/harness/controller.lua:1462](../../lua/forge/views/harness/controller.lua).

## session.active.document / PresentationRequest / recap

Select `operation = "recap"`. The native declaration is in [PresentationRequest](../../rust/crates/forge-harness/src/session/presentation/session.rs).

| Field | Native type / JSON value | Presence |
| --- | --- | --- |
| `operation` | `"recap"` | Required discriminator |
| `model` | `String` | Required |

Producer: [nvim/plugins/forge/lua/forge/views/harness/recap.lua:28](../../lua/forge/views/harness/recap.lua).

## session.active.document / PresentationRequest / session_name

Select `operation = "session_name"`. The native declaration is in [PresentationRequest](../../rust/crates/forge-harness/src/session/presentation/session.rs).

| Field | Native type / JSON value | Presence |
| --- | --- | --- |
| `operation` | `"session_name"` | Required discriminator |
| `generation` | [TextGenerationConfig](native-schemas.md#textgenerationconfig) | Required Utility selection |
| `opening_exchange_id` | `String` | Only for automatic naming from the first prompt |

Producer: [nvim/plugins/forge/lua/forge/views/harness/session_name.lua:50](../../lua/forge/views/harness/session_name.lua).

## session.active.document / PresentationRequest / terminate_terminal

Select `operation = "terminate_terminal"`. The native declaration is in [PresentationRequest](../../rust/crates/forge-harness/src/session/presentation/session.rs).

| Field | Native type / JSON value | Presence |
| --- | --- | --- |
| `operation` | `"terminate_terminal"` | Required discriminator |
| `id` | `String` | Required |

Producer: [nvim/plugins/forge/lua/forge/views/harness/controller.lua:1475](../../lua/forge/views/harness/controller.lua).

## session.active.document / PresentationRequest / highlight

Select `operation = "highlight"`. The native declaration is in [PresentationRequest](../../rust/crates/forge-harness/src/session/presentation/session.rs).

| Field | Native type / JSON value | Presence |
| --- | --- | --- |
| `operation` | `"highlight"` | Required discriminator |
| `document` | `DocumentId` | Required |

Producer: [nvim/plugins/forge/lua/forge/views/harness/presentation.lua:755](../../lua/forge/views/harness/presentation.lua).

## session.active.document / PresentationRequest / plan_open

Select `operation = "plan_open"`. The native declaration is in [PresentationRequest](../../rust/crates/forge-harness/src/session/presentation/session.rs).

| Field | Native type / JSON value | Presence |
| --- | --- | --- |
| `operation` | `"plan_open"` | Required discriminator |
| `expanded_files` | Array of file fold IDs | Defaults to empty. Requests complete bodies in the initial projection. |
| `document` | `DocumentId` | Required |
| `view` | `ViewId` | Required |
| `plan_id` | `String` | Required |
| `digest` | `String` | Required |
| `revision` | `Option<u32>` | Optional, null or omitted |
| `width` | `WidthProfile` | Required |
| `saved_source_digest` | `Option<String>` | Optional, null or omitted |
| `focused_annotation` | `Option<String>` | Optional, null or omitted |

Producer: [nvim/plugins/forge/lua/forge/views/plan_review/document.lua:490](../../lua/forge/views/plan_review/document.lua).

## session.active.document / PresentationRequest / plan_body

A file unfold requests the complete body from the review's saved revision.

| Field | Native type / JSON value | Presence |
| --- | --- | --- |
| `operation` | `"plan_body"` | Required discriminator |
| `document` | `DocumentId` | Required |
| `saved_source_digest` | `String` | Required |
| `file` | `String` | Required file fold ID |

## session.active.document / PresentationRequest / plan_action

Select `operation = "plan_action"`. The native declaration is in [PresentationRequest](../../rust/crates/forge-harness/src/session/presentation/session.rs).

| Field | Native type / JSON value | Presence |
| --- | --- | --- |
| `operation` | `"plan_action"` | Required discriminator |
| `input` | `DocumentInput` | Required |

Producer: [nvim/plugins/forge/lua/forge/views/plan_review/document.lua:604](../../lua/forge/views/plan_review/document.lua).

## session.active.document / PresentationRequest / plan_definition

Select `operation = "plan_definition"`. The native declaration is in [PresentationRequest](../../rust/crates/forge-harness/src/session/presentation/session.rs).

| Field | Native type / JSON value | Presence |
| --- | --- | --- |
| `operation` | `"plan_definition"` | Required discriminator |
| `input` | `DocumentInput` | Required |
| `source` | `crate::plan::WorkspaceDefinition` | Required |
| `target` | `crate::plan::DefinitionLocation` | Required |

Producer: [nvim/plugins/forge/lua/forge/views/plan_review/document.lua:569](../../lua/forge/views/plan_review/document.lua).

## session.active.document / PresentationRequest / plan_save_annotations

Select `operation = "plan_save_annotations"`. The native declaration is in [PresentationRequest](../../rust/crates/forge-harness/src/session/presentation/session.rs).

| Field | Native type / JSON value | Presence |
| --- | --- | --- |
| `operation` | `"plan_save_annotations"` | Required discriminator |
| `document` | `DocumentId` | Required |
| `saved_source_digest` | `String` | Required |
| `annotation` | `Vec<crate::plan::ReviewAnnotation>` | Required |

Producer: [nvim/plugins/forge/lua/forge/views/plan_review/document.lua:210](../../lua/forge/views/plan_review/document.lua).

## session.active.document / PresentationRequest / plan_view

Select `operation = "plan_view"`. The native declaration is in [PresentationRequest](../../rust/crates/forge-harness/src/session/presentation/session.rs).

| Field | Native type / JSON value | Presence |
| --- | --- | --- |
| `operation` | `"plan_view"` | Required discriminator |
| `document` | `DocumentId` | Required |
| `view` | `ViewId` | Required |
| `width` | `Option<WidthProfile>` | Optional, null or omitted |

Producer: [nvim/plugins/forge/lua/forge/views/plan_review/document.lua:475](../../lua/forge/views/plan_review/document.lua).

## session.active.document / PresentationRequest / plan_close

Select `operation = "plan_close"`. The native declaration is in [PresentationRequest](../../rust/crates/forge-harness/src/session/presentation/session.rs).

| Field | Native type / JSON value | Presence |
| --- | --- | --- |
| `operation` | `"plan_close"` | Required discriminator |
| `document` | `DocumentId` | Required |

Producer: [nvim/plugins/forge/lua/forge/views/plan_review/document.lua:112](../../lua/forge/views/plan_review/document.lua).

## session.active.document / PresentationRequest / open

Select `operation = "open"`. The native declaration is in [PresentationRequest](../../rust/crates/forge-harness/src/session/presentation/session.rs).

| Field | Native type / JSON value | Presence |
| --- | --- | --- |
| `operation` | `"open"` | Required discriminator |
| `document` | `DocumentId` | Required |
| `view` | `ViewId` | Required |
| `width` | `WidthProfile` | Required |

Producer: [nvim/plugins/forge/lua/forge/views/harness/presentation.lua:338](../../lua/forge/views/harness/presentation.lua).

## session.active.document / PresentationRequest / sync

Select `operation = "sync"`. The native declaration is in [PresentationRequest](../../rust/crates/forge-harness/src/session/presentation/session.rs).

| Field | Native type / JSON value | Presence |
| --- | --- | --- |
| `operation` | `"sync"` | Required discriminator |
| `document` | `DocumentId` | Required |
| `revision` | `DocumentRevision` | Required |

Producer: [nvim/plugins/forge/lua/forge/views/harness/presentation.lua:540](../../lua/forge/views/harness/presentation.lua).

## session.active.document / PresentationRequest / snapshot

Select `operation = "snapshot"`. The native declaration is in [PresentationRequest](../../rust/crates/forge-harness/src/session/presentation/session.rs).

| Field | Native type / JSON value | Presence |
| --- | --- | --- |
| `operation` | `"snapshot"` | Required discriminator |
| `document` | `DocumentId` | Required |

Producer: [nvim/plugins/forge/lua/forge/views/harness/presentation.lua:227](../../lua/forge/views/harness/presentation.lua).

## session.active.document / PresentationRequest / input

Select `operation = "input"`. The native declaration is in [PresentationRequest](../../rust/crates/forge-harness/src/session/presentation/session.rs).

| Field | Native type / JSON value | Presence |
| --- | --- | --- |
| `operation` | `"input"` | Required discriminator |
| `input` | `DocumentInput` | Required |

Producer: [nvim/plugins/forge/lua/forge/views/harness/presentation.lua:771](../../lua/forge/views/harness/presentation.lua).

## session.active.document / PresentationRequest / navigate_prompt

Select `operation = "navigate_prompt"`. The native declaration is in [PresentationRequest](../../rust/crates/forge-harness/src/session/presentation/session.rs).

| Field | Native type / JSON value | Presence |
| --- | --- | --- |
| `operation` | `"navigate_prompt"` | Required discriminator |
| `input` | `DocumentInput` | Required |
| `previous` | `bool` | Required |

Producer: [nvim/plugins/forge/lua/forge/views/harness/presentation.lua:874](../../lua/forge/views/harness/presentation.lua).

## session.active.document / PresentationRequest / select_agent

Select `operation = "select_agent"`. The native declaration is in [PresentationRequest](../../rust/crates/forge-harness/src/session/presentation/session.rs).

| Field | Native type / JSON value | Presence |
| --- | --- | --- |
| `operation` | `"select_agent"` | Required discriminator |
| `document` | `DocumentId` | Required |
| `sequence` | `u64` | Required |
| `run_id` | `Option<String>` | Optional, null or omitted |

Producer: [nvim/plugins/forge/lua/forge/views/harness/presentation.lua:902](../../lua/forge/views/harness/presentation.lua).

## session.active.document / PresentationRequest / close

Select `operation = "close"`. The native declaration is in [PresentationRequest](../../rust/crates/forge-harness/src/session/presentation/session.rs).

| Field | Native type / JSON value | Presence |
| --- | --- | --- |
| `operation` | `"close"` | Required discriminator |
| `document` | `DocumentId` | Required |

Producer: [nvim/plugins/forge/lua/forge/views/harness/presentation.lua:181](../../lua/forge/views/harness/presentation.lua).

## session.active.document / PresentationRequest / resize

Select `operation = "resize"`. The native declaration is in [PresentationRequest](../../rust/crates/forge-harness/src/session/presentation/session.rs).

| Field | Native type / JSON value | Presence |
| --- | --- | --- |
| `operation` | `"resize"` | Required discriminator |
| `document` | `DocumentId` | Required |
| `view` | `ViewId` | Required |
| `width` | `WidthProfile` | Required |

Producer: [nvim/plugins/forge/lua/forge/views/harness/presentation.lua:813](../../lua/forge/views/harness/presentation.lua).

## session.active.document / PresentationRequest / close_view

Select `operation = "close_view"`. The native declaration is in [PresentationRequest](../../rust/crates/forge-harness/src/session/presentation/session.rs).

| Field | Native type / JSON value | Presence |
| --- | --- | --- |
| `operation` | `"close_view"` | Required discriminator |
| `document` | `DocumentId` | Required |
| `view` | `ViewId` | Required |

Producer: [nvim/plugins/forge/lua/forge/views/harness/presentation.lua:791](../../lua/forge/views/harness/presentation.lua).

## session.active.document / PresentationRequest / open_view

Select `operation = "open_view"`. The native declaration is in [PresentationRequest](../../rust/crates/forge-harness/src/session/presentation/session.rs).

| Field | Native type / JSON value | Presence |
| --- | --- | --- |
| `operation` | `"open_view"` | Required discriminator |
| `document` | `DocumentId` | Required |
| `view` | `ViewId` | Required |
| `width` | `WidthProfile` | Required |

Producer: [nvim/plugins/forge/lua/forge/views/harness/presentation.lua:201](../../lua/forge/views/harness/presentation.lua).

## session.active.document / PresentationRequest / tool_open

Select `operation = "tool_open"`. The native declaration is in [PresentationRequest](../../rust/crates/forge-harness/src/session/presentation/session.rs).

| Field | Native type / JSON value | Presence |
| --- | --- | --- |
| `operation` | `"tool_open"` | Required discriminator |
| `input` | `DocumentInput` | Required |
| `document` | `DocumentId` | Required |

Producer: [nvim/plugins/forge/lua/forge/views/harness/tool_output.lua:126](../../lua/forge/views/harness/tool_output.lua).

## session.active.document / PresentationRequest / tool_demand

Select `operation = "tool_demand"`. The native declaration is in [PresentationRequest](../../rust/crates/forge-harness/src/session/presentation/session.rs).

| Field | Native type / JSON value | Presence |
| --- | --- | --- |
| `operation` | `"tool_demand"` | Required discriminator |
| `document` | `DocumentId` | Required |
| `revision` | `DocumentRevision` | Required |

Producer: [nvim/plugins/forge/lua/forge/views/harness/tool_output.lua:75](../../lua/forge/views/harness/tool_output.lua).

## session.active.document / PresentationRequest / tool_export

Select `operation = "tool_export"`. The native declaration is in [PresentationRequest](../../rust/crates/forge-harness/src/session/presentation/session.rs).

| Field | Native type / JSON value | Presence |
| --- | --- | --- |
| `operation` | `"tool_export"` | Required discriminator |
| `document` | `DocumentId` | Required |

Producer: [nvim/plugins/forge/lua/forge/views/harness/tool_output.lua:109](../../lua/forge/views/harness/tool_output.lua).

## repository.write / WriteAction / create_branch

Select `kind = "create_branch"`. These fields belong to `action` inside the writer prepare request. The native declaration is in [WriteAction](../../rust/crates/forge-host/src/rpc/git.rs).

| Field | Native type / JSON value | Presence |
| --- | --- | --- |
| `kind` | `"create_branch"` | Required discriminator |
| `name` | `String` | Required |

Producer: [nvim/plugins/forge/lua/forge/views/status/status_context.lua:157](../../lua/forge/views/status/status_context.lua).

## repository.write / WriteAction / commit_editor

Select `kind = "commit_editor"`. These fields belong to `action` inside the writer prepare request. The native declaration is in [WriteAction](../../rust/crates/forge-host/src/rpc/git.rs).

| Field | Native type / JSON value | Presence |
| --- | --- | --- |
| `kind` | `"commit_editor"` | Required discriminator |
| `command` | `String` | Required |
| `nvim_server` | `String` | Required |
| `amend` | `bool` | Optional, declared default |

Producer: [nvim/plugins/forge/lua/forge/integrations/commit.lua:400](../../lua/forge/integrations/commit.lua).

## repository.write / WriteAction / push

Select `kind = "push"`. These fields belong to `action` inside the writer prepare request. The native declaration is in [WriteAction](../../rust/crates/forge-host/src/rpc/git.rs).

| Field | Native type / JSON value | Presence |
| --- | --- | --- |
| `kind` | `"push"` | Required discriminator |

Producer: [nvim/plugins/forge/lua/forge/views/status/status_context.lua:145](../../lua/forge/views/status/status_context.lua).

## repository.write / WriteAction / publish_branch

Select `kind = "publish_branch"`. These fields belong to `action` inside the writer prepare request. The native declaration is in [WriteAction](../../rust/crates/forge-host/src/rpc/git.rs).

| Field | Native type / JSON value | Presence |
| --- | --- | --- |
| `kind` | `"publish_branch"` | Required discriminator |
| `name` | `String` | Required |
| `head` | `Option<String>` | Optional, null or omitted |

Producer: [nvim/plugins/forge/lua/github/open_pr.lua:596](../../lua/github/open_pr.lua).

## repository.write / WriteAction / pull

Select `kind = "pull"`. These fields belong to `action` inside the writer prepare request. The native declaration is in [WriteAction](../../rust/crates/forge-host/src/rpc/git.rs).

| Field | Native type / JSON value | Presence |
| --- | --- | --- |
| `kind` | `"pull"` | Required discriminator |

Producer: [nvim/plugins/forge/lua/forge/views/status/status_context.lua:146](../../lua/forge/views/status/status_context.lua).

## session.active.document / NodeAction / set_expansion

Select `action = "set_expansion"`. These fields extend the `node` operation and its shared `NodeRequest` fields. The native declaration is in [NodeAction](../../rust/crates/forge-transcript/src/nodes.rs).

| Field | Native type / JSON value | Presence |
| --- | --- | --- |
| `action` | `"set_expansion"` | Required discriminator |
| `expanded` | `bool` | Required |

Producer: [nvim/plugins/forge/lua/forge/views/harness/presentation.lua:627](../../lua/forge/views/harness/presentation.lua).

## session.active.document / NodeAction / load_more

Select `action = "load_more"`. These fields extend the `node` operation and its shared `NodeRequest` fields. The native declaration is in [NodeAction](../../rust/crates/forge-transcript/src/nodes.rs).

| Field | Native type / JSON value | Presence |
| --- | --- | --- |
| `action` | `"load_more"` | Required discriminator |

Producer: [nvim/plugins/forge/lua/forge/views/harness/presentation.lua:627](../../lua/forge/views/harness/presentation.lua).

## session.active.document / NodeAction / retry_loading

Select `action = "retry_loading"`. These fields extend the `node` operation and its shared `NodeRequest` fields. The native declaration is in [NodeAction](../../rust/crates/forge-transcript/src/nodes.rs).

| Field | Native type / JSON value | Presence |
| --- | --- | --- |
| `action` | `"retry_loading"` | Required discriminator |

Producer: [nvim/plugins/forge/lua/forge/views/harness/presentation.lua:627](../../lua/forge/views/harness/presentation.lua).
