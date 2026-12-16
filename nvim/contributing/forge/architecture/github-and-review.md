# GitHub services

A remote GitHub write can succeed while its response is lost, and two writers to the same pull request can interleave. Forge therefore gives the shared host sole ownership of remote operations, durable GitHub data, and reconciliation. No GitHub request needs Harness initialization, and GitHub failures never invalidate Harness state.

`ForgeRuntime` gives the issue and [pull request review](pull-request-review.md) services handles to one `GithubService`. Each service owns its documents. Both services and the notification picker use `forge-github` for remote requests, synchronization, storage, leases and recovery.

## GitHub HTTP client

Every GitHub read and write runs through one `GithubClient` owned by `ForgeRuntime`, which sends REST and GraphQL requests over a pooled HTTPS connection. At most four requests run at once across all checkouts. Each request names its host explicitly, maps it to `api.github.com` or the Enterprise `/api/v3/` and `/api/graphql` roots, and has a 120-second deadline. Dropping a request future cancels the request, so shutdown only rejects new requests and waits for admitted ones to finish.

For host operations, `gh` serves as the credential source. `TokenStore` runs `gh auth token --hostname <host>` once per host and caches the result, so Forge inherits `GH_TOKEN`, `GH_ENTERPRISE_TOKEN`, or the user's `gh auth login` without reading credential storage itself. A 401 response discards that host's token and retries the request once with a fresh one. The retry is safe for writes, because GitHub rejects an unauthenticated request before acting on it. A missing login fails as `Unauthorized` and names `gh auth login`.

Responses are classified from documented signals rather than message text: 401 is `Unauthorized`; 429, or 403 with an exhausted `x-ratelimit-remaining` or a `retry-after` header, is `RateLimited`; 404 is `NotFound`; and the GraphQL error types `RATE_LIMITED` and `NOT_FOUND` map the same way. Any other failure status, or a GraphQL response that reports errors, is `Transport`. A request that fails during admission, token lookup, or connection establishment is marked not sent, and a mutation that fails that way is `Rejected`. Any later failure leaves the write `Uncertain`, which the remote queue holds for reconciliation. The two REST collections that `gh --paginate` used to merge follow `Link: rel="next"` within the API host; every other collection pages through its own cursor.

The client decodes each commit or user page into typed records under one admission permit. Decoders keep complete collections without count limits and treat an empty collection as success. Missing fields, malformed JSON, invalid pagination, and failed responses stay errors. Failure diagnostics keep at most 64 KiB, and that budget never applies to successful content.

`github.pull_request.creation.context` resolves the repository from the checkout's Git remotes, as `gh` does: a remote marked `gh-resolved = base` wins, then `upstream`, `github`, and `origin`. It reads the canonical name and node identity through GraphQL.

## Dropped images

The GitHub editor keeps a document-local map from opaque Markdown destinations to dropped files and their SHA-256 digests. The terminal preview looks up those destinations in source lines or rendered URL marks. Markdown alone cannot grant access to a file. Local file references expire when the editor releases the document.

At publication the host checks the digest against the bytes it will send, resolves the numeric repository ID and uploads to `uploads.github.com` without following redirects. The editor reuses confirmed URLs for identical content in that document. The normal save and recovery paths receive hosted Markdown. Batched reviews first update the saved cards by revision and then submit the resulting revision. An upload and the following publication are separate writes. A lost upload response may leave an unreferenced asset.

## Repository storage and leases

Repository data lives under `stdpath("data")/forge/github/<host>/repos/<owner>/<repo>/`. `RepositoryLease` coordinates processes through lock files beside the repository directory, so deleting and recreating the directory cannot split cooperating hosts across different locks. Ordinary operations take a shared lease, deletion takes an exclusive lease, and an incompatible request reports Busy immediately.

`GithubService` admits at most 8 blocking storage jobs and 16 asynchronous remote jobs, keeps admitted jobs after a caller drops its receiver, and drains them at shutdown. Remote waits never hold a database handle, so storage transactions proceed while a sync waits on the network.

Deletion runs through the `delete_cache` operation of `github.issue.list`. Rust takes exclusive ownership, rejects redirected paths, closes database handles, and removes the directory. A removal failure reports the error and can leave partial deletion.

## Issue synchronization

`issue_index.sync_repo` sends one typed `github.issue.sync` request, and `GithubService` owns pagination, freshness, rate-limit delays, page persistence, and leases.

Initial history resumes the saved cursor. Once history is complete, refresh starts at the newest page and stops at the high-water mark fixed before the refresh. Each page of at most 100 records commits its cursor, high-water state, and revision in one transaction, then publishes an open-issue snapshot, so a failed later page keeps earlier progress. Rate-limit failures get at most three retries with sixty-second timers. A non-manual refresh skips remote reads only when its history is complete, its snapshot exists, and its last check is under ten minutes old.

A process can die between a page commit and snapshot publication. Every preload therefore first sends `reconcile_snapshot`, which compares the published snapshot with committed state and rebuilds a missing or mismatched file without contacting GitHub. A database without a committed page reports not ready, not an empty success. Lua adopts only the reconciled revision.

`#` completion filters the adopted snapshot synchronously, and never issues a storage request, disk read, or GitHub search per keystroke. Lua coalesces sync requests by database path, and it rejects a resolved hostname that differs from `repo_cache.hostname()` before dispatch.

## GitHub pickers

`github.pickers` uses the shared Forge picker for issues, review requests and
the user's open PRs. The repository issue page reads the synchronized snapshot
and adopts refreshed results when synchronization finishes. The other lists
use the GitHub plugin's asynchronous `gh search` adapter. My PRs fetches review
decisions and check rollups together through `gh api graphql`, matching results
by URL. Each scope keeps its search and selected item as rows arrive.

`github.picker_preview` owns the nonfocusable window above the list. Selection
and width changes supersede pending replies. The existing document stays visible
until the next snapshot is ready. The host's `github.issue.document` preview
operation reads cached issue details matching the row's update time or refreshes
them remotely. It returns the same Markdown source blocks as an open issue
without taking an editor lease or running draft recovery. Issue previews use
the editor's thread renderer. PR previews pass the header and subsequent
sections through the [Overview renderer](pull-request-review.md#review-documents).
The picker supplies a read-only buffer and owns the two nonfocusable windows.
Both renderers project the same fields and load projects for the selected
subject. A new selection retires the previous project's pending updates.

## Issue details and metadata

The shared comment renderer wraps individual oversized Markdown rows within the card. Each fragment retains its source byte interval so link targets and highlights remain aligned across line breaks. The field editor uses virtual asterisks for unsynced values and messages so the marker never enters the Markdown or the save capture.

`forge-github-issues` owns issue edits, refresh and restoration. It schedules presentation work on the host's shared analysis pool and renders Markdown through `forge-markdown`. Issues and pull requests share the field revision, merge and save rules in `forge_buffer::edit` and the activity timestamps in `forge_buffer::presentation_time`.

`github.detail` reads one issue through GraphQL, following every label, assignee, project item, and comment page, persists it under the repository lease, and returns a normalized `DetailRecord`. The decoder keeps every comment, label, assignee, and project item, and rejects mismatched repository or issue URLs. Lua shares one pending fetch per issue and may show a cached detail while refreshing.

`github.document_window` mounts issues and PRs in a separate tab when the originating window has `winfixbuf` set. On close it releases that tab if the document still occupies its only window.

The [metadata sidebar](../../../lua/github/sidebar.lua) projects the header beside the title and conversation. The document retains the canonical rows and edit anchors. Both layouts hide Repo and Author. The reviewer picker still reads the PR author from the source. Line conceal hides the remaining metadata rows in the main window while the split is visible. Sidebar actions use the same field pickers, staged values and save commands as the main document. Picker previews project snapshot fields into a non-focusable window and measure Markdown at the remaining width. GitHub thread cards use the full text width after gutters and indentation.

The issue buffer `Issue:///<document>` uses `acwrite`, so `:write` produces an explicit field capture. Initial rendering marks the buffer modified only for dirty fields or restored edits. Typing sends no request, and closing a dirty buffer hides it, so reopening restores unsaved text.

After an issue save, the snapshot request returns the same envelope as opening an issue. The editor applies its nested snapshot and adopts the accompanying fields and recovery state only when the snapshot applies. In PR buffers, comment cards delegate editability and the modified flag to the document so a clean comment cannot clear a pending header edit.

The issue editor projects the original Markdown through `forge.draft_comments` as one thread. The description owns the root. Published replies and draft replies share that root and use Forge Markdown previews at the card width. Before applying native updates, `github.issue_thread` restores the source rows and their original body range.

The issue editor keeps independent fold choices for the description and each reply across projection changes. Published replies use the GitHub comment ID so inserting another reply keeps the same messages folded.

The issue composer submits the description as a single body edit and publishes each reply or comment edit through `github.issue.document`. It waits for confirmation before closing. Rejection leaves the draft open. An unknown delivery retains a marked card and blocks automatic replay. The GitHub recovery journal records each submitted comment mutation.

For new issue and PR conversation comments, `github.conversation` reads the parent node and latest comment through `conversation_head` when the composer opens and again on confirmation. It compares comment identities and creation times so an edit or deletion exposing an older comment does not trigger a warning. Distinct IDs in the same second prompt conservatively. Declining restores editability in the original composer. Accepting checks the new baseline again, including after uploads. The last read and the GitHub write are separate requests.

Issue cards use a flush-left frame and a heading with the author and relative creation time. Only GitHub's `lastEditedAt` marks a message edited. A viewer-owned comment carries its REST ID in the browse target so local edits follow the same message across refreshes. The service verifies ownership against the displayed issue and the remote adapter rechecks the parent and actor before writing.

`github.projects` inserts local rows after Activity in the issue thread and PR Overview. Fetching project definitions separately keeps those rows out of native text captures. The editor tracks membership and field changes by node ID. On save it uses the item ID confirmed by each new membership for subsequent field writes. Each confirmed step advances its own baseline. Project writes have no local journal. Refresh after a lost response before retrying.

The issue preview command opens a selectable description beside the editable issue. The preview uses the latest local description and its own window width. It refreshes when the local source or layout changes, including when text has yet to be saved.

Input pickers store local pin markers under `forge/input-picker` in Neovim's state directory. GitHub scopes pins by host, repository and field across issues and PRs. The picker groups pinned matches first after filtering and keeps the document's selection order independent of the display order.

`github.field_editor` resolves a picker by the header row in issues and PR Overview. The host renders the label and padding as real text. Only the value range participates in draft capture. The native change observer accepts replacements there from the picker and draft restoration. Descriptions and comments keep their native Markdown editing guards.

`github.field_picker` chooses a `text`, `single_select` or `multi_select` subtype for the shared `forge.shared.input_picker`. The picker owns a scratch search line and renders filtered choices as virtual lines. It keeps the selection independent of the filtered results. Status uses local options. Repository choices arrive through `github.issue.document`. Applying a selection checks the originating document, window and range. Assignee and reviewer changes require confirmation before replacing the value. The document immediately submits the selected region with exactly one matching capture. Omitting the region on explicit document save includes pending fields. Project pickers submit only their changed memberships or field and retain failures for explicit retry.

The host checks submitted fields against a fresh GitHub observation. It merges label and assignee changes by identity, rejects conflicting scalar changes and resolves milestone and branch names before dispatch. The remote queue retains the captured baseline and desired value for reconciliation. A confirmed issue write invalidates its in-memory detail and requests a fresh repository list.

The issue layout owner stages one open, close, or resize while it prepares a reflow at the oldest live view's width. It checks that the source still matches before publishing the reflow and adopting the view change.

`github.metadata` merges contributors and collaborators into a case-insensitive map of unique logins. One failed source still yields metadata with its diagnostic, and failure of both keeps the previous file. A metadata job honors a ten-minute freshness window and atomically replaces `metadata.json`. Invalid cached JSON reports a failure instead of an empty result. Lua reads this file and never writes it.

Responses larger than one transport frame use request-correlated segmented delivery. Frame size bounds each chunk, never the total response.

## Repository notifications

`github.notifications` opens the shared tabbed picker for the current repository. `github.notification.list` pages participating threads, selecting the inbox or Done with GitHub's `is_done` filter. The host filters unsupported subjects after computing the next cursor. Lua keys rows by the decimal thread ID and uses the subject number only for previews, opening documents and counting comments. Only visible rows request counts. Selection uses the same issue and PR previews as the other GitHub pickers. Background opens mount the ready document in a new tab without entering it.

`github.notification.action` routes explicit Read, Done and Unsubscribe requests through the GitHub mutation queue. The picker waits for confirmation before updating the row. Previewing and opening never send a read mutation. Local pin and unread markers use separate files keyed by host, repository and thread ID. These markers are independent of the issue and PR pickers' local archives.

## Remote mutations

The GitHub adapter decodes pull requests, requested reviewers, pending comments, numbered issues and milestones, reviews, and empty acknowledgements into `ReviewReceipt`. The recovery journal keeps the untagged response shape for confirmed steps and user-linked results. Reconciliation reads the typed receipt directly, including the creation URL, comment identity and text, and lifecycle state.

`RemoteQueue` orders every write by normalized hostname, repository, and issue or PR number. It admits at most 64 operations and 64 resources, with FIFO order per resource and independent progress across resources. A running operation keeps ownership across multi-step transitions. `GithubService.run_mutation` owns queue admission, task retention, and shutdown, and keeps active writes after their response receivers drop.

A write with an unknown outcome marks its resource uncertain under an evidence scope: the pull request, one comment node, or one creation operation. Any unresolved scope blocks later writes to that resource, and only a read-only reconciliation in the matching scope clears it, so a title observation cannot settle a comment write.

Mutations echo a `clientMutationId` that the response must return. This correlates the immediate response but gives no server-side idempotency, so only a proven pre-dispatch failure counts as a rejection, and every other failure is reported as unknown. No mutation retries automatically. Uncertainty is process-local, and the review service persists submitted captures through its recovery store.

Each request in a planned write carries the captured operation identity and its own step-specific mutation. The recovery lease persists intermediate confirmations before the next step begins, then transfers its settled record to the response owner.
