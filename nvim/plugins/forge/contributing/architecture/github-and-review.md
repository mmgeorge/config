# GitHub services

The host shares repository storage, network access and a mutation queue across issue and [pull request review](pull-request-review.md) documents. Neovim owns local editing and presentation. The boundary matters when a request reaches GitHub but its confirmation never reaches the editor.

The host supplies recovery configuration, the repository store and analysis resources to `forge-github`, then installs its commands as one service. Within that service, the storage owner handles repository metadata, notifications and the mutation queue. The issue document owner starts synchronization through storage. The review document owner prepares creation forms and handles requests to save drafts and settle recorded writes. Both document owners share a GitHub client and use draft revisions to detect conflicting local edits. [GitHub service](../../rust/crates/forge-github/src/lib.rs) · [Storage](../../rust/crates/forge-github/src/service.rs) · [Issue documents](../../rust/crates/forge-github/src/documents/issues/editor.rs) · [Review documents](../../rust/crates/forge-github/src/documents/service.rs)

## Background jobs

Storage operations, remote reads and mutations have independent concurrency limits. Closing a document releases its place in the registry. Admitted writes retain the state they need to finish and settle. At shutdown, the GitHub service drains issue work, review work, storage and HTTP reads concurrently. The host joins repository and analysis workers after the feature shutdown phase and logs each failure before exiting. Each GitHub owner retains unfinished work if the wait times out or the caller cancels it, so a later shutdown can continue collecting results. [Issue and review jobs](../../rust/crates/forge-github/src/documents/jobs.rs) · [GitHub shutdown](../../rust/crates/forge-github/src/lib.rs) · [Host shutdown](../../rust/crates/forge-host/src/host.rs)

## GitHub HTTP client

The host pools REST and GraphQL requests across checkouts and limits concurrent work. It obtains credentials from `gh` for the selected host. An authentication rejection invalidates the cached token and allows one retry with fresh credentials. Rate limits, missing resources and transport failures remain distinct so callers can choose how to recover.

## Dropped images

Each editor maps local Markdown references to dropped files and their digests. Markdown text alone cannot authorize a file read. Before publishing, the host verifies the bytes and uploads the image. The save uses the confirmed URL. Upload and publication are separate writes, so an interrupted save can leave an unreferenced image.

## Repository storage and leases

Repository data is partitioned by host, owner and repository. Ordinary operations share a lease. Cache deletion requires exclusive access, and the lock lives outside the removable directory so recreation cannot bypass that protection. Network waits release database handles, allowing other local work to proceed.

An issue and a pull request use the same item draft format. The draft store merges each update with the current file under its draft lock. A field omitted by an update retains its saved value. Fields that support an explicit clear distinguish it from omission. An issue save can therefore update its own text while retaining the review summary, comments and progress. [Draft storage](../../rust/crates/forge-github/src/draft.rs) · [Review fields](../../rust/crates/forge-github/src/draft/review.rs)

## Issue synchronization

The issue service opens the cache for the selected repository and starts synchronization through shared storage. It can forward progress tagged with the initiating request. Progress is advisory. The storage job owns the page commits and the final result. [Issue synchronization command](../../rust/crates/forge-github/src/documents/issues/editor.rs)

The first sync commits each page, its cursor and the number of records fetched together. Open and all-issue imports have separate counters because their rows overlap. When an older cursor has no count, the editor omits the fraction rather than guessing from cached rows.

Incremental sync sends two lists in one GraphQL request, both filtered by the last completed update timestamp. Open issues include the description and picker fields. Closed issues include only the number and update time. Each list has its own cursor, so subsequent requests omit a list once it finishes.

Forge advances the checkpoint to the newest timestamp across both lists only after both finish. An interrupted refresh can replay earlier pages without skipping closures. A closure updates only the state and timestamp of an indexed issue. Forge ignores unknown closures and excludes closed rows from the open issue list.

Each repository has an independent `issues.sqlite` cache. The host commits issue rows, labels, assignees, project memberships, typed field values, FTS5 entries and sync progress together. Field values belong to a membership so conditions on one project cannot match a different project's status. Comments stay outside the cache. Title annotations beside `#123` references and `#` suggestions read open issues from this cache. The editor queries a repository the first time a visible reference or a suggestion needs it, keeps the numbers, titles and label names in memory, and filters suggestions there so typing never waits on storage. After each sync the editor reloads the lists it already holds. Issues synced by another Neovim appear after that reload. [Issue index](../../lua/github/issue_index.lua). The first SQLite sync starts from GitHub rather than importing a previous cache or its cursor.

## GitHub pickers

The [authentication picker](../../lua/github/auth.lua) reads active accounts
and scopes from `gh auth status`. It runs login and refresh in an editor
terminal so GitHub CLI owns browser authorization and credential storage.
The picker reads status again when the command exits. It does not change
the editor's environment or keep its own host list.

The repository issue picker requests 100 rows at a time. SQLite applies filters and marker membership before pagination. FTS5 indexes titles, labels and descriptions, but the picker restricts matching to title prefixes. If no titles match, the host scores ordered character matches in the filtered titles. The editor discards superseded queries and restarts pagination when the database revision changes.

The cross-repository search supplies its own descriptions. Selecting an issue renders a local snapshot without fetching comments or project fields. The picker stays visible until the editable document can replace it. For indexed issues the editor then requests a refresh, which merges remote changes with local edits. An unindexed issue needs a remote read before opening. Review requests and open pull requests use the asynchronous `gh` adapter and the [review document](pull-request-review.md#review-documents) renderer.

The issue picker matches the GitHub remote before reading local actions.
It captures the selected issue when opening the action list, then loads
the discussion only after confirmation. The editor appends the discussion
as untrusted data to the chosen Markdown prompt. Status checks the worktree
list again, verifies an existing checkout or prepares a new one, and passes
the prompt to [Harness](harness.md). Project instructions stay in the
repository rather than in the checkout or terminal code.

Each PR tab loads its search results before requesting the latest commits and CI results in a single GraphQL query. The picker matches replies by PR URL so pinning a row or switching repositories cannot attach a result to another PR with the same number.

The picker matches Git remotes to the PR's base repository before reading local branches. A branch can exist without a worktree, so the download indicator uses local refs rather than open panes. Pulls share the worktree picker's fast-forward checks. Opening a branch passes its full ref and tip to the worktree service for verification before checkout or WezTerm launch.

## Issue details and metadata

The host keeps the issue snapshot, published comments and saved field values. Neovim displays them in an editable document with a metadata sidebar. Issues and pull requests share field pickers and comment rendering. Rendered Markdown retains source positions so links and edits address the original text even when lines wrap. [Issue editor](../../rust/crates/forge-github/src/documents/issues/editor.rs) · [Metadata sidebar](../../lua/github/sidebar.lua)

Saving captures the selected fields. The host checks current remote values, merges label and assignee changes by identity and rejects conflicting scalar edits. Confirmation advances only the submitted baseline. Text typed during the request stays dirty. A changed conversation can require another confirmation before a new comment is posted.

## Repository notifications

Notification rows use thread IDs independently of the issue or pull request they preview. Opening a preview leaves remote read state unchanged. Explicit actions such as marking a thread read are sent directly, because repeating one is harmless and nothing else waits on it. Local pins and unread markers remain separate from GitHub state.

## Remote mutations

The queue orders writes to the same resource while unrelated resources can progress independently. A multi-step operation retains ownership across its steps. The host keeps admitted work alive if the editor stops waiting and records confirmed steps for recovery.

A failure before sending establishes rejection, and so does an HTTP client error other than a request timeout, because GitHub refused the write. This covers comments, issue replies, reviews, reviewer changes and pull request creation. If GitHub receives a write but its response is lost, replaying the request could repeat the write. The queue blocks further writes to that resource until Forge can establish the original outcome. Reading a pull request title, for example, cannot settle a comment creation. The queue tracks uncertainty in memory. The review service also saves submitted requests to support recovery after restart. [Mutation queue](../../rust/crates/forge-github/src/queue.rs) · [Review mutations](../../rust/crates/forge-github/src/review_mutation.rs)

For a new pull request or conversation comment, Neovim sends the user's choices through `github.review.mutate`. The host saves the PR form for a creation request. For either operation it checks for a retained record on the resource. An earlier creation takes precedence even when the new submission has identical text. Otherwise the host reads the actor, assigns the operation ID and records the request before dispatch. It verifies the actor and the remote target before sending the write.

Neovim presents recovery choices for the recorded phase and sends the decision to the review service. The service uses the shared recovery store to verify an explicitly linked remote result against the original request. Recovery can also close an unknown outcome or retry local settlement. It never resends the captured write. [Review commands](../../rust/crates/forge-github/src/documents/service.rs) · [Recovery choices](../../lua/github/mutation.lua)

If a project write loses confirmation, the service retains the affected resource, membership and field in the queue. It checks the remote state on refresh while holding the same resource’s queue lease. A match for the desired value confirms the edit. A match for the original value leaves the local edit staged for an explicit retry. A conflicting value, incomplete read or replaced item leaves the local edit available for review. The queue requires evidence for the same operation before releasing its uncertainty. [Project writes](../../rust/crates/forge-github/src/service.rs)
