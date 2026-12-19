# GitHub services

The host shares repository storage, network access and a mutation queue across issue and [pull request review](pull-request-review.md) documents. Neovim owns local editing and presentation. The boundary matters when a request reaches GitHub but its confirmation never reaches the editor.

## GitHub HTTP client

The host pools REST and GraphQL requests across checkouts and limits concurrent work. It obtains credentials from `gh` for the selected host. An authentication rejection invalidates the cached token and allows one retry with fresh credentials. Rate limits, missing resources and transport failures remain distinct so callers can choose how to recover.

## Dropped images

Each editor maps local Markdown references to dropped files and their digests. Markdown text alone cannot authorize a file read. Before publishing, the host verifies the bytes and uploads the image. The save uses the confirmed URL. Upload and publication are separate writes, so an interrupted save can leave an unreferenced image.

## Repository storage and leases

Repository data is partitioned by host, owner and repository. Ordinary operations share a lease. Cache deletion requires exclusive access, and the lock lives outside the removable directory so recreation cannot bypass that protection. Network waits release database handles, allowing other local work to proceed.

## Issue synchronization

The host saves each page and its cursor together so an interrupted initial sync can resume. Later refreshes start with the newest changes and stop at the previous high-water mark. Preload reconciles the published snapshot with committed data in case publication was interrupted. Neovim filters the adopted snapshot locally for issue completion.

## GitHub pickers

The [authentication picker](../../../lua/github/auth.lua) reads active accounts
and scopes from `gh auth status`. It runs login and refresh in an editor
terminal so GitHub CLI owns browser authorization and credential storage.
The picker reads status again when the command exits. It does not change
the editor's environment or keep its own host list.

The repository issue picker reads synchronized data. Review requests and the user's open pull requests use the editor's asynchronous `gh` adapter. Selection opens a read-only preview using the issue or [review document](pull-request-review.md#review-documents) renderer. A new selection supersedes outstanding replies without replacing unsaved editor state.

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

The host owns the issue snapshot, published comments and saved field baselines. Neovim projects them into an editable document with a [metadata sidebar](../../../lua/github/sidebar.lua). Issues and pull requests share field pickers and comment rendering. Rendered Markdown retains source positions so links and edits address the original text even when lines wrap.

Saving captures the selected fields. The host checks current remote values, merges label and assignee changes by identity and rejects conflicting scalar edits. Confirmation advances only the submitted baseline. Text typed during the request stays dirty. A changed conversation can require another confirmation before a new comment is posted.

## Repository notifications

Notification rows use thread IDs independently of the issue or pull request they preview. Opening a preview leaves remote read state unchanged. Explicit actions such as marking a thread read go through the mutation queue. Local pins and unread markers remain separate from GitHub state.

## Remote mutations

The queue orders writes to the same resource while unrelated resources can progress independently. A multi-step operation retains ownership across its steps. The host keeps admitted work alive if the editor stops waiting and records confirmed steps for recovery.

A failure before dispatch can establish rejection. A lost response after dispatch can leave a write uncertain. A request ID correlates a response but cannot make replay safe. The queue blocks further writes to the resource until reconciliation addresses the unresolved operation. Reading a pull request title, for example, cannot settle a comment creation. The queue tracks uncertainty in memory, while the review service also saves submitted captures for recovery across restarts.
