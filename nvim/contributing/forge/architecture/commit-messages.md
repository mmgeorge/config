# Commit-message generation

A generated message is only as accurate as the context it receives, and a raw diff of a large change either exceeds the model's budget or buries the edit in lockfile noise. `GenerationService` therefore builds a compact, syntax-aware excerpt, and keeps generation in conversations separate from interactive Harness.

## Context selection

When the worktree's private Git directory contains `MERGE_HEAD`, Status
publishes the first non-comment line of `MERGE_MSG` with its inventory.
About shows that subject on first paint, or `Merge in progress` if the draft
has no subject. Entering a merge releases this view's generation request and
invalidates late results. Refocus does not build a diff excerpt or start
automatic generation while the merge is pending.

Status `cc` opens an editor-local `gitcommit` draft without reserving the index.
For a merge it reads the full worktree-local `MERGE_MSG` named by the Status
context. The draft appends a commented file summary from the Status snapshot
at open. A buffer mark tracks the start of the footer so submission captures
only the message above it. Regeneration replaces the message and preserves
the summary. Git runs `prepare-commit-msg`
and the other configured hooks only after submission, so a hook can change or
reject the submitted text. Amend still uses Git's interactive editor bridge.

HEAD generation includes tracked changes and untracked files, staged generation compares the index with HEAD, and amend generation reads the latest commit's old and new objects. All three, and PR descriptions, use one native diff and excerpt formatter. Ignored paths and `filter=lfs` paths are excluded before any content is read. Other binary and unsupported sources keep an inventory entry without an excerpt.

Status chooses staged changes when any exist and otherwise uses the HEAD comparison.
`forge.integrations.ai_commit` retains drafts by workspace and comparison for the
editor process. A new Status context reuses that cache without validating intervening
Git changes; its source-change tracking starts from the reopened view.
The shared Status `regenerate_about` command forces a new About request through
the same generation owner used by the commit editor. That owner cancels the prior
request, rejects superseded responses, and transfers waiting consumers to the
replacement, so an open commit editor receives the replacement rather than an
obsolete result.

Status and each commit editor are separate consumers of one request. Manual input,
a write, or closing the editor releases only that editor, and the owner cancels a
request when its last consumer leaves. An About request therefore outlives an
editor that stops waiting for it, and the draft stays reusable.

Status decides whether to regenerate on refocus from the HEAD object and the file
generations of the paths About describes. That comparison is only as stable as the
generations, so a refresh that finds no change must not increment them. See
[Status](status.md).

## Excerpt rules

The system instructions and user prompt together hold at most 500,000 UTF-8 bytes, counted before JSON escaping. The prompt lists changed paths with full counts, then excerpts in path order, with test and spec paths last. Emission stops at the byte limit.

| Content | Treatment |
| --- | --- |
| Declarations | Each matched declaration keeps its enclosing signatures and its first 20 changed body rows. Added and removed functions keep only attributes, documentation, and signatures. |
| Context | Two unchanged rows surround each change, and omissions render as `... N lines (+A -D)`. |
| Imports | Standalone imports count in the inventory but are left out of excerpts. |
| `.md` and `.txt` files | Every changed row is kept. |
| Renamed files | They appear in the list without excerpts. |
| License and lock files | They appear only in the inventory. Matching uses the final filename, case-insensitively. |
| Unavailable grammars or malformed syntax | Plain diff excerpts are used. Optional syntax work shares a two-second deadline. |

Overloads are never paired by position, and ambiguous matches keep body excerpts.

`ForgeDebugCommitPromptPreview [head|staged|latest_commit]` returns the exact system and user strings with their byte count, without calling a provider.

## Temporary generation

The draft borrows the Status window. Submit captures its text once, queues the
commit on the document request queue and restores Status without waiting for
hooks. Later stage inputs capture their displayed targets immediately and run
after the commit and its Status refresh. The host gives the commit a worktree
writer reservation, but captures no HEAD or index precondition. Git commits
the index it sees at execution. Aborting an unsubmitted draft never starts Git.

`HarnessService.generate_text` runs commit and PR text generation through the shared temporary-generation lifecycle. Each request captures worktree identity, branch, HEAD, and recent reachable commit messages, then supplies the prepared evidence to a fresh provider conversation. It never resumes or appends to the interactive conversation.

The Commit model settings store the independently selected provider, model, reasoning, and service tier. Existing Background preferences seed an initial Commit selection; saving that selection stores it independently. Temporary generation does not use a persistent `BackgroundManager` conversation or its compaction policy. The Background timeline describes retained Background work, not these temporary requests.

The shared helper resolves model choices against the temporary binding's catalog. It supplies no host tools or selected resources, denies permission callbacks, disables writes, and requests native read-only sandboxing where supported. Adapters use their native controls to suppress tools, inherited resources, and hooks. See [Providers](providers.md) for the adapter contract and minimum CLI versions.

The host keys repository generation by workspace, state root, provider, and launch command. It begins preparing a conversation while the first draft's repository evidence is collected. Each draft claims the current spare or starts a new conversation on demand. Once the claimed binding is ready, the host starts preparing one replacement while the draft runs. The spare accepts a single draft and is retired when a request changes the workspace, launch configuration, model settings, or generation purpose.

Copilot and Codex keep a CLI warm under the generation owner and open their spare in that process. Claude opens its spare in a fresh CLI, and Antigravity starts a worker with a private profile. Both the claimed conversation and the spare belong to the host's shutdown boundary.

The helper delivers the validated draft as soon as the provider settles the turn. A retained worker closes and collects the conversation while the editor can submit a new request. Cancellation reaches the addressed job and still triggers cleanup. Errors before delivery include any cleanup failure. Cleanup failures after delivery go to the provider trace, and host shutdown collects remaining jobs and runtimes.

When a CLI cannot launch or is below its adapter's minimum version, generation reports the selected executable and normalized cause. Versions above the minimum remain eligible without an exact-version certification gate.

## Background conversation reuse

A host retains one Background conversation per workspace. It reuses the conversation while its provider and model match the request, even when the workspace's branch or commit changes. The request still captures its Git context so the provider receives evidence from the intended comparison. The Background viewer lists saved workspace conversations by last activity and accepts an explicit session ID within that workspace.
