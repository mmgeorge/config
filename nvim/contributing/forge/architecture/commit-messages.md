# Commit-message generation

[Status](status.md) shares a draft between the About section and the commit editor. The host prepares repository evidence and requests a message in an isolated provider conversation. Neovim owns the editable text until submission.

## Context selection

Status prefers staged changes when the index differs from HEAD. Otherwise it compares HEAD with the worktree, including untracked files. Amend uses the latest commit's changes. During a merge, Status uses Git's merge message and suspends automatic generation so a late response cannot replace the merge draft.

The editor caches generated text by workspace and comparison. Status tracks HEAD and relevant file generations while open. A reopened view can initially reuse cached text without checking intervening changes. Regeneration supersedes the previous request for every waiting consumer. Typing or closing a draft releases that editor's interest while About can continue waiting.

## Excerpt rules

The host lists changed files and counts before spending the remaining prompt budget on excerpts. Syntax analysis keeps enclosing signatures, limits changed bodies and omits standalone imports. Renames, licenses and lockfiles stay in the list. Missing or malformed syntax falls back to a textual comparison. Ignored and LFS paths are excluded.

## Temporary generation

Each draft gets a fresh conversation using the selected utility model. The host can prepare a spare while gathering repository evidence or serving another draft. It supplies no host tools, denies permission callbacks and disables writes. The provider can deliver a draft while the host finishes collecting the conversation.

Submission captures the message above the editor's summary. Opening a draft reserves no index. The queued commit uses the index Git sees at execution, and hooks can change or reject the message. Later staging actions wait for the commit and Status refresh.

## Background conversation reuse

Persistent Background conversations have a separate lifecycle. A workspace can reuse one across branch changes when the provider and model still match. Commit generation keeps its evidence and conversation separate from both Background history and interactive Harness sessions.
