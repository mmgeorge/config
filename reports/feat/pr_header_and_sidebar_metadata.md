# Show branch and commit context under the PR title and prioritize sidebar activity

## Use case

When opening a pull request in Forge, reviewers want to confirm what they are reviewing, see how recently it changed, and know who is expected to act next. Forge currently puts the source branch, target branch, and head commit in separate **Head** and **Base** blocks in the right sidebar. **Activity** appears below the other metadata, and the sidebar does not show the current viewer's subscription status or who has participated in the PR.

## Requested interface

Show the source and target branches directly below the PR title, followed by a visually muted line with the abbreviated head commit SHA and subject. Start the sidebar with **Activity**, **Status**, **Reviewers**, and **Assignees**, in that order. Keep the remaining metadata below those rows and add **Subscription** and **Participants** when available.

**Proposed syntax (pull request header and right sidebar):**

```text
Header
Add keyboard shortcuts for search
feature/search-shortcuts → main
7b2e4a1  Add a shortcut to clear the search field

Right sidebar
Activity:     Updated 2 hours ago
Status:       Open
Reviewers:    @river
Assignees:    @sam
Repo:         example/search-app
Author:       @alex
Labels:       enhancement
Milestone:    Search improvements
Subscription: Subscribed
Participants: @alex, @river, @jules
```

## Expected behavior

Forge uses this layout by default in the pull request view without requiring configuration. The branch line reads from source on the left to target on the right. The commit line shows the PR head even when the reviewer selects a different commit. The sidebar no longer duplicates **Head** and **Base**, and the existing metadata fields retain their current behavior.

**Subscription** shows the signed-in viewer's subscription to this pull request, not their watch status for the repository. **Participants** shows people GitHub identifies as having participated in the PR, distinct from the requested reviewers and assignees. Show each of these rows only when its data is available. If either is unavailable, the rest of the sidebar still appears, and Forge does not report an unknown subscription as unsubscribed or unknown participants as an empty list.

This request changes what the pull request view displays. It does not add controls for changing subscriptions or alter commit selection, diffs, or other Forge views.