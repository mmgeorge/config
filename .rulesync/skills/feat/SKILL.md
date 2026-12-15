---
name: feat
description: >-
  Review and prioritize proposed Forge features, including feature requests saved
  by /report feat in reports/feat/. Use when deciding what to work on next, checking a
  new idea for overlap, or finding requests that should be combined or sequenced.
targets:
  - '*'
---

# Review Forge feature requests

Review proposed features for Forge itself. Use `/report feat` to file a request and `bugs` to investigate an existing Forge bug report.

1. **Gather proposals.** Resolve the dotfiles root from `harness_config` → `locations.config_directory` in Harness. Outside Harness, use a verified dotfiles checkout identified by the user or by an available `XDG_CONFIG_HOME`. If the root is still unknown, ask for its location. Read the saved requests in `reports/feat/` and any proposals supplied by the user. When the user names a request, focus the review there and compare it with related requests. If there are no proposals, say so.
2. **Verify the gap.** Identify each proposal's user workflow, requested outcome, and essential constraints. Check the relevant Forge docs, entry points, and tests in the current checkout to see which parts already work and which gaps remain. Check relevant plans when they provide evidence of work underway. Label uncertain implementation status, scope, and effort explicitly.
3. **Compare overlap and dependencies.** Compare workflows and observable outcomes even when requests use different names or propose different interfaces. Identify duplicates, partial overlap, prerequisites, and conflicting expectations. Say which parts overlap and which still need separate work. Recommend combining requests when one change can satisfy both. Recommend sequencing when one request enables another.
4. **Recommend what to work on.** Order the strongest candidates using the user's stated priorities, user impact, dependencies, and likely effort and risk. Explain any assumptions that affect the order. For the first choice, name the smallest useful user-facing scope. Explain why other requests should wait, be combined, or be dropped if Forge already covers them. If a missing fact could change the recommendation, name it.
5. **Return the review.** Link the relevant reports and the evidence behind each recommendation. Return the review in chat by default. Change report files or start implementation only when requested.
