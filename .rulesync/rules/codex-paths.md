---
targets: ["codexcli"]
---
# Path-specific instructions

Before working on a file, inspect the `globs` in `.rulesync/rules/*.md` with `rg -n "^  - '" .rulesync/rules`. Read and apply every matching rule, including overlapping project, crate and test rules. Repeat when the work reaches another area. Globs are repository-relative and `**/` includes zero directories.

The `targets` field controls generated outputs. Codex reads the matching sources directly because combining every rule in the root file can truncate project instructions.
