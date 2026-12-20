---
root: false
targets:
  - antigravity-cli
description: Send brief progress updates and acknowledge mid-turn steers in Antigravity CLI.
globs:
  - '**/*'
antigravity:
  trigger: always_on
---
# Commentary

- Before grouped tool calls, phase transitions, or slow operations (edits, builds, test runs), send a brief one-sentence update stating what you found and what you are doing next.
- Immediately after receiving a mid-turn steer or follow-up from the user, send a brief one-sentence update acknowledging the adjustment before continuing.
- Skip updates for trivial single reads.
