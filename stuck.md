# Follow-ups

## Critical failure — Missing prompt before the SCM cleanup goal paused

Forge session `250d9a57-2296-4da7-b3d2-33078ffa74a0` in `D:\config`, goal `fully impl @scm-cleanup-plan.md`. The work and check results are in exchange `ec6334ce-c1d6-48ec-aa75-824b24b28794`. In the status exchange `947fc484-27b0-43de-bc97-64412ce93b00` the user asked what was left. In `30c1b8aa-38e2-4a42-8900-0d064eaca256` they asked whether the assistant had gotten stuck.

The implementation was in the working tree, and the build and focused tests had passed. The full Rust run `c931a4a3-d88e-4844-873f-2135b6c3644c` stalled during result collection. The migration check found 119 destinations already missing at `HEAD`, and Rust lint and LuaLS still reported existing issues. The assistant reported asking how to handle the missing destinations and whether to include the broader lint and type-check cleanup. Full Rust verification and the phase commits were still open.

The user said, “Weird but I wasn't prompted here?” They also reported that the status made it look like the assistant was still working. The Harness log repeatedly recorded the original foreground turn waiting before `session.turn.cancel` arrived at 20:24:31 PST on December 1, 2026. Harness forwarded completion for that turn at 20:24:39, then started the separate “What all is left?” exchange at 20:24:42. The log confirms the original turn was still open during the wait. It leaves the reason for the wait and the status text the editor rendered unverified.

Follow up by tracing whether a scope question reached Forge and the editor, and why the status appeared active while the turn was waiting. The earlier assistant explanation attributed the pause to marking the goal blocked. Establish the exact pause trigger from the session events, including the recorded cancellation.

## Check remains running after all test results arrive

Session `250d9a57-2296-4da7-b3d2-33078ffa74a0`, exchange `e0f1d7ee-aa39-4c68-97a8-b9c0894235ec`, run `c7bc75c3-c21d-4348-bfb4-e3373ec20cb7`. The user saw Lua tests stuck at `74/74` and restarted the agent. The retained result contains 73 passing cases and one timeout in `harness_attachments.test.lua::harness_attachments`. The Rust build passed. The Lua command remained unfinished until cancellation after about 103 seconds.

The run's `7.adapter/events.jsonl` ends with `{"event":"complete"}` after the last case output. The Lua adapter therefore finished publishing the protocol. Its outer loop waiting for a worker result file does not explain this occurrence. `ScriptAdapter::stream` still waits for `AdapterProcess::wait`, which drains output and awaits the owned process worker. That worker also waits for descendant collection through the process wrapper. The retained evidence does not distinguish a runner stuck during exit, a surviving descendant, an open output pipe, or a stalled collector. Do not treat the completion event alone as permission to release process ownership.

The earlier Rust run `ea4a8bc4-7e50-42e5-9f89-e637ea79ff77` printed `1601 passed, 8 skipped` but also failed to reach a terminal check result before interruption. The two runs share the process collection path, but a common cause remains unproven. The current Git changes contain the Lua missing-terminal-result fix and transcript response changes, not a fix for this post-protocol stall.

Follow up with process identity and collection-boundary diagnostics during a live occurrence, including root exit, stdout/stderr closure, remaining descendants, and worker completion. After restart, `check_list` showed no active runs. Existing Git filesystem-monitor daemons were observed, but their creation predates this run and does not establish ownership of this stall. Avoid killing unrelated processes or repeatedly rerunning the suite without collecting that evidence.
