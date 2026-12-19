---
name: multi-agent
description: >-
  Coordinate independent assignments using the current provider's native
  delegation tools. Use when splitting work, following up or integrating results.
targets:
  - '*'
---

# Delegate independent work

Keep the next dependency local. Delegate a bounded outcome when you can advance separate work while the child runs. Use only native delegation operations exposed in the current session. If delegation is unavailable, continue locally. Respect the user's explicit agent choices.

## Choose the stage

Identify the next observable result, its prerequisites and the permitted check that will prove it. In Forge, the main agent runs project checks. Main may start checks during delegated work and delegate new work while checks run. Children report verification needs to Main.

For a Forge interaction regression, reproduce it through the host with `MockProvider`, confirm the intended assertion fails and verify the fix before unrelated parallel edits. Keep parallel work within the current stage.

## Agree on ownership

Name the outcome, relevant files and symbols, constraints, exclusions, acceptance criteria and validation owner. Include current decisions and any context a new conversation needs. Give each shared interface one writer at a time and agree on dependencies before splitting edits.

During Implement, give each child the accepted revision, permitted snapshot context and file ownership. The main agent owns plan amendments, conformance and completion. A Goal that references a Markdown plan remains a Goal.

Children read the cited requirements and applicable instructions, preserve concurrent changes and surface conflicts or missing evidence. Report changed paths, assumptions, evidence and outstanding work.

## Coordinate and verify

Continue independent work. Use the provider's available status, waiting, messaging and cancellation operations. A queued message or returned handle does not prove the child finished. Confirm the result before depending on it.

Review the combined diff against the original requirements and inspect shared interfaces. Run targeted checks against the intended inputs. Repeat affected checks if later edits invalidate their results. Resolve failures before advancing and report unverified behavior separately from completed edits.
