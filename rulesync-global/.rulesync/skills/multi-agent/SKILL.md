---
name: multi-agent
description: >-
  Coordinates delegated work in Forge Harness. Use before calling agent tools
  to choose a child profile, assign work, send updates, inspect a blocker,
  interrupt a child or integrate results. Applies when agent_* is on.
targets:
  - '*'
---

# Delegate through Forge Harness

Keep the next dependency local. Delegate a bounded outcome when you can advance separate work while the child runs. Use the tools and enabled profiles advertised in the current permissions.

Use no more than 4 agents at a time unless requested otherwise.

## Choose the stage

Identify the next observable result, its prerequisites and the permitted check that will prove it. Complete prerequisite checks before spawning. Checks cannot start while delegated agents are active, and active checks hold new launches. Respect the user's limits on validation and report missing evidence.

For a Forge interaction regression, reproduce it through the host with `MockProvider`, confirm the intended assertion fails and verify the fix before unrelated parallel edits. Keep parallel work within the current stage. Approval of a later stage leaves earlier prerequisites in force.

## Choose the child

Honor explicit profile choices. Match enabled descriptions to the assignment. Use `explore` for investigation, `worker` for general work and a specialist such as `code-writer` for scoped edits when available. During Implement, use `plan-implementor` for an accepted workstream. A Goal that cites a Markdown plan remains a Goal. For independent review, give requirements and evidence and leave the conclusion open.

Use `agent_spawn` with `text`, an explicit `profile` for a built-in, and `access` when needed. Request `read` for inspection or `write` for edits. Both parent and profile must allow writes. Omission uses profile access.

The profile determines history. Fork normally copies the last finished conversation on the same provider. Without a usable checkpoint it starts fresh. Across providers, Fork sends finished history to the selected provider as a text handoff that may omit context. Fresh shares the permitted workspace without passing the parent conversation. Include decisions and discoveries from the current exchange in every assignment.

## Agree on ownership

Name the outcome, plan path and section, relevant symbols and locations, constraints, owned files, exclusions, acceptance criteria and validation owner. Give each shared interface one writer at a time. Agree on dependencies before splitting edits and hand ownership over explicitly.

Example assignment

> In `src/auth.rs`, fix the expired-session case in `docs/login.md` under “Session expiry”. Preserve the existing error type. Cover expired and still-valid tokens in the same module. I own the caller and will run the checks. Flag any required interface change before editing it.

Children read the cited requirements and applicable instructions, preserve concurrent changes and surface conflicts or missing evidence before guessing. Report changed paths, assumptions, evidence, outstanding work and suggested checks. The parent owns integration, project checks, plan amendments and conformance.

## Coordinate and verify

Continue independent work. Use `agent_list` to identify a child, `agent_activity` for a specific blocker or conflict and `agent_tool_output` for the relevant call reference. Avoid polling. When only delegated work remains, end your turn. Harness delivers child results and can resume you sooner for user input.

Use `agent_send` for information. Queued means Harness saved the message. A steered outcome means the provider accepted it live. Unconfirmed means live receipt is uncertain. No receipt proves action. Sending to an idle child leaves it idle. Use `agent_followup` for another assignment in the same conversation. Restate the plan location, current criteria and superseded instructions. Use `agent_interrupt` when work must stop. It also cancels queued follow-ups.

Review the combined diff against the original requirements and inspect shared interfaces. Once children settle, run permitted targeted checks. Resolve failures before advancing and report any unverified behavior separately from completed edits.
