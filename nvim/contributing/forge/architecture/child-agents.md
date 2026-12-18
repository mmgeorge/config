# Harness child agents and inspection

A managed child has its own conversation and provider binding. The root session owns the assignment, its authority and the obligation to deliver a result. This separation lets a parent continue working while a child runs without giving the child control of the parent's task.

## Child ownership

The agent coordinator records the child, assignment and link to the assigning exchange together before publishing the launch. Each child processes one assignment at a time. Follow-ups reuse its conversation. Other children can run concurrently within the root's configured capacity.

The parent can finish a provider turn while children are active. Its [exchange](harness.md#exchanges-and-cancellation) stays open. Child completions enter the parent's inbox, where the owner can deliver them to an active turn or start a continuation. The [timeline](timeline.md) summarizes each child and loads its transcript on demand.

## Profiles

A profile selects the provider, model, instructions, history and access limits. The catalog combines built-ins with global and workspace Markdown definitions. Workspace definitions take precedence over global definitions of the same name. Built-ins reserve their names. A child retains its resolved selection across follow-ups.

A fresh child starts with its assignment. A fork can inherit completed conversation history through a compatible provider checkpoint. Across providers, Harness prepares a text handoff. Inherited context conveys no authority. The child's [permissions](permissions.md#access-and-approval) can narrow the parent's access, and the parent retains control of planning, completion and delegation.

## Repository reservations

Children share the same checkout. A shared repository reservation protects each assignment from conflicting exclusive operations, but two write-capable children can still change the same files. Checks and managed child work exclude each other. The coordinator checks both under the same lock so a queued launch cannot race check admission.

## Interruption

An interrupt cancels queued work and closes the affected child's pending approvals. Running work keeps its slot and lease until the owner confirms provider cleanup. If cleanup fails, the child remains in a closing state and a later interrupt can retry collection. After owner loss, recovery marks unfinished assignments interrupted without replaying them.

## Provider-native children

A provider's internal child thread has no managed assignment or Harness callback authority. The bridge filters its lifecycle and output so they cannot appear as work by the delegating turn.

## Session inspection

Inspection reads saved history through a read-only snapshot. Access depends on the caller's permission to read the target workspace. The target session's grants do not transfer. Results are paged, and diagnostic log inspection omits private fields. Reading history never acquires execution ownership of the inspected session.
