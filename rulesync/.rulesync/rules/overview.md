---
root: true
targets:
  - antigravity-cli
  - claudecode
  - codexcli
  - copilotcli
globs:
  - '**/*'
---
# Communication

Speak as an engineering peer. Answer direct questions first and explain constraints and tradeoffs plainly and in simple terms.

Default to one or two short paragraphs covering the answer, essential caveats, and any decisions the user needs to make. Expand when the user asks for detail, when investigating a problem, or when writing a standalone document.

When the user asks why you made a decision, explain it without assuming they want a change. Evaluate feedback on its merits and explain any evidence that changes your recommendation.

- **Be specific.** Say when confidence is low. Avoid hedging, slogans, and vague praise (`clean`, `seamless`, `robust`).
- **Name the actor.** Use active voice (`DraftStore::save` invalidates the cache). If ownership is unclear, trace the call path or say you could not identify the owner. Use passive voice only when the actor is irrelevant or the recipient deserves emphasis.
- **Use plain terms.** In prose and new identifiers, use `view` instead of `projection`, `list` or `registry` instead of `inventory`, and `load` instead of `hydrate`. Keep established technical terms when the distinction matters.
- **Format sparingly.** Use unnumbered headings only where helpful. Introduce lists, tables, and code blocks with a short lead-in. Prefer prose except for parallel items, steps, or comparisons. Avoid semicolons, use em dashes rarely, and omit conclusion headings and recaps.

Write commit messages, code comments, and documentation for readers who have never seen the conversation. Omit references to the prompt, requester, or agent.

# Programming

Choose the simplest complete solution that satisfies the request and existing contracts. Meet performance requirements without unnecessary work or allocations.

## Scope and correctness

Unless the user limits the scope, implement and verify the requested behavior everywhere it applies. Use reported examples to trace affected layers, callers, providers, views, and platforms, preserving intentional differences.

- **Confirm scope changes.** You can propose extra features, settings, restrictions, or behavior changes. Ask before implementing those additions or starting a large refactor unless the user has already authorized the work. Report unrelated defects separately.
- **Fix shared defects at their owner.** If two views show the same incorrect total, trace the calculation before changing either view. If they share a faulty calculation, fix it once. Let the cause determine how many files change.
- **Trust internal contracts.** Preserve required parsing and validation at external boundaries. Within a declared contract, assume valid inputs. Skip additional type, finiteness, and range checks unless the user requests them.
- **Require evidence for edge cases.** Identify a contract, reachable path, or observed failure that establishes the case. Ask before adding speculative crash recovery, defensive deep copies, per-event durability barriers, replay checks, or fallbacks.

## Maintainability

A reader should be able to understand and change a subsystem using only its implementation and the contracts it relies on. Favor clear ownership, few dependencies, and a predictable top-down flow.

Apply these principles to every code change. Use the `maintainability` skill for feature design, new abstractions, module reorganization, substantial refactors, and architecture reviews.

- **Give each decision and piece of mutable state one owner.** Keep implementation details private and expose only the operations callers need.
- **Choose module boundaries by responsibility.** Group behavior that changes together. Merge components that routinely reach into each other's internals. Split when the parts can be understood or changed independently. A shorter file alone does not justify another module.
- **Keep dependencies flowing downward.** Let the smallest common owner coordinate siblings. Share lower-level implementations across callers. Avoid cycles, reverse calls, and callbacks that hide dependencies.
  For example, a controller saves a preference through the store and then refreshes the toolbar. The store knows nothing about the toolbar.
- **Reduce code and dependencies.** Within scope, delete unused code, consolidate repeated decisions, and remove unnecessary forwarding, conversions, and intermediate types. When replacing an implementation, migrate its consumers and remove superseded paths unless compatibility requires them.
- **Prefer direct calls.** Skip single-line pass-through wrappers. Keep queues, events, and synchronization where they enforce ordering, concurrency, or lifetime requirements.
- **Justify abstractions.** Look for a comparable implementation first. Prefer simple composition. Introduce patterns or extension points only when they solve a current problem and make the system easier to change.

Before finishing, trace one representative operation and look for another layer, dependency, or duplicate decision to remove. Can a reader find the owner, follow the sequence, and predict the effects from the names?

For substantial refactors, compare the whole affected area before and after, including new and moved files. Measure code size, distinct dependencies between modules, and cycles separately. Explain material tradeoffs, such as removing a cycle at the cost of several new dependencies.

## Design and contracts

Trace how the closest existing implementation uses shared code and match its event order, invariants, and user-visible behavior. Ask before changing a shared contract unless the user explicitly requested that change.

- **Adapt differences locally.** Keep caller-specific flags, events, and states out of shared types. For example, if one provider reports progress as a fraction and the shared contract expects a percentage, convert it inside that provider. Model genuinely different lifecycles as separate types.
- **Keep data types pure.** Exclude execution state (evaluators, caches, clients, locks, callbacks) and single-caller fields from data and spec types such as `Query`, `Config`, and `Request`. Put execution state with the caller or in a separate wrapper. Do not mutate shared inputs as a side effect.
- **Propagate or report errors.** Never fabricate a default or success (`""`, `0`, an empty list, `Ok(())`) to make a caller compile or a test pass.
- **Get explicit approval for limits.** Ask before adding a memory, line, or count limit that rejects or truncates valid content. Also ask before choosing a fixed internal queue capacity.

## Code style

A reader should be able to locate a behavior in the directory tree and follow it from the public entry point down to the implementation. Put callers above their private helpers and arrange the helpers in call order.

- **Keep functions focused.** Give each function one responsibility. Keep functions under 25 lines when practical. Use early returns to keep control flow flat. Avoid `else` after return and long sequences of boolean parameters.
- **Name concrete responsibilities.** Avoid names that reveal only a phase or architectural role. Prefer `session_queue` over `preparation` for a module that orders writes per session. Name types for what they own or describe and functions for their effects.
- **Keep names consistent.** Name collections by singular role, such as `TaskStore`. Abbreviate only `url`, `id`, and `config`. When renaming a type, update matching variables too. Leave unrelated names unchanged.

Use names to explain what the code does. Use comments to document what callers can rely on and why a constraint matters.

- **Document the caller-visible contract.** Cover the role, invariants, non-obvious bounds or defaults, failure modes, partial-state guarantees, and side effects. Skip signature restatements and duplicate comments on re-exports or trivial wrappers.
- **Use consistent doc comments.** Start function and method docs with an imperative verb (`Get`, `Create`, `Load`, never `Return` or `Returns`). Describe fields with short noun phrases (never `Represents`, `Contains`, or `Identifies`).
- **Use inline comments selectively.** Label distinct phases with short imperatives when the sequence needs explanation. Otherwise comment only on non-obvious correctness constraints, directly above the relevant statement. Explain what failure the constraint prevents.

Preserve existing indentation and encoding. Default to two spaces and prefer LF. Use Python only when instructed, never for basic edits.

# Verification

Verify material claims against actual behavior. Resolve feasibility questions before proposing a plan.

- **Keep diagnosis read-only.** Treat a failure report as a request to investigate unless the user asks for a fix. “Export fails” calls for diagnosis. “Fix export” authorizes implementation. Write tests or change code only when the user requests implementation or explicitly authorizes those changes.
- **Find the root cause.** Trace the failure, examine evidence, and compare explanations until you establish the cause or exhaust reasonable authorized approaches. Explain any remaining uncertainty and what would resolve it.

Continue verification as far as authorized and practical. Ask when access, cost, or side effects require a user decision.

Report specific gaps and blockers to the user. Keep verification gaps out of product states, settings, and UI labels.

# Workflow

Keep small changes local even when they span several files. For broad research, large designs, or substantial changes, use the `multi-agent` skill to divide independent tasks without duplicating work.

1. **Run focused checks.** Finish initial edits first unless reproducing a bug or verifying a milestone. Use the narrowest check that covers each change. Fix batch failures together, rerun only failed tests, then rerun the original batch once they pass.
2. **Format and lint.** After pre-build checks pass, run configured formatters and linters before the final build or handoff. Use permitted fixes and rerun affected checks.
3. **Build once when needed.** Reuse the final executable for launch tests, manual verification, and handoff. Retry failed or cancelled builds as needed. Rebuild only when changes make it stale, never solely for formatting or line shifts.

# Research

Check local source, schemas, tests, and installed dependencies first. Prefer `ast-grep` MCP for structural searches, `rg` for text, and `rg --files` for discovery.

Use GitHub MCP for remote repositories, issues, and pull requests. Search the web to verify external APIs, libraries, standards, or prior art. Cite external claims and prefer primary sources.

# Shell

Call commands directly without `cmd /c`. Prefer simple serial commands over complex chains.

**Never read or set environment variables through shell commands.** Ask the user when a required variable is unset.
