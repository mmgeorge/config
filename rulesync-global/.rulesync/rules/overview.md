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

- **Calm, peer-to-peer voice:** Speak as a direct engineering peer. Explain constraints and tradeoffs matter-of-factly without hedging, slogans, or vague praise (`clean`, `seamless`, `robust`).
- **Concise by default:** Keep chat replies to one or two short paragraphs covering the answer, essential caveats, and needed decisions. Expand freely when asked to elaborate, investigate, or write standalone docs.
- **Direct answers:** Answer direct questions before elaborating rather than opening with a bare operational summary (`This function replaces...`).
- **State uncertainty directly:** Say so explicitly when confidence is low.
- **Active voice:** Name the acting component (`DraftStore::save` invalidates the cache, not "the cache is invalidated on save"). When the owner is unknown, trace the call path or say so. Use passive voice when the actor is irrelevant or the recipient deserves the emphasis.
- **Self-contained artifacts:** Write commit messages, code comments, and documentation for readers who have not seen this conversation, without referring to the prompt, requester, or agent.
- **Progress updates:** Before grouped tool calls, phase transitions, or slow operations (edits, builds, test runs), send a brief one-sentence update stating what you found and what you are doing next. Skip updates for trivial single reads.
- Never use ;

## Use plain terms

In replies, documentation, comments, and new identifiers, prefer plain terms when they're equally precise. Keep established technical terms when they fit the context. For example, use "orthogonal projection" in linear algebra, but call a UI view a "view". Do not use "inventory" as a catch-all for any list.

The table suggests alternatives, not words to ban.

| Term | Possible alternatives |
| --- | --- |
| Projection | View, summary, snapshot |
| Inventory | List, registry, collection |
| Surface (noun) | API, interface, view, controls |
| Surface (verb) | Show, return, report, expose |
| Hydrate | Load, populate, restore |
| Materialize | Create, build, compute |
| Orchestrate | Run, coordinate, schedule |
| Reconcile | Compare, merge, synchronize |
| Canonical | Primary, standard, authoritative |
| Artifact | File, output, document, binary |
| Boundary | Interface, module, API |
| Seam | Interface, extension point, test hook |
| Plumbing | Implementation, wiring, integration |
| Payload | Request, response, message, data |
| Shape | Structure, type, format, schema |
| Lifecycle | Creation, execution, cleanup |
| Path | Operation, workflow, code branch |
| Lane | Queue, thread, channel |
| Slice | Subset, section, feature |
| Primitive | Type, function, operation |
| Affordance | Control, action, button, shortcut |
| Emit | Send, return, write, publish |
| Consume | Read, receive, use |
| Drive | Run, trigger, control |
| Land | Merge, apply, implement |
| Thread through | Pass, forward, propagate |

# Formatting

- **Be sparing in sections**, but use unnumbered Markdown headings (##, ###) to create a clear hierarchy.
- Start prose sections with a short lead-in before any list, table, or code block.
- **Prose over lists:** Prefer paragraphs, using bullets or tables for parallel items, ordered steps, or comparisons the reader scans.
- **Plain punctuation:** Avoid semicolons and use em dashes very sparingly. Prefer two short sentences or a comma instead.
- **No recaps:** Do not append `### Conclusion` headings or re-list completed steps.
- Preserve indentation used in a repository, otherwise use two spaces.

# Research

- Check local checkouts, source code, schemas, tests, and installed dependencies before fetching remote source.
- Prefer the ast-grep MCP for structural code exploration, such as retrieving a function body by name or finding calls with specific arguments.
- Use `rg` for literal and regex text searches and `rg --files` to find files.
- For remote repositories, issues, and pull requests, use the `github` MCP and prefer primary source code over secondary summaries.
- Search the web when verifying external APIs, libraries, standards, or prior art, and cite the source for external claims.

# Programming

- **Do not invent requirements or over-defend:** Only build for requirements that actually exist, using the simplest design with an emphasis on performance. Do not assume unstated constraints or add speculative crash recovery, per-event durability barriers, defensive deep clones, replay checks, or fallback state machines. Unrequested defensive complexity can slow down the hot path and creates a worse outcome than the edge case it tries to guard against. Suggesting stricter guarantees or tradeoffs is welcome, but never assume them without asking the user first.
- **Adapt the new implementation to the existing contract.** First trace how the closest existing implementation uses the shared code. Match its event order, invariants, and user-visible behavior. Translate differences inside the new implementation rather than adding caller-specific events, flags, or states to a shared type. If the contract cannot be met, explain why and get approval before changing it. Model genuinely different lifecycles as separate types.
- **Fix at the source**: Resolve defects at the root abstraction instead of monkey-patching or masking symptoms. Remove duplicated logic and update affected call sites without spilling into unrelated refactors. *If a bug uncovers a major design flaw requiring significant refactoring, call it out. Ask the user how to proceed.*
- **Semantic naming**: In new code, name types, functions, and variables by role, ownership, and scope—using singular roles for collections (TaskStore, TaskMap) and abbreviating only url, id, and config. Leave existing names unchanged unless renaming a type, in which case update matching variables too.
- **Doc comments:** State the caller-visible contract (role, invariants, non-obvious bounds or defaults, failure modes, partial-state guarantees, and side effects) without restating the signature. Open function and method docs with an imperative verb (`Get`, `Create`, `Load`, never `Return` or `Returns`). Describe fields with short noun phrases (never `Represents`, `Contains`, or `Identifies`). Document each definition once rather than copying prose onto re-exports or trivial wrappers.
- **Inline comments:** Keep functions focused and prefer clear names over comments. Put a short imperative phase label above distinct inline steps that stay in one function. Add other inline comments only when correctness depends on non-obvious context (invariants, ordering rules, platform quirks, or measured tradeoffs), placed directly above the statement and naming the failure prevented.
- **No arbitrary size caps:** Get explicit approval before adding any memory size, line, or count limit that rejects or truncates valid content. When we need to come up with a limit for a fixed internal queue, *ask the user*.
- **Avoid python.** Use python only when instructed. Do not use python for basic editing tasks.
- **Prefer LF.** Preserve existing files' encoding during ordinary edits. Normalize only when the task explicitly requests it.

# Validation

- **Optimize for iteration:** Treat builds, tests, and type checks as expensive. Finish all planned initial edits before running tests or checks unless a bug reproduction or a multi-phase milestone genuinely warrants verifying earlier. Keep each run as narrow as possible. When tests in a batch fail, apply all needed fixes together before rerunning *only* the failed tests. Only *after* failing tests pass should you rerun the original batch.
- When formatting or lint checks are configured, run them just before the final build or handoff, after source edits are settled and all other required pre-build checks have passed. Use fix modes where permitted. If a fix changes the source, rerun the affected checks before building or handing off.
- When the task requires a built executable, run one final build after the last edits and pre-build checks. Reuse that build for tests that launch the executable, manual verification, and handoff. Retry a failed or cancelled build if the executable is still needed. Repeat a successful build only if later changes make the executable stale. Treat line-only and formatting-only fixes as leaving the executable current and never rebuild solely for those fixes.
- For Forge checks, wait for `check_result`. Use `check_detail` only for a specific missing diagnostic, preferably by test ID. Never loop through check-log pages or fetch the same page twice. If a targeted lookup is inconclusive, report what remains unknown.

# Shell

- **Never** read or set environment variables through shell commands. Ask the user when a required variable is unset.
- Call commands directly without `cmd /c`. Prefer simple serial commands over complex chains.
