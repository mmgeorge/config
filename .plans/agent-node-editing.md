# Explore Tree-sitter-anchored editing for agents

A Forge-owned edit tool could let an agent read the full source, target a Tree-sitter node and supply either a compact structured replacement or a source fragment. Forge would resolve the target, apply the edit and format the result before returning it. The agent could then review the actual diff and finish its turn with the same file contents the user sees.

## What the agent would do

The agent reads a file and asks for the node at a source position or looks up a declaration by name and enclosing scope. Forge returns the node's kind, source range and an identifier tied to the file revision. The agent can replace or delete that node, or insert source before or after it. A batch can update an import and a function together. Forge resolves every target against the same revision and rejects stale, ambiguous or overlapping edits with enough context to look up the targets again. Existing immutable source identities give the tool a starting point for revision checks. [Source identity](../nvim/rust/forge/crates/forge-syntax/src/syntax/tree.rs#L75)

Existing comments can be targeted directly when the grammar exposes them as nodes. To add a comment, the agent can insert it before a declaration at the declaration's indentation. An explicit option can include attached documentation when moving or deleting a declaration. Attachment follows the language's documentation rules and the comment's placement. A nearby standalone note stays independent. Forge's diff code already has leading-comment detection to examine for reuse. [Leading comments](../nvim/rust/forge/crates/forge-syntax/src/syntax/diff.rs#L188)

Comma-separated lists, empty files, incomplete code and prose are useful tests of the API. Try an enclosing node or file boundary first. Measure which legitimate edits still need a narrow text operation through the same Forge-owned tool. A rename across references needs symbol resolution when the task calls for one.

## Explore S-expressions for structured edits

Keep the file, revision and node handle in the tool call. Let the replacement use a language-specific S-expression so the agent can describe nested syntax without repeating JSON keys. For example, this call replaces the expression in `return value` in a TypeScript file.

```json
{
  "path": "discount.ts",
  "revision": "rev:42",
  "edits": [
    {
      "operation": "replace",
      "node": "node:20",
      "replacement": {
        "format": "sexpr",
        "text": "(call Math.min 100 (call Math.max 0 value))"
      }
    }
  ]
}
```

The file determines the language of the replacement. Rust can express a `match` with patterns that bind values in each arm.

```lisp
(match result
  (arm (Ok value) value)
  (arm (Err _) 0))
```

```rust
match result {
    Ok(value) => value,
    Err(_) => 0,
}
```

TypeScript can express an object whose literal types are preserved with `as const` and checked against a type using `satisfies`.

```lisp
(satisfies
  (as-const (object (mode "compact") (columns 2)))
  LayoutOptions)
```

```typescript
{ mode: "compact", columns: 2 } as const satisfies LayoutOptions
```

Tree-sitter resolves the target and gives Forge its source range. Forge parses the replacement notation separately into a typed expression, pattern or statement, checks that it fits the target, and prints it with the precedence and delimiters required by the language. The tool replaces the target's source bytes and reparses the candidate in context before formatting. Comments outside the target stay in place during the replacement.

Full coverage would require a constructor and printer for every supported construct. Prototype a small set of useful forms and accept an explicit source fragment through the same edit tool for unsupported forms. Parse source fragments in context too. Both inputs share the revision check, formatting policy and applied diff. Syntax validation can catch a malformed replacement. Project checks still establish type and behavior.

## Format before returning success

Forge builds a candidate in memory, applies the batch and runs the project's authorized formatting policy on the candidate. Start by exploring indentation and separator handling around the edit. Also test configured formatters that require the whole file as input. If a formatter changes unrelated regions, surface those changes in a preview before committing them. A required formatter failure returns a recoverable error before writing.

Forge verifies that the file still has the expected revision, commits the formatted candidate and returns its new revision and the exact applied diff, including formatter changes. Subsequent reads and edits use that revision. Formatting finishes within the edit call, so there is no late rewrite between the agent's verification and its final answer. The agent can run checks on the bytes it just reviewed.

## Replace the default editing tools

Teach the agent through the tool descriptions and a short workflow instruction. Read the source, resolve the node, submit related changes as a batch, and review the returned diff. Make stale-target recovery explicit so the agent can continue after a concurrent edit.

Try the tool alongside native editing first to measure how readily agents choose it. A profile that makes it the sole write path depends on the provider adapter and write permissions. Verify tool suppression and the Forge tool's availability for Codex, Claude, Copilot and Antigravity across new and resumed sessions. Account for shell writes, delegated agents and other write-capable tools when evaluating that profile. Forge already uses provider-specific controls for some native workflow tools. Support for replacing native file edits remains an investigation. [Provider architecture](../nvim/contributing/forge/architecture/providers.md)

## What to measure

Run the same tasks with the agent's default tools and with the Forge tool. Include an import plus a body change, a declaration move with documentation, a list edit, a concurrent user edit and a formatter that rewrites beyond the target. Measure task success, unintended changes, retries, tool calls and time to the final verified diff. Check whether the final answer accurately describes the bytes on disk and whether formatting generated follow-up work.

Compare structured replacements with source fragments on the same node targets. Record how often agents can express the requested edit directly, how often they fall back to source, and whether structured forms reduce mistakes around precedence, patterns or list separators. The potential payoff is predictable changes around syntax boundaries and consistent formatting across providers. The experiment should establish whether that benefit survives the extra target lookup and whether the tool gives agents enough flexibility to finish ordinary tasks.
