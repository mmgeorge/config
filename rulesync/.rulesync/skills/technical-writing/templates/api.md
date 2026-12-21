# Reference Profile

*Read when writing or revising standalone API reference pages, CLI references, HTTP or RPC endpoint docs, or configuration schema guides.*

## Goal

Let a caller predict what an interface, command, or setting accepts, what it returns, how it fails, and what invariants hold without reading the implementation.

## Sections

Organize standalone reference pages around the interface callers actually use:

### Overview and stability

- State what the API, CLI, or configuration owns in one paragraph.
- Note prerequisites, versioning or compatibility boundaries, and scope (workspace vs. user-level, process lifetime, persistence).

### Operations, commands, or endpoints

- Open each entry with one imperative sentence stating what the operation does.
- Document required and optional inputs, valid formats, bounds, defaults, and side effects (disk writes, network calls, background tasks, idempotency).
- List failure modes (error codes, exit codes, HTTP status codes), what triggers each, and whether a failure leaves partial state behind.

### Configuration fields and schemas

- Describe each field with a short noun phrase naming its value, type, default, and valid range.
- Avoid filler openers such as "Represents," "Contains," or "Identifies."
- Call out interactions between settings, precedence rules, and migration or deprecation behavior.

### Examples

- Include one minimal, verified invocation or config snippet showing realistic inputs and expected output.

## Leave out

- Do not restate parameter types or flag syntax already shown in the signature table.
- Do not describe private internals, memory layout, or internal helpers unless callers depend on them directly.
- Do not mix source-code doc comments into standalone reference prose. Keep generated schema annotations in code and link to them where appropriate.
