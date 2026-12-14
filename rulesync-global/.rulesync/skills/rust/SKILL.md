---
name: rust
description: >-
  Design, implement, refactor, review, and test Rust code. Use for .rs files,
  Cargo.toml, type and invariant design, synchronization, Serde, Facet,
  thiserror, rustdoc, FFI, dynamic libraries, hot reload, and Criterion or
  Samply performance profiling.
---

# Rust

## Required conventions

- **Module organization:** Follow [the item ordering and visibility rules](references/modules.md#item-ordering-and-visibility) whenever you add, move, or reorder Rust declarations. Group top-level items by kind and put public and restricted-visibility items before private items within each group. Keep inherent and trait `impl` blocks beside the type definition in its defining module. Never move an `impl` to another module just to access private items there. Expose the needed operation on its owning module or type with the narrowest visibility that reaches its callers. Check the surrounding declarations before finishing.
- **Validate once:** Keep validated fields private and enforce invariants in fallible constructors or `TryFrom` (routing deserialization through `#[serde(try_from = "...")]` or Facet's proxy). Use newtypes or standard types (`Duration`, `PathBuf`, `NonZero*`) for confusable primitives, `Option` instead of sentinels, and `From`/`TryFrom` instead of lossy `as` casts.
- **Enums over strings:** Treat `String` or `&str` for a finite set of cases as a code smell. Use exhaustive enums for closed cases, choices, states, and boundary contracts instead of `kind: String`, `bool` parameters, `serde_json::Value`, or co-dependent `Option`s, boxing large variants when `clippy::large_enum_variant` fires. Parse external protocols inside the receiving adapter, separating provider observations, internal state, and wire notifications. Preserve unrecognized values in an `Unknown(raw)` variant when callers need them.
- **Map keys and wire shapes.** Audit maps by how callers use their keys. Give fixed fields a struct. Use maps for runtime names, IDs, or paths. When a peer sends an object and only its keys matter, a private `BTreeMap<String, serde::de::IgnoredAny>` decoder can skip the values. Consume its keys directly or collect a set if the application retains them. Document why values are skipped or forwarded unchanged.
- **Typed serialization with Serde or Facet.** Model known fields with structs and alternatives with enums. Reuse the owning type or an SDK model and derive the project's serialization traits. Apply the same rule to RPC arguments, replies, events, configuration, stored records, mocks, and tests. Pass typed values between components. Encode only when the next consumer needs encoded data, such as a socket, file, database column, or external API. Decode at ingress. Compare typed values directly and keep typed keys in memory. When an existing persisted digest requires the exact wire representation, stream into the digest writer. Avoid allocating JSON for equality, hashing, quoting strings, or converting between models. Use a typed projection when a consumer needs only a few fields. Reserve `serde_json::Value`, equivalent dynamic values, and manual `json!` construction for strictly necessary generic internals, such as a codec forwarding arbitrary extensions. Isolate that exception to the smallest field or module and explain why its shape is unknown. Avoid string-key indexing, hand-built maps, raw JSON strings, and conversions through JSON between known types. Use the `protocols` skill for transport design and `testing` for test architecture.
- **Audit every dynamic value.** Search for `serde_json`, imported and aliased `Value`, `json!`, raw payloads and inferred types. Trace each value from its producer through fields, collections, parameters, return types, fixtures and assertions. Look for `.get("field")`, `.pointer(...)`, indexing and `as_*` chains. A known response path such as `data.repository.nameWithOwner` calls for nested derived structs with field renaming. Decode directly with the HTTP client's typed response API. Put repository identity validation on the typed result. Distinguish absent, null and invalid fields where behavior depends on them.
- **Verify the migration.** Inspect the remaining dynamic uses individually and report each boundary and why it needs an open shape. A file named transport, storage or adapter can still decode known schemas. Avoid replacing `Value` with a type alias, an untyped map, a custom JSON builder, or a serialize-then-deserialize conversion. A zero macro count alone proves little.
- **Tool schemas.** Derive a known tool's schema from the request struct that the handler consumes. Keep field constraints, defaults, and descriptions on that type. Avoid a second hand-written field list or a builder that recreates the JSON tree. A generic loader for third-party tools genuinely consumes arbitrary schemas. Its implementation and behavior tests may use dynamic values for that input. Keep the surrounding tool identity, registration, and dispatch typed.
- **Optional results:** Use `Option<T>` for presence or absence, and `Result<Option<T>, E>` for a fallible lookup or parse. Use `Ok(None)` when no declaration was found and `Err` when a declaration was rejected, including when the caller can report the rejection as a warning. Do not invent a `Missing` / `Parsed(T)` / `Rejected(E)` enum or nest another `Result` to represent the same cases.
- **Keep error enums small.** When adding a typed cause, check its inline size. For `clippy::result_large_err`, [box the large payload at its owning variant](references/errors.md#large-error-variants) and preserve the concrete cause and `?` conversions.
- **Exhaustive matching and conversions:** Match crate-owned enums without `_`, and destructure structs completely instead of using `..Default::default()`.
- **Ownership and lifetimes:** Consume `self` to enforce call order, tie acquire/release pairs to `Drop` guards, prefer generics or associated types over `dyn Trait` downcasting, and reserve `expect` for invariants types cannot express.
- **Protect mutable state:** Keep mutable fields and interior mutability (`RefMut`, lock guards) private, expose `&[T]`, `&str`, or iterators for reads, combine check-then-act, and finish every fallible step before mutating `self`. Never add `Deref<Target = str>`, `PartialEq<&str>`, or `AsRef<str>` escape hatches on typed values.
- **Match the existing stack:** Use Serde if any serialized type uses it and `thiserror` if any error type uses it, otherwise default to Facet. Ask the user before adding a parallel stack. Serialize only durable domain facts or explicit transport values (never locks, handles, caches, or callbacks), keep wire and persisted shapes stable across refactors, and validate complete replacements before publishing.
- **Flat flow and single-owner async:** Return early, drop `else` after a return, and skip single-line forwarding or error-wrapping helpers. Centralize async mutations behind one owner (see [synchronization.md](references/synchronization.md) before adding locks, atomics, or channels).
- **Async coordination:** Prefer primitives from the standard library or existing dependencies over custom wrappers.
- **Separate iteration flows:** When a loop advances distinct sequences, give each sequence its own iterator or next-item helper. For example, let a batch helper advance through files and prefetch windows, and let its caller decode batches and advance the row offset and limit. Use `Iterator` for synchronous traversal and an async next-item helper when advancing requires `.await`. Keep stop checks at the boundary where work resumes after waiting.

## Naming

- **Imports:** Use the shortest unambiguous name. Import and use `Result` directly if only one `Result` type is needed and the name is unambiguous. If both formatting and I/O results are needed, import `std::{fmt, io}` and use `fmt::Result` and `io::Result`. Add more path segments only when needed to avoid collisions or shadowing, rather than renaming imports with `use ... as ...`.
- **Methods:** Use `noun_verb` (`source_get`, `source_remove`), omitting the noun when the receiver makes the target clear (`get`, `get_mut`). Put context parameters first after the receiver.
- **Types and fields:** Name fields by contents (`sources`, `assets`, never `data`), name monotonic counts `<domain>_count`, and skip single-caller `with_*` constructors or `Typed` prefixes.

## Crate Research

- Research new crates and their APIs through the `docs` MCP server (`docs-mcp`) before falling back to GitHub source.

## Code Comments

- **Doc comments (`///`):** Document every function and every non-function item visible outside its module using the `technical-writing` API profile. Open function and method docs with `Get`, `Create`, or an imperative verb (never `Return`/`Returns`), and place doc comments above all attributes (`#[derive]`, `#[serde]`, `#[facet]`, `#[cfg]`, attribute macros).
- **Safety and inline comments (`//`):** Place `// SAFETY:` directly above unsafe operations. Outside phase labels, add `//` comments only when correctness depends on non-obvious context (domain rules, lock or atomic ordering, platform quirks, non-obvious optimizations), directly above the statement, naming the invariant and failure prevented.
- **Phase labels:** Keep each function focused on one responsibility. When distinct steps stay inline, put a short imperative comment above each step that names its purpose, regardless of function length. Let named calls label steps they already explain.

```rust
// Flush before releasing the lock, or workers read the stale buffer.
writer.flush()?;
drop(guard);
```

## References

| Reference | Read before |
| --- | --- |
| [invariants.md](references/invariants.md) | Designing public mutation methods, scoped edits, `Drop` guards, borrowing transactions, or interior mutability |
| [modules.md](references/modules.md) | Adding, moving, or reordering declarations, splitting or promoting modules, placing test helpers or `#[path]`, or changing re-exports |
| [errors.md](references/errors.md) | Defining error types, derives, source preservation, or error conversions |
| [documentation.md](references/documentation.md) | Writing rustdoc contracts, safety comments, or Facet error messages |
| [synchronization.md](references/synchronization.md) | Adding or restructuring locks, atomics, channels, completion queues, cancellation, or shared mutable state |
| [dynamic-libraries.md](references/dynamic-libraries.md) | Changing Rust dylibs, FFI, native loading, host/plugin contracts, or hot-reload unload order |
| [testing.md](references/testing.md) | Adding, moving, or removing tests, or bounding test runtime |
| [performance.md](references/performance.md) | Setting up Criterion/Samply benchmarks, reading profiles without a GUI, or measuring optimizations |

## Verification

- **Nextest only:** Run tests with `cargo nextest run`, never `cargo test`. If `cargo nextest` is missing, report that instead of installing it or falling back.
- **No broad autofix:** Never run `cargo clippy --fix` or `cargo fix`.
- **Match dev flags:** Pass `cargo check`, `cargo clippy`, `cargo nextest run`, and `cargo build` the project's exact development flags so the build cache stays valid. Do not add `--all-targets`, `--tests`, `--all-features`, `--release`, or a custom `--target-dir` unless requested.
- **Narrowest scope:** Run the smallest relevant test selection (`cargo nextest run -p <package> <filter>`, or `-E 'test(...)'` when substrings are too broad), batching related tests in one command.
