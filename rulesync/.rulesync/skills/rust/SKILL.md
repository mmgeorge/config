---
name: rust
description: >-
  Design, implement, refactor, review, and test Rust code. Use for .rs files,
  Cargo.toml, type and invariant design, synchronization, Serde, Facet,
  thiserror, rustdoc, FFI, dynamic libraries, hot reload, and Criterion or
  Samply performance profiling.
---

# Rust

## Module layout

Apply these layout rules whenever adding, moving, or reordering Rust declarations:

- **Top-down item ordering:** After imports, order items as constants, type aliases, enums, struct clusters, free functions, then `#[cfg(test)]`, placing exported items (`pub`, `pub(crate)`, `pub(super)`) before private ones in each group.
- **Keep one inherent `impl` beside the type:** Group methods in the defining module (`pub`, restricted, then private, callers before helpers). Follow with trait implementations and supporting private types. When extracting a child module, move a distinct responsibility with its own type or functions. Never move part of the parent's inherent implementation into the child.
- **Check the whole module tree:** Before finishing a refactor, search for inherent `impl` blocks for each changed type, including generic forms. Consolidate split methods beside the type and remove visibility added only to reach them across modules.
- **Narrow visibility:** Keep fields private and visibility as narrow as real consumers need. Never widen visibility for tests.
- **Directory promotion and `#[path]`:** Start one owned concept in one file and promote to a directory only when distinct child responsibilities emerge (avoid `foo/foo.rs`, keep `mod.rs` to `mod` declarations and re-exports). Avoid `#[path]` except for mutually exclusive `#[cfg]` platform modules: put unit tests inline or in `foo/tests.rs`, integration helpers in `tests/support/mod.rs`, and shared fixtures behind `#[cfg(any(test, feature = "test-fixtures"))]`.

## Types, invariants, and serialization

- **Validate once:** Keep fields private and enforce invariants in fallible constructors or `TryFrom` (`#[serde(try_from = "...")]` or Facet's proxy). Use newtypes or standard types (`Duration`, `PathBuf`, `NonZero*`), `Option` over sentinels, and `From`/`TryFrom` over lossy `as` casts. Use a `wasm-bindgen` `u32` parameter directly without extra range checks unless the user requests validation.
- **Enums over strings:** Use exhaustive enums for closed cases, states, and boundary contracts instead of `String`, `bool` parameters, `serde_json::Value`, or co-dependent `Option`s. Box large variants on `clippy::large_enum_variant`, match crate-owned enums without `_`, and destructure structs completely instead of `..Default::default()`. Use `Unknown(raw)` when callers need unrecognized wire values.
- **Protect mutable state:** Return `&[T]`, `&str`, or iterators for reads rather than `&Vec<T>` or `&mut` collection references. Keep `RefMut` and lock guards private, combine check-then-act, and complete every `?` step before mutating `self`. Never add `Deref<Target = str>`, `PartialEq<&str>`, or `AsRef<str>` escape hatches on typed values. Use scoped validated drafts, `Drop` guards, or mutable borrowing transactions for multi-step mutations.
- **Ownership:** Consume `self` to enforce call order, tie acquire/release pairs to `Drop` guards, prefer generics or associated types over `dyn Trait` downcasting, and reserve `expect` for invariants types cannot express.
- **Borrow over clone:** Prefer `&T`, `&mut T`, `&str`, `&[T]`, or moving ownership over calling `.clone()` to silence the borrow checker. Cloning cheap handles (`Arc::clone`) or cloning at a real ownership boundary (such as crossing a task or channel) is fine, but avoid cloning nested structs or types owning heap collections (`Vec`, `HashMap`, `BTreeMap`, `String`) when narrowing borrow scopes, splitting fields, or passing references works instead.
- **Typed serialization:** Match the existing stack (`Serde` if used, otherwise `Facet`). Model fixed fields as structs, alternatives as enums, and maps only for runtime keys (use `BTreeMap<String, serde::de::IgnoredAny>` when only keys matter). Derive tool schemas from request structs, decode at ingress, pass typed values internally, and isolate `serde_json::Value` strictly to genuinely open schemas. Use the `protocols` skill for boundary audits.

## Errors, control flow, and concurrency

- **Concrete errors:** Avoid `anyhow` when callers distinguish failures. Match the existing stack (`thiserror` if used, otherwise `Facet` with `#[facet(derive(Error))]`, `#[repr(u8)]`, variant doc comments as `Display`, and `#[facet(opaque)]` for non-`Facet` causes). Define errors at the boundary owning recovery context. On `clippy::result_large_err`, box the large variant payload (`Box<ConcreteError>`) and implement `From` so `?` still works.
- **Optional results:** Use `Option<T>` for presence or absence and `Result<Option<T>, E>` for fallible lookups or parses (`Ok(None)` when absent, `Err` when rejected). Do not invent a `Missing`/`Parsed`/`Rejected` enum.
- **Flat flow and iteration:** Return early, drop `else` after a return, and skip single-line forwarding helpers. Give distinct iteration sequences their own `Iterator` or async next-item helper.
- **Concurrency baseline:** Prefer one command-owning async task over shared `Arc<Mutex<_>>`, drop lock guards before `.await`, I/O, or callbacks, and prefer standard or existing primitives. Read [synchronization.md](references/synchronization.md) before adding locks, atomics, channels, or cancellation.

## Naming

- **Imports:** Use the shortest unambiguous path (`std::{fmt, io}` -> `fmt::Result`, `io::Result`) rather than `use ... as ...` renames.
- **Methods and fields:** Use `noun_verb` (`source_get`), omitting the noun when the receiver makes the target clear (`get`). Put context parameters first after the receiver. Name fields by contents (`sources`, never `data`), name monotonic counts `<domain>_count`, and skip single-caller `with_*` constructors or `Typed` prefixes.

## Documentation, comments, and research

- **Doc comments (`///`):** Document every function and non-function item visible outside its module, placing `///` above all attributes (`#[derive]`, `#[serde]`, `#[facet]`, `#[cfg]`, attribute macros). Never copy prose onto re-exports or trivial trait impls.
- **Safety comments (`// SAFETY:`):** Place `// SAFETY:` directly above each unsafe operation stating the soundness preconditions (lifetimes, aliasing, initialization, ABI ownership).
- **Crate research:** Check crates and APIs through the `docs` MCP server (`docs-mcp`) before falling back to GitHub source.

## Testing and verification

- **Tests:** Follow the `testing` and `nextest` skills. Prefer integration tests in `tests/`, reserve unit tests for parsers, codecs, and algorithms, and never add `#[cfg(test)]` hooks to production types.
- **Commands:** Run tests with `cargo nextest run` (never `cargo test`), never run `cargo clippy --fix` or `cargo fix`, match the project's exact dev flags (no unrequested `--all-targets`, `--tests`, `--all-features`, `--release`, or custom `--target-dir`), and run the narrowest package and filter scope.

## References

Read these only when working in the matching area:

| Reference | Read before |
| --- | --- |
| [synchronization.md](references/synchronization.md) | Adding or restructuring locks, atomics, channels, completion queues, cancellation, or shared mutable state |
| [dynamic-libraries.md](references/dynamic-libraries.md) | Changing Rust dylibs, FFI, native loading, host/plugin contracts, or hot-reload unload order |
| [performance.md](references/performance.md) | Setting up Criterion/Samply benchmarks, reading profiles without a GUI, or measuring optimizations |
