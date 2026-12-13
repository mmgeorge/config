# Testing

A test suite earns its cost by failing on real regressions and staying green otherwise. Write high-signal tests rather than chasing coverage percentages that pin incidental implementation details.

Aim for **10–25 lines per formatted test**, including setup and assertions. Above 25 lines, review whether the case proves a single behavior and starts close to the state that matters. Keep the action and expected result visible together. Split independent outcomes, remove incidental checks and move repeated setup into helpers named for the operation. A longer case is appropriate when splitting it would hide a causal sequence. Never compress formatting or hide the whole test inside a helper to hit the target.

Use typed fixtures and the public entity API for workflow tests. Keep raw database queries in tests of storage behavior. Prefer in-memory inputs when filesystem or process behavior is incidental.

## Integration and unit tests

- Prefer integration tests in `tests/` that drive the crate through its public interface, covering lifecycles, persistence, concurrent handoff, plugins, and host/library boundaries. A multi-crate test belongs in the crate whose contract it verifies.
- Use unit tests **only** for parsers, codecs, and algorithms. Keep unit tests inline in `#[cfg(test)] mod tests { ... }` (or in `foo/tests.rs` via `#[cfg(test)] mod tests;` when large).
- Mock external services and I/O boundaries so tests stay isolated and fast. Do not mock internal crate logic just to avoid testing real collaborators.

## Avoid test hooks

Never add `#[cfg(test)]` fields, methods, enum variants, or branches to production types. Reach timeouts and failure states through a paused Tokio clock or a boundary production already exposes (a trait object, constructor parameter, or fake peer). If none reaches a behavior, leave it untested or ask the user before adding a hook. Inline `#[cfg(test)]` modules and test-only fixture constructors that build ordinary production state are fine.

## Bound test runtime

Keep each test under one second when possible, using mocks rather than waiting on external services. Fix slow tests before adding exceptions. When a test genuinely crosses a slow boundary, add a named per-test nextest timeout override with a comment explaining why, rather than raising the default timeout. For nextest profiles, filtersets, retries, or setup scripts, use the `nextest` skill.
