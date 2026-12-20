---
name: typescript
description: >-
  Design, implement, refactor, review, and test TypeScript code. Use when
  working on .ts, .tsx, .mts, .cts, or tsconfig.json files, TypeScript type
  modeling and JSDoc, or TypeScript type-checking and test checks.
---

# TypeScript

## Required conventions

- **Parse at the boundary:** Avoid `any`. Accept external data as `unknown`, parse it in the receiving adapter, and keep `unknown`, `object`, and `Record<string, unknown>` out of internal contracts.
- **Validate once:** Enforce invariants in parsers or static factories with private constructors. If the contract requires callers to pass a finite number, skip `typeof` and `Number.isFinite` checks on the `number` parameter unless the user requests validation.
- **Unions over strings:** Prefer literal `type` discriminated unions.
- **Narrow, do not cast:** Avoid `instanceof`, `as`, and `!` (except `as const` and brand casts inside validating factories).
- **Flat flow and single-owner async:** Return early, drop `else` after a return, skip single-line wrapper helpers, and centralize complex async mutations behind one owner.

## Naming

- **Methods:** Use `nounVerb` (`sourceGet`, `sourceRemove`), omitting the noun when the receiver makes the target clear (`get`). Put context parameters first.
- **Types and fields:** Name fields by contents (`sources`, `assets`, never `data`), name monotonic counts `<domain>Count`, and skip `I` or `Typed` prefixes.

## Annotations

- **Standalone functions:** Declare explicit return types on named functions, methods, and standalone arrow functions.
- **Contextual closures:** Omit parameter and return annotations on callbacks and typed object-literal methods, placing types on the receiving signature or interface instead.

```ts
// Standalone function: explicit return type.
function displayName(user: User): string {
  return user.nickname ?? user.name;
}

// Contextually typed callback and interface method: omit redundant annotations.
const match = sessions.find((session) => session.id === id);
const provider: ExtentProvider = {
  getFullExtent: async () => fullExtent,
};
```

## Code Comments

- **Doc comments (`/** */`):** Document every function and every exported type, interface, class, and constant, omitting `{type}` tags and placing `/** */` above all decorators.

## Testing

Follow the `testing` skill (10–25 lines per formatted test, smallest public boundary, real failure paths). Prefer integration or screenshot tests over unit tests (reserve unit tests for parsers, codecs, and algorithms) and avoid loops that generate tests dynamically.
