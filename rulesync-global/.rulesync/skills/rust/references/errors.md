# Errors

Avoid `anyhow` because it hides error classification from callers. When callers need to distinguish failures, expose concrete error variants they can match exhaustively without downcasting or parsing messages.

Match the library's existing error stack (`thiserror` if any existing error uses it, otherwise `Facet`). Facet serialization does not override existing `thiserror` errors.

## Stack shapes

In `thiserror`, messages live in `#[error(...)]` and `#[source]` marks the cause:

```rust
#[derive(Debug, thiserror::Error)]
pub enum ManifestError {
  #[error("failed to read manifest {path}")]
  Read {
    path: String,
    #[source]
    source: std::io::Error,
  },
  #[error("manifest {path} is missing field {field}")]
  MissingField { path: String, field: String },
}
```

In `Facet`, variant doc comments are the runtime `Display` messages, non-`Facet` causes take `#[facet(opaque)]`, and `facet-error` requires `#[repr(u8)]`:

```rust
#[derive(Debug, Facet)]
#[facet(derive(Error))]
#[repr(u8)]
pub enum ManifestError {
  /// failed to read manifest {path}
  Read {
    path: String,
    #[facet(opaque)]
    source: std::io::Error,
  },
  /// manifest {path} is missing field {field}
  MissingField { path: String, field: String },
}
```

## Large error variants

An enum needs space for its largest inline payload. One large cause can trigger `clippy::result_large_err` at every function and closure returning the shared error. Follow Clippy's note to the variant definition. If the payload is another shared error enum, check which variant makes that type large first.

Keep small variants inline. Box the large field as `Box<ConcreteError>` so only that failure allocates. Keep the public `Result<T, E>` and the variants callers match. Avoid erasing the type, converting the cause to text, or suppressing the lint at each return site.

For example, when changing `Transaction(#[from] TransactionError)` to a boxed source, implement the conversion from the original type so callers can still use `?`.

```rust
#[derive(Debug, thiserror::Error)]
pub enum StoreError {
  #[error("transaction failed")]
  Transaction(#[source] Box<TransactionError>),
  #[error("store is closed")]
  Closed,
}

impl From<TransactionError> for StoreError {
  fn from(error: TransactionError) -> Self {
    Self::Transaction(Box::new(error))
  }
}
```

Rerun Clippy for the affected crates. Another variant may now be the largest. Verify that callers can still match the failure and inspect the original cause through the typed field or `Error::source()`.

## Sources and boundaries

- Define errors at the boundary that owns recovery context (paths, IDs, operation names) and avoid wrapper variants that merely rename another error. Convert once at domain boundaries.
- In `Facet`, `#[facet(opaque)]` only controls reflection, not `Error::source()`. Check the installed crate's docs via `docs-mcp`, write `From` impls manually where needed, and test that callers observe preserved causes.
