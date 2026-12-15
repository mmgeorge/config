# Scope built-in Rust lint and format checks

## Use case

Imagine a note-taking app with a library (`notes-core`), a binary (`notes-cli`), and a vendored workspace member (`vendor-parser`). A developer wants one saved Clippy check for the app's library and binary, without linting tests or the parser. A workspace-wide selection includes the parser, while separate package checks take two runs. During edits, the developer also wants to format one Rust file without changing unrelated files.

## Requested interface

Proposed saved-check configuration. The new field names are illustrative:

```json
[
  {
    "name": "notes-lint",
    "builtin": "rust-clippy",
    "cargo": {
      "workspace": true,
      "exclude": ["vendor-parser"],
      "targets": ["lib", "bins"]
    }
  },
  {
    "name": "notes-format",
    "builtin": "rust-format",
    "cargo": {
      "packages": ["notes-core", "notes-cli"]
    }
  }
]
```

The formatter would expose `check` and `fix` with both `all` and `file` selectors. For example, `notes-format` with `fix` and `{"type":"file","path":"notes-core/src/lib.rs"}` formats just that file.

## Expected behavior

- **Lint:** The example selects library and binary targets only. It does not select tests, benchmarks, examples, or `vendor-parser`. Cargo can still build excluded packages as dependencies. Existing `rust-clippy` configurations keep their current behavior.
- **Format:** `all` stays within the configured packages. `file` rejects a path outside those packages and never expands to other files, including child modules. `check` reports formatting differences without writing files, and `fix` changes only the selected scope.
