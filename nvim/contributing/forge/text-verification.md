# Text correction verification

Use the Rust suite to check which words the model changes. The [editor fixtures](editor-tests.md#run-a-fixture) check when Neovim applies a correction and how it handles typing while a request is pending.

## Accuracy

The bundled English profile preserves recognized words and configured vocabulary. The [correction suite](../../rust/forge/crates/forge-spelling/tests/correction.rs) pairs spelling errors with controls including mixed scripts, combining marks and identifiers. Run it from `nvim/rust/forge`.

```nu
cargo nextest run --cargo-profile dev --locked -p forge-spelling --test correction
```

## Latency

Measure from the typed word boundary to the applied edit and separately through Neovim redraw. Record cold initialization separately. Compare short prose with long sentences and fragmented paragraphs because context length affects latency. Redraw completion excludes physical display time.

The [Windows measurements](../../rust/forge/crates/forge-spelling/evaluation/windows-latency.json) document one paced run. The [evaluation notes](../../rust/forge/crates/forge-spelling/evaluation/README.md) distinguish the earlier contextual scorer from the current model. Neither provides a current cross-platform performance guarantee.

## Fixtures

Run the [text suite](../../lua/forge/tests/integration/text/text.test.lua) from the repository root. Its Harper cases use an in-process server.

```nu
nu .forge/checks/lua-tests.nu --suite text
nu .forge/checks/lua-tests.nu text::stale_reply
```

Use these cases to narrow a failure.

| Case | Behavior |
| --- | --- |
| `eligibility`, `comment_context` | Prose, comments and code boundaries |
| `stale_reply`, `async_lifecycle` | Continued typing, response ordering and host replacement |
| `harper_rules`, `harper_scopes` | Diagnostics, fixes and document coordinates |
| `camel_case_rejection_preserves_one_occurrence` | Rejecting a correction at one occurrence |
| `punctuation_preserves_typed_spacing` | Spacing around punctuation |

## Known limits

A recognized word can still be wrong in context, as in “loose the connection.” Automatic correction deliberately leaves such words alone. Suggestions for unknown spellings can still be wrong. When checking rejection, verify that Backspace preserves the original mapping's behavior and that disabling `text_correction.enabled` leaves existing text intact.
