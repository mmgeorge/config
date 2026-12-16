# Camel-case-aware autocorrect in Forge

## Use case

When writing a Forge prompt or commit message, developers often refer to identifiers like `testWriter` without wrapping them in backticks. Forge's autocorrect treats the whole identifier as a single word. That makes it harder to distinguish an intentional identifier from a typo in one of its parts: the correct name should stay intact, but an obvious typo should still be fixable.

## Requested interface

Use the existing typing workflow. Users finish a word with a space or another supported delimiter, without invoking a command or adding the identifier to a dictionary.

**Proposed syntax (keystroke notation):** In a Forge prompt, type `Check tesstWriter<Space>`. Forge changes the draft to `Check testWriter` followed by a space. `<Space>` denotes the space key, not literal text.

## Expected behavior

Forge leaves `testWriter` exactly as typed, including at the start of a sentence. When a correction is clear, Forge changes only the misspelled part and keeps the identifier joined and camel-cased. If the intended spelling is ambiguous, Forge leaves the identifier alone. Backspace as the next edit still rejects an automatic correction for that occurrence.

This behavior applies by default wherever Forge autocorrect is enabled for prose. It requires no new setting, respects the existing autocorrect off switch and dictionary exemptions, and does not change ordinary prose correction. Source code, Markdown inline and fenced code, and other text already excluded from autocorrect remain out of scope. The feature does not rename symbols or look them up in a project.