# Preselect concrete models and thinking levels in Forge

## Use case

When I start a session, I want to see which model and thinking level Forge will request before I send the first prompt. Today, Forge can show or save `Default` instead of either value. Reopening the settings then tells me that I accepted a default, but not what I selected.

## Requested interface

Show the concrete selection in the model picker, settings, and session status. Use a default to preselect a value, not as a separate choice I can leave selected.

**Proposed UI syntax:** `Model: Atlas 2 | Thinking: medium`. If the catalog lists `auto`, `Atlas 2`, and `Atlas 1` in that order, names no concrete default model, and advertises `medium` as the default for Atlas 2, this is what I should see on first use.

## Expected behavior

- Honor an explicit selection. If none is specified, reuse a saved concrete choice that is still available. Otherwise, select the provider’s named default if it identifies a concrete choice, or the first concrete choice in catalog order if it does not.
- Save and request the values Forge shows. Reopening a session after the provider reorders its catalog must not change a still-available selection. If a command or existing preference says `default`, resolve it rather than retaining the placeholder.
- Skip routing choices such as `auto` when looking for a concrete model. If the provider offers no concrete model, say so rather than displaying a guessed model name. If the model offers no configurable thinking levels, omit that control.
- Apply this behavior across providers wherever Forge selects a model or thinking level. This request concerns the values Forge selects and requests, not how a provider routes requests internally or how unrelated Forge settings handle defaults.
