# Diff unit checklist

The core set covers 45 single-document comparisons across 34 language suites. The first 34 give each language a case. The remaining 11 exercise Rust APIs, Unicode, scope changes, extraction and exact file endings. The larger operation matrix is a source of ideas, not a quota.

## What a case proves

Each pair isolates one change with enough context to distinguish the affected object from a similar neighbor. The [fixture procedure](verification-by-area.md#source-comparison-fixtures) covers file layout, discovery and manual verification.

Round trips establish byte preservation. Hunk assertions check source edits. Relationship assertions check identity. Projected rows and terminal cells show whether the reader can see the change. These examples illustrate why matching deletions and additions alone can miss important behavior.

- **Common Lisp M28**. Match `fee` by specializer. Student with body `2` goes from lines 3–4 to 6–7. Guest with body `5` goes from 6–7 to 3–4. The generic stays at 1. Show both intact methods once in revised order with recoverable old and new positions. Either can be the move anchor. A deleted student method and an unrelated addition lose the correspondence. Blank separators carry no identity.
- **CSS M02**. Inside `.alert`, match `firebrick` from 2 to 3 and `oklch(52% 0.2 30)` from 3 to 2. Both declarations survive unchanged. Make the inversion visible because the last declaration wins when both values are supported. Reject positional value replacements, an unexplained deletion and addition, and a view that hides the reorder. No color text needs a strike.
- **CUE M34**. Match root `delay` at 2 to `relay.delay` at 4. The expression `rate * 2` survives, but `rate` now refers to the nested field at new 3 with value `15` instead of the root field at old 1 with value `60`. Show the owner change and preserve the expression. Evaluate binding evidence separately. A move alone cannot establish the changed reference, and the absence of a rename proves neither fact.

## Core cases

The final column describes the intended comparison. Check the named Rust test for the exact assertions. In particular, raw movement and unchanged neighbors alone do not prove ownership across scopes or binding changes. Rust trait and iterator moves, JavaScript captures, Vue script-to-template links, JSX and TSX movement, TypeScript split extraction and shell binding changes need separate semantic evidence.

| Suite | ID | Directory | Review question or expected result |
| --- | --- | --- | --- |
| bash | N01 | `nameref` | Follow the local reference and its append without renaming the caller’s array. |
| c | M13 | `copy_reader` | Keep the original reader and show the second as a copy. |
| common_lisp | M28 | `specializers` | Preserve both specializers through the swap. Either edit direction is valid. |
| cpp | N06 | `span_overload` | Rename the span overload and its call while preserving scalar ingestion. |
| csharp | M04 | `obsolete_method` | Keep the attribute and documentation attached to the moved member. |
| css | M02 | `fallback_order` | Expose the change in fallback precedence even though both colors survive. |
| cue | M34 | `shadow_rate` | Flag the change in what rate resolves to despite identical expression text. |
| dart | E06 | `stock_guard` | Show the changed boundary that now includes the last available unit. |
| glsl | N13 | `mask_binding` | Keep the map binding stable while changing the mask slot. |
| go | N03 | `receiver_rename` | Trace the renamed method through its receiver. Leave the other Open alone. |
| hlsl | E01 | `register_space` | Show the changed register space while keeping t3. |
| html | A02 | `duplicate_rows` | Avoid assigning a unique identity to the deleted duplicate table row. |
| java | M04 | `override_move` | Move the override annotation and comment with the method. |
| javascript | N10 | `shadowed_callback` | Preserve the parameter that shadows the renamed outer variable. |
| json | A02 | `probe_ids` | Use the station to disambiguate identical probe IDs. |
| jsx | M03 | `keyed_cards` | Track the moved keyed card and keep the other keys in order. |
| kotlin | N10 | `lambda_shadow` | Keep the explicit lambda parameter independent of the outer rename. |
| lua | N10 | `shadowed_upvalue` | Keep the parameter and table key unchanged when renaming the upvalue. |
| markdown | A01 | `fenced_heading` | Edit the heading inside the fence without touching the document outline. |
| nushell | F02 | `pipeline_wrap` | Preserve pipeline order through wrapping. No stages changed. |
| powershell | M21 | `shifted_filter` | Reject a false move when a preceding insertion shifts a filter. |
| python | F10 | `loop_else` | Show that indentation transfers the else clause from the condition to the loop. |
| r | E04 | `quadratic_term` | Preserve the linear trend when the quadratic term appears. |
| rust | A03 | `ambiguous_helpers` | Reject an arbitrary match between two equally plausible helpers. |
| slang | N04 | `associated_type` | Follow the associated type through the conformance and generic use. |
| sql | R22 | `partition_key` | Show the partition key addition without changing the ordering or casts. |
| swift | N01 | `argument_label` | Retain the external call label while renaming the internal parameter. |
| toml | M38 | `calibration` | Follow calibration ownership across repeated station tables. |
| tsx | R23 | `badge` | Track the conditional badge into its typed child component. |
| typescript | N08 | `public_alias` | Keep the exported property spelling when the local binding changes. |
| vue | N14 | `filter_ref` | Link the script binding, model and interpolation. Leave placeholder prose alone. |
| wgsl | M09 | `output_order` | Keep the shader location attached to its reordered field. |
| yaml | M23 | `reparent` | Detect a parent change from two spaces even at the same line number. |
| zsh | E04 | `empty_columns` | Keep the empty column visible and preserve the fourth subscript. |
| rust | N13 | `serde_alias` | Show the new Serde input alias. Leave serialization and borrowing intact. |
| rust | R14 | `builder_state` | Follow the builder state transition and the call that now needs an address. |
| rust | R20 | `macro_separator` | Highlight the macro separator in both the matcher and invocation. |
| rust | R19 | `trace_reader` | Attach the tracing attribute to the reader alone. |
| lua | A07 | `live_ticker` | Highlight a complete accented character even when one UTF-8 byte differs. |
| python | A08 | `combining_title` | Keep the composed versus combining accent change visible with exact byte boundaries. |
| rust | R15 | `trait_default` | Move a provided trait method into one implementation. Keep the required signature and the other implementation distinct. |
| rust | M12 | `iterator_move` | Move Board.visible, rename it and add a parameter. Track the comment, body and callers separately. |
| javascript | M34 | `captured_scope` | Move an unchanged callback into a scope that shadows its capture. Flag the changed binding. |
| typescript | M35 | `split_handoff` | Split handoff processing into two helpers. Match each original statement at most once. |
| json | E12 | `final_newline` | Remove just the final newline. Verify the exact forward and inverse bytes with no value changes. |

## Deferred work

The 50-case shortlist also includes four project comparisons (Rust N03, TSX M15, TypeScript A11 and Lua F08) and TSX M36, which needs competing destinations in different files. Defer these and project-wide Git selection checks to the integration phase. Review each unit pair in the standalone viewer now.
