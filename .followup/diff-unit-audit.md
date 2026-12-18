# Forge unit diff audit

The focused tests expose 29 failures across 26 source pairs. The engine and display both fail for Rust iterator movement, TypeScript split extraction and TypeScript Unicode reflow. Four corrected TypeScript golden comparisons reproduce display failures already counted here. Counts describe assertions, not independent root causes.

## Evidence

Four readers recorded predictions from all 140 sources before receiving fresh captures. Their sessions inherited earlier discussion and some results, including the three calibration cases. This limits independence. The source pairs and production files stayed unchanged.

A dedicated Neovim session ran `:ForgeDiffBeforeAfter` from the [fixtures directory](../nvim/rust/forge/crates/forge-diff/tests/fixtures/) at 210 × 100. The loaded executable matched the debug build by SHA-256 (`103B7826` prefix). All 70 headings were expanded. The review used Full compact terminal cells and buffer text, plus a Semantic text pass. The first transcription included some neutral spaces inside highlighted fragments. A second read of strike and addition cells corrected that error. In particular, the space following the combining accent was neutral.

For each marked split check, Tab split one representative replacement twice. Recombining from either side restored the document length and revised line text. This check did not compare every style after recombination or exercise every replacement. An empty entry means no split claim.

The [engine tests](../nvim/rust/forge/crates/forge-diff/tests/languages/) passed 145 of 155. The [display tests](../nvim/rust/forge/crates/forge-diff-view/tests/comparison/) passed 173 of 192 in the first run. After correcting expected rows for four TypeScript examples, their four targeted comparisons failed at the display check and the fixture coverage check passed. The pinned Git ranges stayed unchanged. No production fix or full workspace run was part of this audit.

## Results by pair

Engine and Display identify failing focused assertions. Golden identifies an additional failed comparison. Open records an unresolved question or a check the API cannot express. Observed means the reviewed behavior agreed with the source prediction within the stated scope. It makes no claim about untested behavior. Line numbers are one-based.

| Source pair | Finding | Split | Evidence and remaining gap |
| --- | --- | --- | --- |
| [bash/nameref](../nvim/rust/forge/crates/forge-diff/tests/fixtures/bash/nameref/) | Engine | Both | Outer reference changes on 4 and 5 are precise. The engine lacks the required declaration-to-use link. |
| [c/copy_reader](../nvim/rust/forge/crates/forge-diff/tests/fixtures/c/copy_reader/) | Open |  | Original reader survives and the extra reader appears once. Copy provenance has no dedicated relationship. |
| [common_lisp/specializers](../nvim/rust/forge/crates/forge-diff/tests/fixtures/common_lisp/specializers/) | Display |  | Student 3–4 → 6–7 appears deleted and reintroduced. Guest 6–7 → 3–4 survives. Require both identities once. |
| [cpp/span_overload](../nvim/rust/forge/crates/forge-diff/tests/fixtures/cpp/span_overload/) | Engine | Both | Span overload 8 and batch call 15 change correctly. The engine does not link them. Scalar uses stay neutral. |
| [csharp/obsolete_method](../nvim/rust/forge/crates/forge-diff/tests/fixtures/csharp/obsolete_method/) | Display |  | Legacy retains its attribute and comment. Email and Radio 5–6 → 9–10 appear twice. |
| [css/fallback_order](../nvim/rust/forge/crates/forge-diff/tests/fixtures/css/fallback_order/) | Display |  | Both colors survive and invert precedence. Firebrick 2 → 3 appears as an unrelated deletion and addition. |
| [cue/shadow_rate](../nvim/rust/forge/crates/forge-diff/tests/fixtures/cue/shadow_rate/) | Display |  | Root delay 2 → relay.delay 4 loses correspondence. The reference changes from root rate 60 to nested rate 15. A row link alone cannot establish binding. |
| [dart/stock_guard](../nvim/rust/forge/crates/forge-diff/tests/fixtures/dart/stock_guard/) | Observed | Both | Only the equality sign at 2 changes. The existing greater-than token stays neutral. |
| [glsl/mask_binding](../nvim/rust/forge/crates/forge-diff/tests/fixtures/glsl/mask_binding/) | Observed | Both | Mask slot 1 → 3 on 4. Map slot stays neutral. |
| [go/receiver_rename](../nvim/rust/forge/crates/forge-diff/tests/fixtures/go/receiver_rename/) | Engine | Both | Desk declaration 6 and call 10 change precisely. Missing receiver-specific link. Book stays neutral. |
| [hlsl/register_space](../nvim/rust/forge/crates/forge-diff/tests/fixtures/hlsl/register_space/) | Observed | Both | Register space changes as one token on 1. The t3 slot survives. Digit-only styling remains an alternative. |
| [html/duplicate_rows](../nvim/rust/forge/crates/forge-diff/tests/fixtures/html/duplicate_rows/) | Observed |  | One duplicate row disappears with no invented move. Either identical survivor is defensible. |
| [java/override_move](../nvim/rust/forge/crates/forge-diff/tests/fixtures/java/override_move/) | Display |  | Override stays together. Both helper methods 2–3 → 8–9 are duplicated as deletions and additions. |
| [javascript/captured_scope](../nvim/rust/forge/crates/forge-diff/tests/fixtures/javascript/captured_scope/) | Display |  | Callback 2 → 4 changes capture to the parameter. The display loses the transfer. Binding change still needs its own evidence. |
| [javascript/shadowed_callback](../nvim/rust/forge/crates/forge-diff/tests/fixtures/javascript/shadowed_callback/) | Engine | Both | Both outer occurrences change. The inner parameter stays untouched. Missing rename link. |
| [json/adjacent_fields](../nvim/rust/forge/crates/forge-diff/tests/fixtures/json/adjacent_fields/) | Observed | Both | Only the two northern values change. Both edits now have independent selection checks. |
| [json/final_newline](../nvim/rust/forge/crates/forge-diff/tests/fixtures/json/final_newline/) | Observed |  | Only the final LF disappears. The EOF cue preserves the closing brace. Exact byte removal passes. |
| [json/probe_ids](../nvim/rust/forge/crates/forge-diff/tests/fixtures/json/probe_ids/) | Observed | Both | Harbour depth alone changes on 3. Bay and both IDs survive. |
| [jsx/keyed_cards](../nvim/rust/forge/crates/forge-diff/tests/fixtures/jsx/keyed_cards/) | Display |  | Vault 6 → 4 appears twice. Keep East and West in relative order. |
| [kotlin/lambda_shadow](../nvim/rust/forge/crates/forge-diff/tests/fixtures/kotlin/lambda_shadow/) | Engine | Both | The two outer references change. Lambda-local rate survives. Missing rename link. |
| [lua/live_ticker](../nvim/rust/forge/crates/forge-diff/tests/fixtures/lua/live_ticker/) | Observed | Both | Complete accented glyph changes at 1. No adjacent emoji or blank highlighted. |
| [lua/shadowed_upvalue](../nvim/rust/forge/crates/forge-diff/tests/fixtures/lua/shadowed_upvalue/) | Engine | Both | Outer gain and both uses on 9 change separately. Table key and shadow stay neutral. Missing rename link. |
| [markdown/fenced_heading](../nvim/rust/forge/crates/forge-diff/tests/fixtures/markdown/fenced_heading/) | Observed | Both | Only the fenced text changes on 4. Real heading stays neutral. |
| [markdown/literal_tables](../nvim/rust/forge/crates/forge-diff/tests/fixtures/markdown/literal_tables/) | Observed |  | Append 62–81 only. Long lines wrap in the terminal. |
| [nushell/pipeline_wrap](../nvim/rust/forge/crates/forge-diff/tests/fixtures/nushell/pipeline_wrap/) | Display |  | All stages survive 2 → 2–5. The display deletes and adds the whole pipeline. |
| [powershell/shifted_filter](../nvim/rust/forge/crates/forge-diff/tests/fixtures/powershell/shifted_filter/) | Observed |  | New filter inserted at the beginning. The original shifts intact. |
| [python/combining_title](../nvim/rust/forge/crates/forge-diff/tests/fixtures/python/combining_title/) | Observed | Both | Complete composed and decomposed graphemes differ on 2. The following space stays neutral. |
| [python/loop_else](../nvim/rust/forge/crates/forge-diff/tests/fixtures/python/loop_else/) | Open | Both | Four spaces disappear on 5 and 6. The else moves from condition to loop. Semantic ownership remains unverified. |
| [r/quadratic_term](../nvim/rust/forge/crates/forge-diff/tests/fixtures/r/quadratic_term/) | Observed | Both | Quadratic term inserted on 2 without striking the linear predictor. |
| [rust/ambiguous_helpers](../nvim/rust/forge/crates/forge-diff/tests/fixtures/rust/ambiguous_helpers/) | Display |  | Two identical helper candidates remain ambiguous. The return 3 → 2 loses its unchanged suffix in a whole-row replacement. |
| [rust/builder_state](../nvim/rust/forge/crates/forge-diff/tests/fixtures/rust/builder_state/) | Open | Both | Type-state transition and finish changes visible. Both callers already supply an address. The pair cannot test a newly required caller edit. |
| [rust/function_rename](../nvim/rust/forge/crates/forge-diff/tests/fixtures/rust/function_rename/) | Open | Both | Declaration and use link in the engine. Default settings suppress call emphasis. Avoid interpreting that as a failed rename. |
| [rust/iterator_move](../nvim/rust/forge/crates/forge-diff/tests/fixtures/rust/iterator_move/) | Engine, Display |  | Documented method 11–16 → 21–26 and callers 30 and 34 appear removed and added. The retained body lacks the required counterpart. |
| [rust/macro_separator](../nvim/rust/forge/crates/forge-diff/tests/fixtures/rust/macro_separator/) | Observed | Both | Only matcher and invocation separators change. Fragment colons remain untouched. |
| [rust/serde_alias](../nvim/rust/forge/crates/forge-diff/tests/fixtures/rust/serde_alias/) | Observed | Both | New input alias on 5. Existing borrow and serialization name survive. |
| [rust/trace_reader](../nvim/rust/forge/crates/forge-diff/tests/fixtures/rust/trace_reader/) | Observed |  | Tracing attaches immediately above read. Neighboring writer stays neutral. |
| [rust/trait_default](../nvim/rust/forge/crates/forge-diff/tests/fixtures/rust/trait_default/) | Observed |  | Signature becomes required. Body 5–6 → 15–16 transfers to Single and the bidirectional check passes. |
| [slang/associated_type](../nvim/rust/forge/crates/forge-diff/tests/fixtures/slang/associated_type/) | Open | Both | Four occurrences change. Semantic conformance linkage remains unverified. |
| [sql/partition_key](../nvim/rust/forge/crates/forge-diff/tests/fixtures/sql/partition_key/) | Observed | Both | Only the station key and separator appear. Ordering and casts survive. |
| [swift/argument_label](../nvim/rust/forge/crates/forge-diff/tests/fixtures/swift/argument_label/) | Open | Both | External label remains. Both internal references on 2 change separately. Binding identity remains unverified. |
| [text/changed_value](../nvim/rust/forge/crates/forge-diff/tests/fixtures/text/changed_value/) | Observed | Both | Only blue → green on 2. |
| [toml/calibration](../nvim/rust/forge/crates/forge-diff/tests/fixtures/toml/calibration/) | Display |  | HBR 7–8 → 4–5 appears twice. Calibration 3–5 → 6–8 survives but changes station. |
| [tsx/badge](../nvim/rust/forge/crates/forge-diff/tests/fixtures/tsx/badge/) | Display | Both | The conditional on 4 survives at 8. It is struck and added again inside Badge. |
| [typescript/competing_bindings](../nvim/rust/forge/crates/forge-diff/tests/fixtures/typescript/competing_bindings/) | Observed | Both | Fingerprint and settlement edits are distinct. Replay block remains intact. |
| [typescript/distant_push](../nvim/rust/forge/crates/forge-diff/tests/fixtures/typescript/distant_push/) | Observed | Both | Guard and push align to 36 and 60. Inserted departures stays local to the call. |
| [typescript/duplicate_departures](../nvim/rust/forge/crates/forge-diff/tests/fixtures/typescript/duplicate_departures/) | Open | Both | Scoped SKU matches survive. Two same-date destinations compete. Keep ambiguous departures unpaired without stronger evidence. |
| [typescript/duplicate_keys](../nvim/rust/forge/crates/forge-diff/tests/fixtures/typescript/duplicate_keys/) | Observed | Both | Both SKU inversions stay scoped to their arrays. Only the values change. |
| [typescript/entry_reorder](../nvim/rust/forge/crates/forge-diff/tests/fixtures/typescript/entry_reorder/) | Open |  | Map values follow distinct original columns. New layout obscures the inversion. Explicit reorder cues remain open. |
| [typescript/field_owners](../nvim/rust/forge/crates/forge-diff/tests/fixtures/typescript/field_owners/) | Open |  | Five fields inserted under the expected owners. Direct semantic parent assertions remain open. |
| [typescript/hoisted_weight](../nvim/rust/forge/crates/forge-diff/tests/fixtures/typescript/hoisted_weight/) | Observed | Both | Weight 103 → 91 and ranking order are visible. Packing reflow retains its expression. |
| [typescript/loop_alignment](../nvim/rust/forge/crates/forge-diff/tests/fixtures/typescript/loop_alignment/) | Display, Golden | Both | Subtotal, discount and weight expressions survive in new bindings at 56, 71 and 76. The display charges them again. |
| [typescript/paged_moves](../nvim/rust/forge/crates/forge-diff/tests/fixtures/typescript/paged_moves/) | Display, Golden | Both | LedgerDay closes at 50. The current display assigns old 43 to WarehouseActivity at 57. |
| [typescript/partial_parse](../nvim/rust/forge/crates/forge-diff/tests/fixtures/typescript/partial_parse/) | Open | Both | The two original emit calls are indistinguishable. Both sources appear complete. Recovery from invalid syntax remains untested. |
| [typescript/public_alias](../nvim/rust/forge/crates/forge-diff/tests/fixtures/typescript/public_alias/) | Engine | Both | The public key stays intact. The local rename lacks a link from the shorthand to its explicit value. |
| [typescript/reducer_extraction](../nvim/rust/forge/crates/forge-diff/tests/fixtures/typescript/reducer_extraction/) | Display, Golden | Both | Publication moves before hold consumption. The call from 175 reappears at 180 and is struck at 184. Date expression transfer remains open. |
| [typescript/shadowed_rename](../nvim/rust/forge/crates/forge-diff/tests/fixtures/typescript/shadowed_rename/) | Open | Both | Default reference hiding suppresses call emphasis. Explicitly showing references passes with the shadow unchanged. |
| [typescript/split_handoff](../nvim/rust/forge/crates/forge-diff/tests/fixtures/typescript/split_handoff/) | Engine, Display | Both | Neither helper receives the required unique extraction covering the original statements 4–7. |
| [typescript/statement_move](../nvim/rust/forge/crates/forge-diff/tests/fixtures/typescript/statement_move/) | Observed | Both | Fee 2 → 5 stays intact. Only the total argument changes. |
| [typescript/swapped_charges](../nvim/rust/forge/crates/forge-diff/tests/fixtures/typescript/swapped_charges/) | Display, Golden | Both | Chilled and oversize align. The return treats priority as removed and reinserted. Only islandTransfer is new. |
| [typescript/tax_rate](../nvim/rust/forge/crates/forge-diff/tests/fixtures/typescript/tax_rate/) | Observed | Both | Only the multiplier changes at 2. |
| [typescript/token_edits](../nvim/rust/forge/crates/forge-diff/tests/fixtures/typescript/token_edits/) | Open | Both | Display replaces complete identifiers while the engine identifies the prefix. Granularity needs a policy decision. |
| [typescript/unchanged_method](../nvim/rust/forge/crates/forge-diff/tests/fixtures/typescript/unchanged_method/) | Open | Both | Full hides the intact method move by design. Semantic shows 76–88 → 51–63. Visibility policy remains open. |
| [typescript/unicode_reflow](../nvim/rust/forge/crates/forge-diff/tests/fixtures/typescript/unicode_reflow/) | Engine, Display | Both | The entire café property is struck and added. Only the values and layout change. |
| [typescript/unicode_zones](../nvim/rust/forge/crates/forge-diff/tests/fixtures/typescript/unicode_zones/) | Open | Both | Lane identities and Unicode suffixes survive. The await expression at 125 → 128 is obscured by the larger edit. |
| [typescript/unrelated_campaigns](../nvim/rust/forge/crates/forge-diff/tests/fixtures/typescript/unrelated_campaigns/) | Observed | Both | Distinct campaigns remain separate. RIDGE5 survives. |
| [typescript/wrapped_fee](../nvim/rust/forge/crates/forge-diff/tests/fixtures/typescript/wrapped_fee/) | Open | Both | The fallback rate survives wrapping. The age calculation survives at 49 but still appears removed at 50. |
| [vue/filter_ref](../nvim/rust/forge/crates/forge-diff/tests/fixtures/vue/filter_ref/) | Open | Both | Three edits preserve the literal placeholder. Script-to-template identity remains unverified. |
| [wgsl/output_order](../nvim/rust/forge/crates/forge-diff/tests/fixtures/wgsl/output_order/) | Display |  | Confidence 4 → 2 appears as an addition and deletion. Keep all location annotations attached. |
| [yaml/reparent](../nvim/rust/forge/crates/forge-diff/tests/fixtures/yaml/reparent/) | Open | Both | Two spaces change retry ownership on 3. The exact added span passes. Parent identity remains unverified. |
| [zsh/empty_columns](../nvim/rust/forge/crates/forge-diff/tests/fixtures/zsh/empty_columns/) | Observed | Both | Only the expansion flag changes. The fourth subscript stays intact. |
