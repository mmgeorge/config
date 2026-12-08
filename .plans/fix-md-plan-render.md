# Restore Markdown rendering in Forge PlanReview

## Fenced-code highlighting

The Rust Markdown migration (`6f8cc759`) removed PlanReview's Lua highlighting path. The shared Markdown renderer still returns fenced code with its display positions, but [`narrative_rows()`](../nvim/rust/forge/crates/forge-harness/src/plan/review_projection.rs#L654) projects the Markdown styling without applying language captures. The result is a styled code block with uncolored tokens.

Split the shared [`markdown_code_decorate()`](../nvim/rust/forge/crates/forge-harness/src/buffer/syntax.rs#L118) into syntax analysis and span application. Have [`analyze_plan_source()`](../nvim/rust/forge/crates/forge-harness/src/service.rs#L2828) analyze supported fences when opening or refreshing a review. Keep the results in memory, keyed by language and exact code text, so reflow can reuse them without parsing again. Apply the captures at the rendered byte offsets before splitting the result into plan blocks. Preserve authored row identities for comments and navigation, and keep plain code styling for unsupported languages or failed analysis. No persisted-state change or Lua highlighter is needed.

Add a regression case that opens a saved plan with a tagged code fence and checks for a language-specific token highlight, not just a code-block background. Verify that reflow retains the token highlight and its source anchor.

## Inline Mermaid diagrams

The cause of the reported source fallback is unconfirmed. PlanReview preserves Mermaid fences in the dedicated **Flows** section. The existing [flow test](../nvim/lua/forge/tests/integration/views/plan_review/plan_review.test.lua#L1262) stubs both the renderer and terminal, so it does not verify the live path.

Reproduce with an expanded flow and press `b` on its title to isolate the failing step:

- **The browser opens the PNG:** Forge found the fence and rendered it. Trace the [Kitty graphics probe](../nvim/lua/forge/render/terminal_image.lua#L16) and [inline placement](../nvim/lua/forge/views/plan_review/diagrams.lua#L162) in the affected terminal before changing either.
- **Nothing opens:** Check that the saved review projects a complete Mermaid fence under **Flows** and maps it to the selected flow.
- **Forge reports a renderer error:** Reproduce with the same Mermaid source and fix the reported rendering failure.

Keep the source visible when inline graphics are unavailable or rendering fails. Add coverage at the boundary that fails rather than replacing the renderer or changing terminal defaults without evidence.
