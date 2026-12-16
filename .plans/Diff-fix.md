# Show literal diff signs in Harness response previews

The first fix is about visible text, not color. A reader should be able to tell which call was removed and which was added without expanding the response or relying on a color scheme:

```text
-     _proxy.updateFileProvider
+     this.reload
```

## What the evidence shows

The saved `diff` example and its `text` retry both contain the ASCII signs. In the reopened transcript, the folded retry shows the fence label and comparison title, then stops before the call tree. [Response previews show up to three display lines](../nvim/docs/forge/commands.md#L1368). The preview omits the entire signed rows, not just their first characters.

A separate two-line reproduction reached the Neovim buffer with both signs intact and no conceal mark on either one. That does not establish what the original expanded response looked like on screen. The lack of `diff` syntax highlighting is a separate issue and does not explain missing characters.

## Proposed behavior

For a folded response that presents a diff example, use the existing preview budget to show a removed row and an added row when both fit. Prefer the first of each in source order over the fence label, blank lines, or a comparison title. For an addition-only or removal-only example, show the available sign without inventing its counterpart. Keep the signs and indentation as authored. Apply the same rule to a `text` fence used for a signed example, but leave ordinary Markdown lists and unrelated code blocks alone.

Make the selection in the host's response preview, not by painting signs over the editor buffer. Expansion must still show the complete response in its original order, including the title and surrounding calls. Do not change the stored message, the preview size, or the Branch Diff view.

## Verification

Use `MockProvider` to replay the same example with a title, blank line, and call-tree context before the signed rows. First assert that the current folded preview omits those rows. After the fix, check the exact signed text in the folded preview, on expansion, and after reopening saved history. Repeat with `diff` and `text` fences and an ordinary Markdown list as a negative control.

Verify the two leading screen cells in an isolated Neovim transcript, not only the stored response or buffer text. If either character is missing on an expanded row that contains it, investigate conceal and overlays on that row separately. Red and green highlighting can follow once the signs themselves are visible.
