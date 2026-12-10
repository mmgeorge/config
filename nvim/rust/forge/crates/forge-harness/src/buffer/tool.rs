use std::io::Write;
use std::ops::Range;
use std::path::Path;
use std::sync::{Arc, Mutex, OnceLock};

use anyhow::{Context, Result, ensure};
use serde::Serialize;

const INLINE_CHUNK_BYTES: usize = 16 * 1024;
pub(super) const INITIAL_INLINE_BYTES: usize = 64 * 1024;
const CHECK_LOG_LINES: usize = 100;

#[derive(Debug, Serialize)]
pub struct ToolOutputPreview<'a> {
    pub row: Vec<&'a str>,
    pub hidden_rows: usize,
    pub total_rows: usize,
}

#[derive(Debug, PartialEq, Eq, Serialize)]
pub struct ToolOutputBatch {
    pub call_id: super::identity::DisplayId,
    pub start_row: usize,
    pub row: Vec<String>,
    pub complete: bool,
    byte_limit: usize,
}

pub struct ToolOutputView {
    call_id: super::identity::DisplayId,
    check_log: bool,
    live_check_log: Option<crate::checks::LiveCheckOutput>,
    structured_rows: usize,
    saved: crate::turn::ToolOutputText,
    parsed: OnceLock<std::result::Result<ParsedOutput, String>>,
    /// Source heading fields and the tool-clock reading captured with them, so an inline
    /// activation renders the same elapsed time as the projection that produced it.
    heading: Option<(crate::turn::ToolCall, crate::turn::ToolInstant)>,
    owner: String,
    pub(super) group: String,
    /// How the call ended when it did not succeed, shown beneath its output when expanded.
    ///
    /// The line travels with the output view so a tool opened after it ended renders it too;
    /// opening a tool re-renders only this view, not the entry that projected it.
    outcome: Option<String>,
    /// The row marker state when Harness knows more than the provider reported, as when the
    /// tool deadline stopped a call the provider calls interrupted.
    heading_state: Option<crate::turn::ToolState>,
}

/// Owns the writable parsed text and row index for one output reader.
struct ParsedOutput {
    display: String,
    row: Vec<Range<usize>>,
    parser: strip_ansi_escapes::Writer<OutputCollector>,
    collected: Arc<Mutex<Vec<u8>>>,
    total_rows: usize,
}

impl ParsedOutput {
    fn new(saved: &crate::turn::ToolOutputText) -> Result<Self> {
        let collected = Arc::new(Mutex::new(Vec::new()));
        let mut output = Self {
            display: String::new(),
            row: Vec::new(),
            parser: strip_ansi_escapes::Writer::new(OutputCollector(collected.clone())),
            collected,
            total_rows: 0,
        };
        for chunk in saved.chunks() {
            output.append(chunk)?;
        }
        Ok(output)
    }

    fn append(&mut self, delta: &str) -> Result<()> {
        self.parser.write_all(delta.as_bytes())?;
        self.parser.flush()?;
        let normalized = String::from_utf8(std::mem::take(
            &mut *self
                .collected
                .lock()
                .map_err(|_| anyhow::anyhow!("tool output collector poisoned"))?,
        ))?;
        let display = &mut self.display;
        let row = &mut self.row;
        let mut start = display.len();
        if !display.ends_with('\n')
            && let Some(previous) = row.pop()
        {
            start = previous.start;
        }
        let offset = display.len();
        display.push_str(&normalized);
        for (relative, byte) in normalized.bytes().enumerate() {
            if byte == b'\n' {
                let end = offset + relative;
                row.push(start..end);
                if end > start {
                    self.total_rows = row.len();
                }
                start = end + 1;
            }
        }
        if start < display.len() {
            row.push(start..display.len());
            self.total_rows = row.len();
        }
        Ok(())
    }

    fn inline_bytes(&self) -> usize {
        self.total_rows
            .checked_sub(1)
            .map_or(0, |index| self.row[index].end)
    }
}

/// Owns the output reader for a standalone document.
/// Capturing an in-memory stream shares its sealed raw chunks. Parsing starts when
/// the document demands rows, and its parser never shares mutable live indexes.
pub struct ToolOutputSnapshot {
    source: Box<ToolOutputView>,
    loaded_rows: usize,
    expanded: bool,
}

struct OutputCollector(Arc<Mutex<Vec<u8>>>);

impl Write for OutputCollector {
    fn write(&mut self, bytes: &[u8]) -> std::io::Result<usize> {
        self.0
            .lock()
            .map_err(|_| std::io::Error::other("tool output collector poisoned"))?
            .extend_from_slice(bytes);
        Ok(bytes.len())
    }
    fn flush(&mut self) -> std::io::Result<()> {
        Ok(())
    }
}

impl ToolOutputView {
    /// Keep the live capture until output is requested.
    pub(super) fn check_log(
        call_id: super::identity::DisplayId,
        capture: crate::checks::LiveCheckOutput,
    ) -> Self {
        let mut source = Self::new(call_id, "");
        source.check_log = true;
        source.live_check_log = Some(capture);
        source
    }

    /// Identify check logs that use a fixed preview instead of paging.
    pub(super) fn is_check_log(&self) -> bool {
        self.check_log
    }

    /// Get the number of preview rows eligible for JSON highlighting.
    pub(super) fn structured_rows(&self) -> usize {
        self.structured_rows
    }

    /// Build the inline preview from the retained live output.
    pub(super) fn load_check_log(&mut self) {
        if !self.check_log {
            return;
        }
        let Some((format, raw, complete)) = self.live_check_log.as_ref().and_then(|capture| {
            capture.display(|format, bytes| {
                let complete = bytes.len() <= INITIAL_INLINE_BYTES;
                let mut bytes = &bytes[..bytes.len().min(INITIAL_INLINE_BYTES)];
                if !complete
                    && let Err(error) = std::str::from_utf8(bytes)
                    && error.error_len().is_none()
                {
                    bytes = &bytes[..error.valid_up_to()];
                }
                (
                    format,
                    String::from_utf8_lossy(bytes).into_owned(),
                    complete,
                )
            })
        }) else {
            self.saved = crate::turn::ToolOutputText::from(
                "Raw output is available only from the live run.",
            );
            self.parsed.take();
            return;
        };
        let (preview, structured) = Self::structured_preview(format, &raw, complete);
        self.structured_rows = if structured {
            preview.lines().count().min(CHECK_LOG_LINES)
        } else {
            0
        };
        self.parsed.take();
        self.saved = crate::turn::ToolOutputText::from(
            preview
                .split_inclusive('\n')
                .take(CHECK_LOG_LINES)
                .collect::<String>(),
        );
    }

    fn parsed(&self) -> Result<&ParsedOutput> {
        self.parsed
            .get_or_init(|| ParsedOutput::new(&self.saved).map_err(|error| format!("{error:#}")))
            .as_ref()
            .map_err(|error| anyhow::anyhow!(error.clone()))
    }

    pub fn snapshot(&self) -> ToolOutputSnapshot {
        ToolOutputSnapshot::new(Self::from_stream(self.call_id, self.saved.clone()))
    }

    /// Capture the current resident output for an explicitly opened document.
    pub(crate) fn complete_snapshot(&self) -> ToolOutputSnapshot {
        if let Some(full) = self.live_check_log.as_ref().and_then(|capture| {
            capture.display(|_, bytes| String::from_utf8_lossy(bytes).into_owned())
        }) {
            return ToolOutputSnapshot::new(Self::new(self.call_id, &full));
        }
        if self.check_log {
            return ToolOutputSnapshot::new(Self::new(
                self.call_id,
                "Raw output is available only from the live run.",
            ));
        }
        self.snapshot()
    }

    /// Retains source heading fields without copying the saved output or change tree.
    pub(super) fn heading(&mut self, call: &crate::turn::ToolCall, now: crate::turn::ToolInstant) {
        self.heading = Some((call.heading(), now));
    }

    /// Associates inline chunks with their containing projected entry.
    pub(super) fn own(&mut self, owner: &str) {
        self.owner = owner.to_owned();
    }

    /// Resolves the indexed entry owner for inline activation.
    pub(super) fn owner(&self) -> &str {
        &self.owner
    }

    /// Renders activation headings from source metadata rather than truncated native text.
    pub(super) fn header(&self) -> Option<(&crate::turn::ToolCall, crate::turn::ToolInstant)> {
        self.heading.as_ref().map(|(call, now)| (call, *now))
    }

    /// Record how the call ended and the marker state Harness assigns it.
    pub(super) fn conclude(
        &mut self,
        outcome: Option<String>,
        heading_state: Option<crate::turn::ToolState>,
    ) {
        self.outcome = outcome;
        self.heading_state = heading_state;
    }

    pub(super) fn outcome(&self) -> Option<&str> {
        self.outcome.as_deref()
    }

    pub(super) fn heading_state(&self) -> Option<crate::turn::ToolState> {
        self.heading_state
    }

    /// Keeps the parser and saved bytes while adopting newly projected heading ownership.
    pub(super) fn retain(&mut self, replacement: &Self) -> bool {
        if self.check_log != replacement.check_log
            || match (&self.live_check_log, &replacement.live_check_log) {
                (Some(capture), Some(next)) => !capture.same_capture(next),
                (None, None) => false,
                _ => true,
            }
        {
            return false;
        }
        if self.live_check_log.is_none() && self.saved != replacement.saved {
            return false;
        }
        self.heading = replacement.heading.clone();
        self.outcome.clone_from(&replacement.outcome);
        self.heading_state = replacement.heading_state;
        self.owner.clone_from(&replacement.owner);
        self.group.clone_from(&replacement.group);
        true
    }

    /// Counts independent inline chunks without walking retained output rows.
    pub(super) fn inline_chunks(&self) -> Result<usize> {
        if self.check_log {
            return Ok(1);
        }
        Ok(self
            .parsed()?
            .inline_bytes()
            .div_ceil(INLINE_CHUNK_BYTES)
            .max(1))
    }

    /// Limits formatted source chunks independently of the retained raw output.
    pub(super) fn inline_prefix_chunks(&self, byte_limit: usize) -> Result<usize> {
        Ok(self
            .inline_chunks()?
            .min(byte_limit.div_ceil(INLINE_CHUNK_BYTES).max(1)))
    }

    /// Returns the first chunk whose mutable tail can change after an append.
    pub(super) fn inline_tail(&self) -> Result<usize> {
        Ok(self.parsed()?.inline_bytes() / INLINE_CHUNK_BYTES)
    }

    /// Borrows at most one byte window with UTF-8 boundaries retained across appends.
    pub(super) fn inline_chunk(&self, index: usize) -> Result<Vec<&str>> {
        let parsed = self.parsed()?;
        if self.check_log {
            return Ok(parsed.display[..parsed.inline_bytes()]
                .split_terminator('\n')
                .collect());
        }
        let bytes = parsed.inline_bytes();
        let boundary = |offset: usize| {
            let mut offset = offset.min(bytes);
            while !parsed.display.is_char_boundary(offset) {
                offset += 1;
            }
            offset
        };
        let start = boundary(index * INLINE_CHUNK_BYTES);
        let end = boundary((index + 1) * INLINE_CHUNK_BYTES);
        Ok(parsed.display[start..end].split_terminator('\n').collect())
    }

    /// Retains raw output without parsing until a preview, expansion, or output view needs it.
    pub fn new(call_id: super::identity::DisplayId, saved: &str) -> Self {
        Self::from_stream(call_id, saved.into())
    }

    /// Adopt a view's immutable output prefix and its own writable tail.
    pub(super) fn from_stream(
        call_id: super::identity::DisplayId,
        saved: crate::turn::ToolOutputText,
    ) -> Self {
        Self {
            call_id,
            check_log: false,
            live_check_log: None,
            structured_rows: 0,
            saved,
            parsed: OnceLock::new(),
            heading: None,
            owner: String::new(),
            group: String::new(),
            outcome: None,
            heading_state: None,
        }
    }

    /// Format only declared JSON and leave invalid complete input visible as text.
    fn structured_preview(
        format: crate::checks::adapter::OutputFormat,
        text: &str,
        complete: bool,
    ) -> (std::borrow::Cow<'_, str>, bool) {
        use crate::checks::adapter::OutputFormat;
        use std::borrow::Cow;

        let pretty = |value: &str| {
            let value = serde_json::from_str::<serde_json::Value>(value).ok()?;
            serde_json::to_string_pretty(&value).ok()
        };
        match format {
            OutputFormat::Text => (Cow::Borrowed(text), false),
            OutputFormat::Json if complete => pretty(text)
                .map_or((Cow::Borrowed(text), false), |value| {
                    (Cow::Owned(value), true)
                }),
            OutputFormat::Json => (Cow::Borrowed(text), false),
            OutputFormat::Jsonl => {
                // A byte-limited prefix can end in the middle of a record.
                let end = if complete {
                    text.len()
                } else {
                    text.rfind('\n').map_or(0, |index| index + 1)
                };
                let mut display = String::new();
                let mut structured = false;
                for line in text[..end].split_inclusive('\n') {
                    if let Some(record) = pretty(line) {
                        structured = true;
                        display.push_str(&record);
                        if line.ends_with('\n') {
                            display.push('\n');
                        }
                    } else {
                        display.push_str(line);
                    }
                    if display.lines().count() >= CHECK_LOG_LINES {
                        break;
                    }
                }
                (Cow::Owned(display), structured)
            }
        }
    }

    /// Extend the parsed prefix only if it reaches these saved bytes.
    pub(super) fn apply_append(&mut self, offset: usize, delta: &str) -> Result<bool> {
        ensure!(
            offset == self.saved.len(),
            "tool output patch has a discontinuous byte offset"
        );
        self.append(delta)?;
        Ok(!delta.is_empty())
    }

    /// Discard the parsed prefix of an authoritative tool output replacement.
    pub(super) fn replace_committed(&mut self, output: &crate::turn::ToolOutputText) {
        self.parsed.take();
        self.saved.clone_from(output);
    }

    pub fn append(&mut self, delta: &str) -> Result<()> {
        let Some(parsed) = self.parsed.get_mut() else {
            self.saved.push_str(delta);
            return Ok(());
        };
        let parsed = parsed
            .as_mut()
            .map_err(|error| anyhow::anyhow!(error.clone()))?;
        parsed.append(delta)?;
        self.saved.push_str(delta);
        Ok(())
    }

    pub fn preview(&self, expanded: bool) -> Result<ToolOutputPreview<'_>> {
        let parsed = self.parsed()?;
        let visible = if expanded {
            parsed.total_rows
        } else {
            4.min(parsed.total_rows)
        };
        let start = parsed.total_rows - visible;
        Ok(ToolOutputPreview {
            row: parsed.row[start..parsed.total_rows]
                .iter()
                .map(|range| &parsed.display[range.clone()])
                .collect(),
            hidden_rows: parsed.total_rows.saturating_sub(visible),
            total_rows: parsed.total_rows,
        })
    }
}

impl ToolOutputSnapshot {
    fn new(source: ToolOutputView) -> Self {
        Self {
            source: Box::new(source),
            loaded_rows: 0,
            expanded: false,
        }
    }

    pub fn expand(&mut self) {
        self.expanded = true;
    }

    pub fn collapse(&mut self) {
        self.expanded = false;
    }

    /// Prepares the next bounded batch without advancing its native document cursor.
    pub fn next_batch(
        &self,
        row_limit: usize,
        byte_limit: usize,
    ) -> Result<Option<ToolOutputBatch>> {
        let row_limit = row_limit.clamp(1, 256);
        let byte_limit = byte_limit.clamp(128, 65536);
        if !self.expanded {
            return Ok(None);
        }
        let parsed = self.source.parsed()?;
        let total_rows = parsed.total_rows;
        if self.loaded_rows == total_rows {
            return Ok(None);
        }
        let mut row = Vec::new();
        let mut bytes = 0;
        for range in parsed.row[self.loaded_rows..total_rows]
            .iter()
            .take(row_limit)
        {
            let text = &parsed.display[range.clone()];
            if !row.is_empty() && bytes + text.len() + 1 > byte_limit {
                break;
            }
            bytes += text.len() + 1;
            row.push(text.to_owned());
        }
        Ok(Some(ToolOutputBatch {
            call_id: self.source.call_id,
            start_row: self.loaded_rows,
            complete: self.loaded_rows + row.len() == total_rows,
            byte_limit,
            row,
        }))
    }

    /// Advances only after the owning native document accepts this exact batch.
    pub fn accept_batch(&mut self, batch: &ToolOutputBatch) -> Result<()> {
        let expected = self.next_batch(batch.row.len(), batch.byte_limit)?;
        ensure!(
            expected.as_ref() == Some(batch),
            "tool batch differs from saved output or cursor"
        );
        self.loaded_rows += batch.row.len();
        Ok(())
    }

    pub fn export_saved_output(
        &self,
        trace: Arc<crate::trace::TraceStore>,
        session_id: &str,
    ) -> Result<OwnedToolExport> {
        OwnedToolExport::create(&self.source.saved, trace, session_id)
    }
}

/// Highlight JSON tokens in the structured portion of a bounded log preview.
pub(super) fn json_decorations(
    rows: &[String],
    start_row: usize,
    prefix_bytes: usize,
) -> Vec<forge_buffer::block::Decoration> {
    use forge_buffer::block::{Decoration, TextPosition, TextRange};

    let source = rows.join("\n");
    let mut parser = tree_sitter::Parser::new();
    if parser
        .set_language(&forge_diff::syntax::SyntaxLanguage::Json.grammar())
        .is_err()
    {
        return Vec::new();
    }
    let Some(tree) = parser.parse(&source, None) else {
        return Vec::new();
    };
    let mut decorations = Vec::new();
    let mut pending = vec![tree.root_node()];
    while let Some(node) = pending.pop() {
        let capture = match node.kind() {
            "string"
                if node
                    .parent()
                    .and_then(|pair| pair.child_by_field_name("key"))
                    == Some(node) =>
            {
                "@property.json"
            }
            "string" => "@string.json",
            "number" => "@number.json",
            "true" | "false" => "@boolean.json",
            "null" => "@constant.builtin.json",
            "{" | "}" | "[" | "]" => "@punctuation.bracket.json",
            ":" | "," => "@punctuation.delimiter.json",
            _ => {
                pending.extend(node.children(&mut node.walk()));
                continue;
            }
        };
        let position = |point: tree_sitter::Point| TextPosition {
            row: start_row + point.row,
            column: prefix_bytes + point.column,
        };
        decorations.push(Decoration {
            range: TextRange {
                start: position(node.start_position()),
                end: position(node.end_position()),
            },
            capture: capture.into(),
            priority: 110,
        });
    }
    decorations
}

pub struct OwnedToolExport {
    file: Option<tempfile::NamedTempFile>,
    trace: Arc<crate::trace::TraceStore>,
    session_id: String,
}

impl OwnedToolExport {
    pub fn create(
        saved: &crate::turn::ToolOutputText,
        trace: Arc<crate::trace::TraceStore>,
        session_id: &str,
    ) -> Result<Self> {
        let mut file = tempfile::Builder::new()
            .prefix("forge-tool-output-")
            .suffix(".txt")
            .tempfile()
            .context("create temporary tool output export")?;
        for chunk in saved.chunks() {
            file.write_all(chunk.as_bytes())?;
        }
        Ok(Self {
            file: Some(file),
            trace,
            session_id: session_id.into(),
        })
    }

    pub fn path(&self) -> Option<&Path> {
        self.file.as_ref().map(tempfile::NamedTempFile::path)
    }

    pub fn close(&mut self) -> Result<()> {
        if let Some(file) = self.file.take() {
            match file.close() {
                Ok(()) => {}
                Err(error) if error.kind() == std::io::ErrorKind::NotFound => {}
                Err(error) => return Err(error).context("remove temporary tool output export"),
            }
        }
        Ok(())
    }
}

impl Drop for OwnedToolExport {
    fn drop(&mut self) {
        if let Err(error) = self.close() {
            self.trace.record(
                &self.session_id,
                "tool.export_cleanup_failed",
                serde_json::json!({"error":format!("{error:#}")}),
            );
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// Keep text unchanged and format only complete, declared JSON input.
    #[test]
    fn structured_stdout_formats_only_declared_complete_values() {
        use crate::checks::adapter::OutputFormat;

        let json = r#"{"count":2}"#;
        let pretty = "{\n  \"count\": 2\n}";
        let structured_preview = |format, text: &str, complete| {
            let (preview, structured) = ToolOutputView::structured_preview(format, text, complete);
            (preview.into_owned(), structured)
        };
        assert_eq!(
            structured_preview(OutputFormat::Text, json, true),
            (json.into(), false)
        );
        assert_eq!(
            structured_preview(OutputFormat::Json, json, true),
            (pretty.into(), true)
        );
        assert_eq!(
            structured_preview(OutputFormat::Json, json, false),
            (json.into(), false)
        );
        assert_eq!(
            structured_preview(OutputFormat::Json, "not JSON", true),
            ("not JSON".into(), false)
        );
        let jsonl = format!("{json}\nnot JSON\n{json}");
        assert_eq!(
            structured_preview(OutputFormat::Jsonl, &jsonl, false),
            (format!("{pretty}\nnot JSON\n"), true),
        );
        assert_eq!(
            structured_preview(OutputFormat::Jsonl, &jsonl, true),
            (format!("{pretty}\nnot JSON\n{pretty}"), true),
        );
    }

    #[test]
    fn append_preserves_fragmented_ansi_partial_rows_and_trailing_blanks() {
        let mut output = ToolOutputView::new(crate::buffer::identity::DisplayId::test(), "");
        for chunk in [
            "\u{1b}[3",
            "1mλ",
            "\r",
            "\n\n",
            "tail",
            " continued\u{1b}[",
            "0m\n\n",
        ] {
            output.append(chunk).unwrap();
        }
        assert_eq!(
            output.preview(false).unwrap().row,
            vec!["λ", "", "tail continued"]
        );
        assert_eq!(output.preview(false).unwrap().total_rows, 3);
        output.append("last").unwrap();
        assert_eq!(
            output.preview(true).unwrap().row,
            vec!["λ", "", "tail continued", "", "last"]
        );
        assert_eq!(output.preview(false).unwrap().hidden_rows, 1);
    }

    #[test]
    fn retained_output_snapshot_does_not_copy_the_live_parser_on_append() -> Result<()> {
        let prefix = "initial λ\n".repeat(2000);
        let mut output = ToolOutputView::new(crate::buffer::identity::DisplayId::test(), &prefix);
        output.append("\u{1b}[3")?;
        output.preview(false)?;
        let parsed = output.parsed.get_mut().unwrap().as_mut().unwrap();
        parsed.display.reserve(64);
        parsed.row.reserve(8);
        let display_storage = parsed.display.as_ptr();
        let row_storage = parsed.row.as_ptr();

        let mut snapshot = output.snapshot();
        output.append("1mlive \u{1b}[0moutput")?;
        assert_eq!(output.parsed()?.display.as_ptr(), display_storage);
        assert_eq!(output.parsed()?.row.as_ptr(), row_storage);
        assert_eq!(output.preview(false)?.row.last(), Some(&"live output"));

        snapshot.expand();
        let mut rows_read = 0;
        while let Some(batch) = snapshot.next_batch(256, 65536)? {
            assert!(batch.row.iter().all(|row| row == "initial λ"));
            rows_read += batch.row.len();
            snapshot.accept_batch(&batch)?;
        }
        assert_eq!(rows_read, 2000);
        Ok(())
    }
}
